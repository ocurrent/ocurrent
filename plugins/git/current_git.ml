open Current.Syntax
open Lwt.Infix

let src = Logs.Src.create "current.git" ~doc:"OCurrent git plugin"
module Log = (val Logs.src_log src : Logs.LOG)

module Commit_id = Commit_id
module Commit = Commit

let ( >>!= ) x f =
  x >>= function
  | Ok y -> f y
  | Error _ as e -> Lwt.return e

let make_auth_env token =
  let b64 = Base64.encode_string ("x-access-token:" ^ token) in
  let header = Printf.sprintf "'http.extraHeader=Authorization: Basic %s'" b64 in
  [| "GIT_CONFIG_PARAMETERS=" ^ header |]

module Fetch = struct
  type t = { token : string option }
  module Key = Commit_id
  module Value = Commit

  let id = "git-fetch"

  (* GitHub can announce a commit before the ref we fetch it from has been
     created or updated, so a fetch that doesn't produce the commit is retried
     after each of these delays (in seconds). *)
  let retry_delays = [2.; 4.; 8.; 16.; 30.]

  (* Sleep for [delay], or return an error at once if [job] is cancelled. *)
  let sleep ~job delay =
    let cancelled, set_cancelled = Lwt.wait () in
    let on_cancel _ = Lwt.wakeup_later set_cancelled (); Lwt.return_unit in
    Current.Job.with_handler job ~on_cancel (fun () ->
        Lwt.pick [!Current.Job.sleep delay; cancelled]
      ) >|= fun () ->
    Current.Job.cancelled_state job

  let build { token } job key =
    let { Commit_id.repo = remote_repo; gref; hash = _ } = key in
    let env = Option.map make_auth_env token in
    let level =
      if Commit_id.is_local key then Current.Level.Harmless
      else Current.Level.Mostly_harmless
    in
    Current.Job.start job ~level >>= fun () ->
    let local_repo = Cmd.local_copy remote_repo in
    let commit = { Commit.repo = local_repo; id = key } in
    (* Make one attempt to get the commit into the local clone.
       [Error (`Retry e)] means that the remote didn't provide it. *)
    let fetch_commit () =
      (* Ensure we have a local clone of the repository. *)
      begin
        if Cmd.dir_exists local_repo then Lwt.return (Ok ())
        else Cmd.git_clone ~cancellable:true ~job ?env ~src:remote_repo local_repo
      end >>= function
      | Error e -> Lwt.return (Error (`Fatal e))
      | Ok () ->
        (* Fetch the commit (if missing). *)
        Commit.check_cached ~cancellable:false ~job commit >>= function
        | Ok () -> Lwt.return (Ok ())
        | Error _ ->
          begin
            Cmd.git_fetch ~cancellable:true ~job ?env ~recurse_submodules:false ~src:remote_repo ~dst:local_repo gref >>!= fun () ->
            (* Check we got the commit we wanted. *)
            Commit.check_cached ~cancellable:false ~job commit
          end >|= Result.map_error (fun e -> `Retry e)
    in
    let checkout () =
      (* Get any submodules too.
         "sync" is needed to handle repositories moving.
         "deinit" is needed to handle submodules being removed.
         Note:
         This could cause trouble if we cancel during the "submodule update --init" step, leaving some
         submodules uninitialised. Then, the "submodule sync" for the next fetch won't do anything
         and, if the submodule has moved, updating will fail. However, it should eventually recover as
         the init step happens before the fetch so we'll make a little progress while failing. This is
         rare enough that it's probably not worth trying to detect this and implementing a retry loop
         here. What we really want is "submodule update --init --sync --recursive --prune", but Git
         doesn't offer that. *)
      Cmd.git_reset_hard ~job ~repo:local_repo commit.id.hash >>!= fun () ->
      Cmd.git_submodule_sync ~cancellable:false ~job ~repo:local_repo >>!= fun () ->
      Cmd.git_submodule_deinit ~force:true ~all:true ~cancellable:false ~job ~repo:local_repo >>!= fun () ->
      Cmd.git_submodule_update ~init:true ~cancellable:true ~fetch:true ~job ~repo:local_repo >>!= fun () ->
      Lwt.return @@ Ok commit
    in
    (* The lock is released between attempts, so that waiting for this commit
       doesn't hold up other fetches from the same repository. *)
    let rec attempt delays =
      Lwt_mutex.with_lock (Clone.repo_lock remote_repo) (fun () ->
          fetch_commit () >>= function
          | Ok () -> checkout () >|= Result.map_error (fun e -> `Fatal e)
          | Error _ as e -> Lwt.return e
        ) >>= function
      | Ok _ as ok -> Lwt.return ok
      | Error (`Fatal e) -> Lwt.return (Error e)
      | Error (`Retry e) ->
        match delays, Current.Job.cancelled_state job with
        | [], _ | _, Error _ -> Lwt.return (Error e)
        | delay :: delays, Ok () ->
          Current.Job.log job "Commit not available from remote yet; will retry in %.0fs" delay;
          sleep ~job delay >>!= fun () ->
          attempt delays
    in
    attempt retry_delays

  let pp f key = Fmt.pf f "git fetch %a" Key.pp key

  let auto_cancel = false
end

module Fetch_cache = Current_cache.Make(Fetch)

let fetch ?token cid =
  Current.component "fetch" |>
  let> cid = cid in
  Fetch_cache.get { Fetch.token } cid

module Clone_cache = Current_cache.Make(Clone)

let clone ~schedule ?(gref="master") repo =
  Current.component "clone@ %s@ %s" repo gref |>
  let> () = Current.return () in
  Clone_cache.get ~schedule Clone.No_context { Clone.Key.repo; gref }

let with_checkout ?pool ~job commit fn =
  let { Commit.repo; id } = commit in
  let short_hash = Astring.String.with_range ~len:8 id.Commit_id.hash in
  Current.Job.log job "@[<v2>Checking out commit %s. To reproduce:@,%a@]"
    short_hash Commit_id.pp_user_clone id;
  let switch = Current.Switch.create ~label:"clone" () in
  Lwt.finalize
    (fun () ->
       begin
         match pool with
         | Some pool -> Current.Job.use_pool ~switch job pool
         | None -> Lwt.return_unit
       end >>= fun () ->
       Current.Process.with_tmpdir ~prefix:"git-checkout" @@ fun tmpdir ->
       Cmd.cp_r ~cancellable:true ~job ~src:(Fpath.(repo / ".git")) ~dst:tmpdir >>!= fun () ->
       Cmd.git_submodule_deinit ~force:true ~all:true ~cancellable:false ~job ~repo:tmpdir >>!= fun () ->
       Cmd.git_reset_hard ~job ~repo:tmpdir id.Commit_id.hash >>= function
       | Ok () ->
         Cmd.git_submodule_update ~init:true ~cancellable:true ~fetch:false ~job ~repo:tmpdir >>!= fun () ->
         Current.Switch.turn_off switch >>= fun () ->
         fn tmpdir
       | Error e ->
         Commit.check_cached ~cancellable:false ~job commit >>= function
         | Error not_cached ->
           Fetch_cache.invalidate id;
           Lwt.return (Error not_cached)
         | Ok () -> Lwt.return (Error e)
    )
    (fun () -> Current.Switch.turn_off switch)

module Local = struct
  module Ref_map = Map.Make(String)

  let next_id =
    let i = ref 0 in
    fun () ->
      let id = !i in
      incr i;
      id

  type t = {
    repo : Fpath.t;
    head : [`Ref of string | `Commit of Commit_id.t] Current.Monitor.t;
    mutable heads : Commit.t Current.Monitor.t Ref_map.t;
  }

  let pp_repo f t = Fpath.pp f t.repo

  let read_reference t gref =
    let cmd = [| "git"; "-C"; Fpath.to_string t.repo; "rev-parse"; "--revs-only"; gref |] in
    Lwt_process.pread ("", cmd) >|= fun out ->
    match String.trim out with
    | "" -> Fmt.error_msg "Unknown ref %S" gref
    | hash ->
      let id = { Commit_id.repo = Fpath.to_string t.repo; gref; hash } in
      Ok { Commit.repo = t.repo; id }

  let make_monitor t gref =
    let dot_git = Fpath.(t.repo / ".git") in
    if not (Astring.String.is_prefix ~affix:"refs/" gref) then
      Fmt.failwith "Reference %S should start \"refs/\"" gref;
    let read () = read_reference t gref in
    let watch refresh =
      let watch_dir = Fpath.append dot_git (Fpath.v @@ Filename.dirname gref) in
      Log.debug (fun f -> f "Installing watch for %a" Fpath.pp watch_dir);
      Irmin_watcher.hook (next_id ()) (Fpath.to_string watch_dir) (fun path ->
          if path = Filename.basename gref then (
            Log.info (fun f -> f "Detected change in %S" path);
            refresh ();
          ) else (
            Log.debug (fun f -> f "Ignoring change in %S" path);
          );
          Lwt.return_unit
        )
      >|= fun unwatch ->
      Log.debug (fun f -> f "Watch installed for %a" Fpath.pp watch_dir);
      fun () ->
        Log.debug (fun f -> f "Unwatching %a" Fpath.pp watch_dir);
        unwatch ()
    in
    let pp f =
      Fmt.pf f "%a#%s" pp_repo t gref
    in
    Current.Monitor.create ~read ~watch ~pp

  let commit_of_ref t gref =
    match Ref_map.find_opt gref t.heads with
    | Some i -> i
    | None ->
      let i = make_monitor t gref in
      t.heads <- Ref_map.add gref i t.heads;
      i

  let repo t =
    t.repo

  let head t =
    Current.component "head" |>
    let> () = Current.return () in
    Current.Monitor.get t.head

  let head_commit t =
    Current.component "head commit" |>
    let> h = head t in
    match h with
    | `Commit id -> Current.Primitive.const { Commit.repo = t.repo; id }
    | `Ref gref -> Current.Monitor.get @@ commit_of_ref t gref

  let commit_of_ref t gref =
    Current.component "commit_of_ref %s" gref |>
    let> () = Current.return () in
    Current.Monitor.get @@ commit_of_ref t gref

  let read_head repo =
    let path = Fpath.(repo / ".git" / "HEAD") in
    match Bos.OS.File.read path with
    | Error _ as e -> e
    | Ok contents ->
      let open Astring in (* (from ocaml-git) *)
      match String.cuts ~sep:" " (String.trim contents) with
      | [hash] -> Ok (`Commit {Commit_id.repo = Fpath.to_string repo; gref = "HEAD"; hash})
      | [_;r]  -> Ok (`Ref r)
      | _      -> Fmt.error_msg "Can't parse HEAD %S" contents

  let make_head repo =
    let dot_git = Fpath.(repo / ".git") in
    let read () = Lwt.return (read_head repo) in
    let watch refresh =
      let watch_dir = dot_git in
      Log.debug (fun f -> f "Installing watch for %a" Fpath.pp watch_dir);
      Irmin_watcher.hook (next_id ()) (Fpath.to_string watch_dir) (fun path ->
          if path = "HEAD" then (
            Log.info (fun f -> f "Detected change in %S" path);
            refresh ();
          ) else (
            Log.debug (fun f -> f "Ignoring change in %S" path);
          );
          Lwt.return_unit
        )
      >|= fun unwatch ->
      Log.debug (fun f -> f "Watch installed for %a" Fpath.pp watch_dir);
      fun () ->
        Log.debug (fun f -> f "Unwatching %a" Fpath.pp watch_dir);
        unwatch ()
    in
    let pp f =
      Fmt.pf f "HEAD(%a)" Fpath.pp repo
    in
    Current.Monitor.create ~read ~watch ~pp

  let v repo =
    let repo = Fpath.normalize @@ Fpath.append (Fpath.v (Sys.getcwd ())) repo in
    let head = make_head repo in
    let heads = Ref_map.empty in
    { repo; head; heads }
end
