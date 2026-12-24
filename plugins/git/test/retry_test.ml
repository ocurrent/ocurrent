(* Tests for retrying a fetch when the remote hasn't published the commit yet.
   The "remote" is a local repository, which git reaches through a made-up https
   URL (using [insteadOf]) so that it isn't treated as local. *)

open Lwt.Infix
open Current.Syntax

module Cmd = struct
  let git args =
    let cmd = "git" :: args in
    Lwt_process.exec ("", Array.of_list cmd) >|= function
    | Unix.WEXITED 0 -> ()
    | _ -> Alcotest.failf "Failed: %s" (String.concat " " cmd)

  let git_with ~path args = git ("-C" :: path :: args)
end

let total_delay = 60.

let git_output ~path args =
  let cmd = Array.of_list ("git" :: "-C" :: path :: args) in
  Lwt_process.pread ("", cmd) >|= String.trim

let commit ~path msg =
  Cmd.git_with ~path
    [ "-c"; "user.name=Name"; "-c"; "user.email=test@example.com"; "commit";
      "-q"; "--allow-empty"; "-m"; msg ]
  >>= fun () -> git_output ~path [ "rev-parse"; "HEAD" ]

let set_ref ~path gref hash = Cmd.git_with ~path [ "update-ref"; gref; hash ]

(* Run [fn ~path ~url ~sleeps] with a fresh remote. [sleeps] gets
   [(delay, wake)] each time a job sleeps; it stays asleep until [wake ()]. *)
let with_remote fn _switch () =
  Lwt_io.create_temp_dir ~prefix:"current-git-retry" () >>= fun path ->
  let url = "https://" ^ Filename.basename path ^ ".invalid/repo.git" in
  Unix.putenv "GIT_CONFIG_COUNT" "1";
  Unix.putenv "GIT_CONFIG_KEY_0" ("url." ^ path ^ ".insteadOf");
  Unix.putenv "GIT_CONFIG_VALUE_0" url;
  Cmd.git [ "init"; "-q"; path ] >>= fun () ->
  let sleeps, push = Lwt_stream.create () in
  let old_sleep = !Current.Job.sleep in
  (Current.Job.sleep :=
     fun delay ->
       let t, u = Lwt.task () in
       push (Some (delay, fun () -> Lwt.wakeup_later u ()));
       t);
  let timeout = Lwt_unix.sleep 10. >|= fun () -> Alcotest.fail "Timeout" in
  Lwt.finalize
    (fun () -> Lwt.pick [ fn ~path ~url ~sleeps; timeout ])
    (fun () ->
      Current.Job.sleep := old_sleep;
      Lwt.return_unit)

module Commits = struct
  type t = Current_git.Commit_id.t list

  let equal = List.equal Current_git.Commit_id.equal
  let pp = Fmt.Dump.list Current_git.Commit_id.pp
end

module Wanted = Current.Var (Commits)

(* There can only be one engine per process, so the tests share this one.
   It fetches everything in [wanted] and resolves the promises in [results]. *)
let wanted = Wanted.create ~name:"wanted" (Ok [])
let results = Hashtbl.create 10

let finished id result =
  match Hashtbl.find_opt results id with
  | None -> ()
  | Some set_result ->
      Hashtbl.remove results id;
      Lwt.wakeup_later set_result result

let pipeline () =
  Wanted.get wanted
  |> Current.list_iter
       (module Current_git.Commit_id)
       (fun id ->
         let+ state = Current.state ~hidden:true (Current_git.fetch id)
         and+ id = id in
         match state with
         | Error (`Active _) -> ()
         | Error (`Msg m) -> finished id (Error m)
         | Ok c -> finished id (Ok (Current_git.Commit.hash c)))

let engine = lazy (Current.Engine.create pipeline)

(* Start fetching. The promise resolves when the fetch finishes. *)
let fetch ~url ~gref hash =
  ignore (Lazy.force engine : Current.Engine.t);
  let result, set_result = Lwt.wait () in
  let id = Current_git.Commit_id.v ~repo:url ~gref ~hash in
  Hashtbl.add results id set_result;
  Wanted.update wanted (Result.map (List.cons id));
  result

let check_fetched label hash result =
  result >|= Alcotest.(check (result string string)) label (Ok hash)

let next_sleep sleeps = Lwt_stream.next sleeps

let missing_ref ~path ~url ~sleeps =
  commit ~path "one" >>= fun hash ->
  let gref = "refs/pull/1/head" in
  let result = fetch ~url ~gref hash in
  (* The initial clone got the commit, so ask for one it doesn't have. *)
  check_fetched "Cloned" hash result >>= fun () ->
  commit ~path "two" >>= fun hash ->
  Cmd.git_with ~path [ "checkout"; "-q"; "--detach"; "HEAD^" ] >>= fun () ->
  let result = fetch ~url ~gref hash in
  next_sleep sleeps >>= fun (_, wake) ->
  set_ref ~path gref hash >>= fun () ->
  wake ();
  check_fetched "Fetched after retry" hash result

let stale_ref ~path ~url ~sleeps =
  let gref = "refs/pull/1/head" in
  commit ~path "one" >>= fun one ->
  set_ref ~path gref one >>= fun () ->
  check_fetched "Cloned" one (fetch ~url ~gref one) >>= fun () ->
  commit ~path "two" >>= fun two ->
  let result = fetch ~url ~gref two in
  next_sleep sleeps >>= fun (_, wake) ->
  (* Still stale at the second attempt. *)
  wake ();
  next_sleep sleeps >>= fun (_, wake) ->
  set_ref ~path gref two >>= fun () ->
  wake ();
  check_fetched "Fetched after retries" two result

let not_blocked ~path ~url ~sleeps =
  commit ~path "one" >>= fun one ->
  check_fetched "Cloned" one (fetch ~url ~gref:"HEAD" one) >>= fun () ->
  commit ~path "two" >>= fun two ->
  let waiting = fetch ~url ~gref:"refs/pull/1/head" two in
  next_sleep sleeps >>= fun (_, wake) ->
  commit ~path "three" >>= fun three ->
  set_ref ~path "refs/pull/2/head" three >>= fun () ->
  (* The first fetch is asleep, and stays so until we wake it. *)
  check_fetched "Other fetch from same repository" three
    (fetch ~url ~gref:"refs/pull/2/head" three)
  >>= fun () ->
  Alcotest.(check bool) "First is still waiting" true (Lwt.is_sleeping waiting);
  wake ();
  check_fetched "First fetch" two waiting

let gives_up ~path ~url ~sleeps =
  commit ~path "one" >>= fun one ->
  check_fetched "Cloned" one (fetch ~url ~gref:"HEAD" one) >>= fun () ->
  let result = fetch ~url ~gref:"refs/pull/1/head" (String.make 40 '1') in
  let rec wake_all acc =
    if acc >= total_delay then Lwt.return acc
    else
      next_sleep sleeps >>= fun (delay, wake) ->
      wake ();
      wake_all (acc +. delay)
  in
  wake_all 0. >>= fun total ->
  result >>= fun result ->
  Alcotest.(check bool) "Failed" true (Result.is_error result);
  Alcotest.(check (float 0.1)) "Total delay" total_delay total;
  Alcotest.(check int) "No more sleeps" 0
    (List.length (Lwt_stream.get_available sleeps));
  Lwt.return_unit

let cancel ~path ~url ~sleeps =
  commit ~path "one" >>= fun one ->
  check_fetched "Cloned" one (fetch ~url ~gref:"HEAD" one) >>= fun () ->
  let result = fetch ~url ~gref:"refs/pull/1/head" (String.make 40 '1') in
  next_sleep sleeps >>= fun (_, _never_woken) ->
  Current.Job.Map.iter
    (fun _ job -> Current.Job.cancel job "Cancelled by test")
    (Current.Job.jobs ());
  result >|= fun result ->
  Alcotest.(check bool) "Failed" true (Result.is_error result)

let tests =
  let case name fn = Alcotest_lwt.test_case name `Quick (with_remote fn) in
  [
    case "missing ref" missing_ref;
    case "stale ref" stale_ref;
    case "other fetches not blocked" not_blocked;
    case "gives up" gives_up;
    case "cancel while waiting" cancel;
  ]

let () = Lwt_main.run @@ Alcotest_lwt.run "current-git-retry" [ ("retry", tests) ]
