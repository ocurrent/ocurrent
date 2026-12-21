open Lwt.Infix

module Job = Current.Job

let read path =
  let ch = open_in_bin (Fpath.to_string path) in
  let data = really_input_string ch (in_channel_length ch) in
  close_in ch;
  data

let ( >>!= ) x f =
  x >>= function
  | Ok y -> f y
  | Error `Msg m -> failwith m

let streams _switch () =
  Job.timestamp := (fun () -> 0.0);
  let switch = Current.Switch.create ~label:"streams" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"streams" ~config () in
  let log_data = Job.wait_for_log_data job in
  assert (Lwt.state log_data = Lwt.Sleep);
  let cmd = ("", [| "sh"; "-c"; "echo out1; echo >&2 out2; echo out3" |]) in
  Current.Process.exec ~cancellable:true ~job cmd >>!= fun () ->
  Current.Switch.turn_off switch >>= fun () ->
  assert (Lwt.state log_data != Lwt.Sleep);
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Combined results" "1970-01-01 00:00.00: Exec: \"sh\" \"-c\" \"echo out1; echo >&2 out2; echo out3\"\n\
                                              out1\nout2\nout3\n" (read path);
  Lwt.return_unit

let output _switch () =
  Job.timestamp := (fun () -> 0.0);
  let switch = Current.Switch.create ~label:"output" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"output" ~config () in
  let cmd = ("", [| "sh"; "-c"; "echo out1; echo >&2 out2; echo out3" |]) in
  Current.Process.check_output ~cancellable:true ~job cmd >>!= fun out ->
  Current.Switch.turn_off switch >>= fun () ->
  Alcotest.(check string) "Output" "out1\nout3\n" out;
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Log" "1970-01-01 00:00.00: Exec: \"sh\" \"-c\" \"echo out1; echo >&2 out2; echo out3\"\n\
                                 out2\n" (read path);
  Lwt.return_unit

(* Each call must close our ends of the child's pipes before returning, not
   leave them for the GC: a burst of jobs can otherwise run out of fds. *)
let no_fd_leak _switch () =
  let count_fds () = Array.length (Sys.readdir "/dev/fd") in
  (* Needs a /dev/fd listing every open fd (Linux, macOS).  Windows has none,
     and FreeBSD's shows only 0-2 unless fdescfs is mounted. *)
  let measurable =
    Sys.file_exists "/dev/fd" &&
    let fd = Unix.dup Unix.stdin in
    let n = count_fds () in
    Unix.close fd;
    n > count_fds ()
  in
  if not measurable then (
    Logs.info (fun f -> f "no_fd_leak: /dev/fd cannot count open fds here; skipping");
    Lwt.return_unit
  ) else
  let switch = Current.Switch.create ~label:"no_fd_leak" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"no_fd_leak" ~config () in
  let cmd = ("", [| "sh"; "-c"; "echo out; echo >&2 err" |]) in
  let failing = ("", [| "sh"; "-c"; "echo out; echo >&2 err; exit 1" |]) in
  let rec repeat n f = if n = 0 then Lwt.return_unit else f () >>= fun () -> repeat (n - 1) f in
  let before = count_fds () in
  repeat 10 (fun () ->
      Current.Process.exec ~cancellable:true ~job cmd >>!= fun () ->
      Current.Process.check_output ~cancellable:true ~job cmd >>!= fun _ ->
      Current.Process.exec ~cancellable:true ~job failing >>= fun _ ->
      Current.Process.check_output ~cancellable:true ~job failing >|= fun _ -> ()
    ) >>= fun () ->
  let after = count_fds () in
  Current.Switch.turn_off switch >>= fun () ->
  Alcotest.(check int) "Open fds" before after;
  Lwt.return_unit

let pp_cmd ppf (v, args) =
  let remove_token s = 
    match Astring.String.cut ~sep:":" s with
    | Some ("token", _secret) -> "token:<TOKEN>"
    | _ -> s
  in
  Current.Process.pp_cmd ppf (v, Array.map remove_token args)

let pp_command _switch () =
  Job.timestamp := (fun () -> 0.0);
  let switch = Current.Switch.create ~label:"command" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"output" ~config () in
  let cmd = ("", [| "echo"; "token:abcdefgh" |]) in
  Current.Process.check_output ~pp_cmd ~cancellable:true ~job cmd >>!= fun out ->
  Current.Switch.turn_off switch >>= fun () ->
  Alcotest.(check string) "Output" "token:abcdefgh\n" out;
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Log" "1970-01-01 00:00.00: Exec: \"echo\" \"token:<TOKEN>\"\n" (read path);
  Lwt.return_unit

let cancel _switch () =
  Job.timestamp := (fun () -> 0.0);
  let switch = Current.Switch.create ~label:"cancel" () in
  let config = Current.Config.v () in
  let job = Job.create ~switch ~label:"output" ~config () in
  let cmd = ("", [| "sleep"; "120" |]) in
  let thread = Current.Process.exec ~cancellable:true ~job cmd in
  Current.Job.cancel job "Timeout";
  thread >>= fun res ->
  begin match res with
    | Ok () -> Alcotest.fail "Should have failed!"
    | Error `Msg m when Astring.String.is_prefix ~affix:"Command \"sleep\" \"120\" failed with signal" m -> ()
    | Error `Msg m -> Alcotest.failf "Expected signal error, not %S" m
  end;
  let path = Job.log_path (Job.id job) |> Stdlib.Result.get_ok in
  Alcotest.(check string) "Log" "1970-01-01 00:00.00: Exec: \"sleep\" \"120\"\n\
                                 1970-01-01 00:00.00: Cancelling: Timeout\n" (read path);
  Lwt.return_unit

let pp_lwt_state f = function
  | Lwt.Sleep -> Fmt.string f "Sleep"
  | Lwt.Return () -> Fmt.string f "Returned"
  | Lwt.Fail ex -> Fmt.exn f ex

let lwt_state = Alcotest.testable pp_lwt_state (=)

let pool _switch () =
  let config = Current.Config.v () in
  let pool = Current.Pool.create ~label:"test" 1 in
  let sw1 = Current.Switch.create ~label:"cancel-1" () in
  let sw2 = Current.Switch.create ~label:"cancel-2" () in
  let job1 = Job.create ~switch:sw1 ~label:"job-1" ~config () in
  let job2 = Job.create ~switch:sw2 ~label:"job-2" ~config () in
  let s1 = Job.start ~pool ~level:Current.Level.Harmless job1 in
  let s2 = Job.start ~pool ~level:Current.Level.Harmless job2 in
  Lwt.pause () >>= fun () ->
  Alcotest.(check lwt_state) "First job started" Lwt.(Return ()) (Lwt.state s1);
  Alcotest.(check lwt_state) "Second job queued" Lwt.Sleep (Lwt.state s2);
  Current.Switch.turn_off sw1 >>= fun () ->
  Lwt.pause () >>= fun () ->
  Alcotest.(check lwt_state) "Second job ready" Lwt.(Return ()) (Lwt.state s2);
  Current.Switch.turn_off sw2

let pool_cancel _switch () =
  let config = Current.Config.v () in
  let pool = Current.Pool.create ~label:"test" 0 in
  let sw1 = Current.Switch.create ~label:"cancel-1" () in
  let job1 = Job.create ~switch:sw1 ~label:"job-1" ~config () in
  let s1 = Job.start ~pool ~level:Current.Level.Harmless job1 in
  Alcotest.(check lwt_state) "Job queued" Lwt.Sleep (Lwt.state s1);
  Current.Job.cancel job1 "Cancel";
  Lwt.pause () >>= fun () ->
  Job.log job1 "Continuing job for a bit";
  Alcotest.(check lwt_state) "Job cancelled" (Lwt.Fail (Failure "Cancelled waiting for resource from pool \"test\"")) (Lwt.state s1);
  Lwt.return_unit

let pool_priority _switch () =
  let config = Current.Config.v () in
  let pool = Current.Pool.create ~label:"test" 1 in
  let sw1 = Current.Switch.create ~label:"cancel-1" () in
  let sw2 = Current.Switch.create ~label:"cancel-2" () in
  let sw3 = Current.Switch.create ~label:"cancel-3" () in
  let job1 = Job.create ~switch:sw1 ~label:"job-1" ~config () in
  let job2 = Job.create ~switch:sw2 ~label:"job-2" ~config () in
  let job3 = Job.create ~priority:`High ~switch:sw3 ~label:"job-3" ~config () in
  let s1 = Job.start ~pool ~level:Current.Level.Harmless job1 in
  let s2 = Job.start ~pool ~level:Current.Level.Harmless job2 in
  let s3 = Job.start ~pool ~level:Current.Level.Harmless job3 in
  Lwt.pause () >>= fun () ->
  Alcotest.(check lwt_state) "First job started" Lwt.(Return ()) (Lwt.state s1);
  Alcotest.(check lwt_state) "Second job queued" Lwt.Sleep (Lwt.state s2);
  Alcotest.(check lwt_state) "Third job queued" Lwt.Sleep (Lwt.state s3);
  Current.Switch.turn_off sw1 >>= fun () ->
  Lwt.pause () >>= fun () ->
  Alcotest.(check lwt_state) "Second job queued" Lwt.Sleep (Lwt.state s2);
  Alcotest.(check lwt_state) "High-priority third job ready" Lwt.(Return ()) (Lwt.state s3);
  Current.Switch.turn_off sw3 >>= fun () ->
  Lwt.pause () >>= fun () ->
  Alcotest.(check lwt_state) "Second job ready" Lwt.(Return ()) (Lwt.state s2);
  Lwt.return_unit

let tests =
  [
    Driver.test_case_gc "streams" streams;
    Driver.test_case_gc "output" output;
    Driver.test_case_gc "no_fd_leak" no_fd_leak;
    Driver.test_case_gc "pp_cmd" pp_command;
    Driver.test_case_gc "cancel" cancel;
    Driver.test_case_gc "pool" pool;
    Driver.test_case_gc "pool_cancel" pool_cancel;
    Driver.test_case_gc "pool_priority" pool_priority;
  ]
