module Jobs = Crush_core.Jobs
open Lwt_direct

(* The job commands run under the platform shell ([sh -c] / [cmd /c]): [set /p]
   echoes without a newline, [ping -n N] idles ~(N-1)s because [timeout] refuses
   redirected stdin, and [cd .] is the trivial success. [set /p] under [<nul]
   reads EOF and reports status 1 despite printing, so the Windows stream
   fixture pins the zero exit explicitly. A redirection goes in front of [set]:
   behind it, [cmd] keeps the blank before the redirection in the prompt. *)
let both_streams_for ~win32 =
  if win32 then "((<nul set /p x=hello)&(>&2 <nul set /p x=oops)&exit 0)"
  else "printf 'hello'; printf 'oops' >&2"

let both_streams = both_streams_for ~win32:Sys.win32

let long_sleep seconds =
  if Sys.win32 then "ping -n " ^ string_of_int (seconds + 1) ^ " 127.0.0.1 >nul"
  else "sleep " ^ string_of_int seconds

let succeed = if Sys.win32 then "cd ." else "true"
let term_immune_and_sleep = if Sys.win32 then long_sleep 60 else "trap '' TERM; sleep 60"

let with_jobs f =
  Test_tools_test_support.with_scratch (fun root ->
      await
      @@ Lwt_switch.with_switch (fun sw ->
          let artifacts = Crush_core.Artifact.create ~fs_root:"/" ~dir:root in
          let jobs = Jobs.create ~sw ~artifacts in
          Lwt_direct.spawn (fun () -> f jobs)))

let output_case () =
  with_jobs (fun jobs ->
      let id =
        Jobs.start jobs
          ~cwd:(Filename.get_temp_dir_name ())
          ~command:both_streams ~env:[] ~timeout_s:30
      in
      match await (Jobs.output jobs ~id ~wait:true) with
      | Error (`Not_found missing) -> Alcotest.failf "job %s was not retained" missing
      | Ok (output, status) ->
          Alcotest.(check string) "merged output" "hellooops" output;
          Alcotest.(check bool)
            "completed" true
            (match status with Jobs.Exited 0 -> true | _ -> false))

let kill_case () =
  with_jobs (fun jobs ->
      let id =
        Jobs.start jobs
          ~cwd:(Filename.get_temp_dir_name ())
          ~command:(long_sleep 30) ~env:[] ~timeout_s:30
      in
      Lwt_direct.yield ();
      (match await (Jobs.kill jobs ~id) with
      | Error (`Not_found missing) -> Alcotest.failf "job %s was not retained" missing
      | Ok () -> ());
      match await (Jobs.output jobs ~id ~wait:true) with
      | Error (`Not_found missing) ->
          Alcotest.failf "job %s was removed too early" missing
      | Ok (_output, status) ->
          Alcotest.(check bool)
            "killed" true
            (match status with Jobs.Killed -> true | _ -> false))

let timeout_case () =
  with_jobs (fun jobs ->
      let id =
        Jobs.start jobs
          ~cwd:(Filename.get_temp_dir_name ())
          ~command:(long_sleep 5) ~env:[] ~timeout_s:1
      in
      match await (Jobs.output jobs ~id ~wait:true) with
      | Error (`Not_found missing) ->
          Alcotest.failf "job %s was removed too early" missing
      | Ok (_output, status) ->
          Alcotest.(check bool)
            "deadline kills job" true
            (match status with Jobs.Killed -> true | _ -> false))

(* The deadline owns the kill. A child that ignores SIGTERM proves the whole
   SIGTERM -> graceful window -> SIGKILL sequence ran and that the job finished at the
   deadline rather than at the child's natural exit — and that the shared exit promise
   survived the race: a poisoned await surfaces as [Lwt.Canceled] and a kill deferred
   behind the pipe drain would strand the job in [Running]. *)
let timeout_kills_a_term_immune_child_case () =
  with_jobs (fun jobs ->
      let started = Unix.gettimeofday () in
      let id =
        Jobs.start jobs
          ~cwd:(Filename.get_temp_dir_name ())
          ~command:term_immune_and_sleep ~env:[] ~timeout_s:1
      in
      match await (Jobs.output jobs ~id ~wait:true) with
      | Error (`Not_found missing) ->
          Alcotest.failf "job %s was removed too early" missing
      | Ok (_output, status) ->
          let elapsed = Unix.gettimeofday () -. started in
          Alcotest.(check bool)
            "deadline killed the child" true
            (match status with Jobs.Killed -> true | _ -> false);
          if not Sys.win32 then
            (* There is no SIGTERM on Windows: terminate_tree already ends the job
               with TerminateJobObject. *)
            Alcotest.(check bool)
              "SIGTERM was ignored for the whole graceful window" true
              (Float.compare elapsed 2.5 >= 0);
          Alcotest.(check bool)
            "the kill completed promptly" true
            (Float.compare elapsed 15. < 0))

let retention_case () =
  with_jobs (fun jobs ->
      let ids =
        List.init 130 (fun _ ->
            Jobs.start jobs
              ~cwd:(Filename.get_temp_dir_name ())
              ~command:succeed ~env:[] ~timeout_s:30)
      in
      List.iter
        (fun id ->
          match await (Jobs.output jobs ~id ~wait:true) with
          | Ok _ -> ()
          | Error (`Not_found _) -> ())
        ids;
      let retained = await (Jobs.list jobs) in
      Alcotest.(check bool)
        "completed history is bounded" true
        (List.length retained <= 128);
      Alcotest.(check bool)
        "latest job retained" true
        (List.exists (fun (id, _) -> id = List.hd (List.rev ids)) retained))

(* Linux cannot execute the [cmd /c] fixture, so this pins its shape: the
   Windows stream fixture must still end with an explicit zero exit, now inside
   the parenthesized group that merges both streams onto one pipe. *)
let windows_both_streams_pins_zero_exit () =
  Alcotest.(check bool)
    "windows both_streams ends with an explicit zero exit" true
    (String.ends_with ~suffix:"exit 0)" (both_streams_for ~win32:true))

(* The Windows fixture must be one parenthesized group: [Jobs.spawn] appends
   [2>&1] after the command, and only a trailing group makes that redirect cover
   both stream writers. Unwrapped, it lands on [exit 0] alone and the stdout and
   stderr pipes race, so [output_case] can observe [oopshello] on Windows. *)
let is_single_group text =
  let length = String.length text in
  length > 1
  && String.get text 0 = '('
  && String.get text (length - 1) = ')'
  &&
  let depth = ref 0 in
  let closed_early = ref false in
  String.iteri
    (fun index character ->
      (match character with '(' -> incr depth | ')' -> decr depth | _ -> ());
      if index < length - 1 && !depth = 0 then closed_early := true)
    text;
  (not !closed_early) && !depth = 0

let windows_both_streams_self_wraps () =
  let fixture = both_streams_for ~win32:true in
  Alcotest.(check bool)
    "windows both_streams is one parenthesized group" true (is_single_group fixture)

let windows_split_groups_are_not_single () =
  Alcotest.(check bool)
    "split groups are not one parenthesized group" false
    (is_single_group "(<nul set /p x=hello)&(<nul set /p x=oops 1>&2)")

let windows_unbalanced_groups_are_not_single () =
  Alcotest.(check bool)
    "unbalanced groups are not one parenthesized group" false
    (is_single_group "((<nul set /p x=hello&(<nul set /p x=oops 1>&2)&exit 0)")

let windows_both_streams_prompts_are_bare () =
  Alcotest.(check (list string))
    "windows set /p prompts are the bare text" [ "hello"; "oops" ]
    (Test_support.set_prompts (both_streams_for ~win32:true))

let cases =
  [
    Test_tools_test_support.case "captures stdout and stderr" `Quick output_case;
    Test_tools_test_support.case "kills process group" `Quick kill_case;
    Test_tools_test_support.case "deadline owns timeout" `Quick timeout_case;
    Test_tools_test_support.case "deadline kills a SIGTERM-immune child" `Quick
      timeout_kills_a_term_immune_child_case;
    Test_tools_test_support.case "bounds completed retention" `Quick retention_case;
    Test_tools_test_support.case "windows both_streams pins zero exit" `Quick
      windows_both_streams_pins_zero_exit;
    Test_tools_test_support.case "windows both_streams self-wraps" `Quick
      windows_both_streams_self_wraps;
    Test_tools_test_support.case "windows split groups are not single" `Quick
      windows_split_groups_are_not_single;
    Test_tools_test_support.case "windows unbalanced groups are not single" `Quick
      windows_unbalanced_groups_are_not_single;
    Test_tools_test_support.case "windows both_streams prompts are bare" `Quick
      windows_both_streams_prompts_are_bare;
  ]
