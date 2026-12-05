open Lwt.Infix

type key_event = {
  down : bool;
  repeat : int;
  virtual_key : int;
  wide_char : int;
  control_key_state : int;
}

type input_record =
  | Key_event of key_event
  | Buffer_size of { rows : int; cols : int }
  | Focus of bool
  | Ignored

let is_macos = false
let default_rows = 24
let default_cols = 80
let utf8_code_page = 65001
let enable_processed_input = 0x0001
let enable_line_input = 0x0002
let enable_echo_input = 0x0004
let enable_virtual_terminal_input = 0x0200
let enable_virtual_terminal_processing = 0x0004
let disable_newline_auto_return = 0x0008
let resize_poll_seconds = 0.25
let input_poll_seconds = 0.01
let input = Charamel_os_win32.std_input ()
let output = Charamel_os_win32.std_output ()
let not_a_console operation = raise (Unix.Unix_error (Unix.ENOTTY, operation, "CON"))

module Tty = struct
  type console_state = {
    input : Charamel_os_win32.handle;
    output : Charamel_os_win32.handle;
    input_mode : int;
    output_mode : int;
    input_cp : int;
    output_cp : int;
  }

  type saved =
    | Raw of console_state
    | Echo of { input : Charamel_os_win32.handle; input_mode : int }

  let is_stdin = Charamel_os_win32.get_console_mode input <> None
  let is_stdout = Charamel_os_win32.get_console_mode output <> None
  let size_stdout () = Charamel_os_win32.console_screen_size output

  (* The standard handles are read by role: a [Unix.file_descr] is a C runtime
     descriptor here, and an arbitrary one has no [HANDLE] to query. *)
  let size_of_output = function
    | `Stdout -> Charamel_os_win32.console_screen_size output
    | `Stderr -> Charamel_os_win32.console_screen_size (Charamel_os_win32.std_error ())

  let mode handle =
    match Charamel_os_win32.get_console_mode handle with
    | Some mode -> mode
    | None -> not_a_console "GetConsoleMode"

  let saved_state () =
    {
      input;
      output;
      input_mode = mode input;
      output_mode = mode output;
      input_cp = Charamel_os_win32.get_console_cp ();
      output_cp = Charamel_os_win32.get_console_output_cp ();
    }

  (* Raw mode hands key processing to the console's virtual-terminal input translator and
     stops the system from echoing, buffering lines or intercepting [CTRL+C]; output gains
     virtual-terminal processing without the automatic newline insertion that would double
     every line the renderer writes. Both code pages become UTF-8 so the renderer's
     eight-bit output and the input records agree on the encoding. *)
  let enter_raw () =
    let state = saved_state () in
    let clear = enable_echo_input lor enable_line_input lor enable_processed_input in
    let input_flags =
      state.input_mode land lnot clear lor enable_virtual_terminal_input
    in
    let output_flags =
      state.output_mode lor enable_virtual_terminal_processing
      lor disable_newline_auto_return
    in
    if not (Charamel_os_win32.set_console_mode input input_flags) then
      not_a_console "SetConsoleMode";
    if not (Charamel_os_win32.set_console_mode output output_flags) then
      not_a_console "SetConsoleMode";
    ignore (Charamel_os_win32.set_console_cp utf8_code_page);
    ignore (Charamel_os_win32.set_console_output_cp utf8_code_page);
    Raw state

  let echo_off () =
    let input_mode = mode input in
    let input_flags = input_mode land lnot enable_echo_input in
    if not (Charamel_os_win32.set_console_mode input input_flags) then
      not_a_console "SetConsoleMode";
    Echo { input; input_mode }

  let restore = function
    | Echo { input; input_mode } ->
        ignore (Charamel_os_win32.set_console_mode input input_mode)
    | Raw { input; output; input_mode; output_mode; input_cp; output_cp } ->
        ignore (Charamel_os_win32.set_console_mode input input_mode);
        ignore (Charamel_os_win32.set_console_mode output output_mode);
        ignore (Charamel_os_win32.set_console_cp input_cp);
        ignore (Charamel_os_win32.set_console_output_cp output_cp)

  let stdin_channel =
    Lwt_io.make ~mode:Lwt_io.input (fun buffer offset length ->
        Lwt_preemptive.detach
          (fun () -> Unix.read_bigarray Unix.stdin buffer offset length)
          ())

  let controlling_input () =
    let fd = Unix.openfile "CONIN$" [ Unix.O_RDONLY ] 0 in
    Lwt_io.of_fd ~mode:Lwt_io.input (Lwt_unix.of_unix_file_descr fd)

  let watch_resizes callback =
    let rec loop previous =
      Lwt_unix.sleep resize_poll_seconds >>= fun () ->
      let current = Charamel_os_win32.console_screen_size output in
      if current <> previous then callback ();
      loop current
    in
    Lwt.async (fun () -> loop (Charamel_os_win32.console_screen_size output))

  let supports_suspend = false
end

let convert event =
  match event with
  | Charamel_os_win32.Key_event
      { down; repeat; virtual_key; wide_char; control_key_state; _ } ->
      Key_event { down; repeat; virtual_key; wide_char; control_key_state }
  | Charamel_os_win32.Buffer_resize { rows; cols } -> Buffer_size { rows; cols }
  | Charamel_os_win32.Focus_event { focused } -> Focus focused
  | Charamel_os_win32.Other_event -> Ignored

module Console = struct
  let poll () =
    let count = Charamel_os_win32.count_input_events input in
    if count = 0 then [] else Charamel_os_win32.read_console_input input ~max_events:count

  let read_records () =
    let rec attempt () =
      Lwt_preemptive.detach (fun () -> List.map convert (poll ())) () >>= function
      | [] -> Lwt_unix.sleep input_poll_seconds >>= attempt
      | events -> Lwt.return events
    in
    attempt ()
end

(* Windows has no pseudo-terminal that can be attached to a child's standard descriptors:
   [CreatePseudoConsole] produces a handle that only a ConPTY relay understands, so every
   entry point answers [`Unsupported] and callers keep the documented Windows behaviour of
   running child programs without a terminal. *)
module Pty = struct
  type t = unit
  type error = [ `Error of string | `Unsupported ]

  let unsupported () = Lwt.return (Error `Unsupported)

  let create ?(rows = default_rows) ?(cols = default_cols) () =
    if rows < 1 || cols < 1 then
      invalid_arg "Charamel_os.Pty.create: a terminal has at least one row and one column";
    unsupported ()

  let slave_path _ = invalid_arg "Charamel_os.Pty: Windows has no pseudo-terminals"

  let exec ?cwd ?env _ argv =
    ignore (cwd, env, argv);
    unsupported ()

  let read _ count =
    ignore count;
    unsupported ()

  let write _ text offset length =
    ignore (text, offset, length);
    unsupported ()

  let size _ = Error `Unsupported

  let resize _ ~rows ~cols =
    ignore (rows, cols);
    Error `Unsupported

  let terminate _ = ()
  let close _ = ()
end

module Process = struct
  type redir = [ `Inherit | `Null | `Pipe ]

  type t = {
    process : Lwt_process.process_none;
    job : Charamel_os_win32.job option;
    stdin_w : Lwt_io.output_channel option;
    stdout_r : Lwt_io.input_channel option;
    stderr_r : Lwt_io.input_channel option;
    code : int Lwt.t;
    signal : int option Lwt.t;
  }

  let exit_code status =
    match status with
    | Unix.WEXITED code -> code
    | Unix.WSIGNALED signal -> 128 + Sys.signal_to_int signal
    | Unix.WSTOPPED signal -> 128 + Sys.signal_to_int signal

  let signal_of status =
    match status with
    | Unix.WSIGNALED signal -> Some (Sys.signal_to_int signal)
    | Unix.WEXITED _ | Unix.WSTOPPED _ -> None

  (* [Lwt_process] handles the Windows process and thread handles, the [NUL] device and the
     inheritable-versus-close-on-exec decision for the pipe ends it creates, which is why
     this variant defers to it instead of binding [CreateProcess] directly. *)
  let input_redir = function
    | `Pipe ->
        let child, parent = Lwt_unix.pipe_out ~cloexec:true () in
        (`FD_move child, Some (Lwt_io.of_fd ~mode:Lwt_io.output parent))
    | `Inherit -> (`Keep, None)
    | `Null -> (`Dev_null, None)

  let output_redir = function
    | `Pipe ->
        let parent, child = Lwt_unix.pipe_in ~cloexec:true () in
        (`FD_move child, Some (Lwt_io.of_fd ~mode:Lwt_io.input parent))
    | `Inherit -> (`Keep, None)
    | `Null -> (`Dev_null, None)

  let get stream operation =
    match stream with
    | Some stream -> stream
    | None ->
        invalid_arg ("Charamel_os.Process." ^ operation ^ ": that stream was not a pipe")

  (* [Lwt_process] truncates the environment block at its first NUL before
     [CreateProcess], so an explicit [~env] reaches the child malformed and the
     spawn fails outright. The environment is applied to the calling process
     under a lock instead and the child inherits it — safe to restore right
     after the call because [CreateProcess] snapshots the block at spawn. *)
  let env_lock = Mutex.create ()

  let ordinary_environment_bindings entries =
    Array.to_list entries
    |> List.filter_map (fun entry ->
        match String.index_opt entry '=' with
        | Some 0 -> None
        | Some index ->
            let name = String.sub entry 0 index in
            let value = String.sub entry (index + 1) (String.length entry - index - 1) in
            Some (name, value)
        | None when entry = "" -> None
        | None -> Some (entry, ""))

  let with_env env f =
    let requested = ordinary_environment_bindings env in
    let provided = Hashtbl.create (List.length requested) in
    List.iter
      (fun (name, _) -> Hashtbl.replace provided (String.uppercase_ascii name) ())
      requested;
    let changes = ref [] in
    let set name value =
      let previous = Option.value (Sys.getenv_opt name) ~default:"" in
      if not (String.equal value previous) then (
        Unix.putenv name value;
        changes := (name, previous) :: !changes)
    in
    Fun.protect
      ~finally:(fun () ->
        List.iter (fun (name, value) -> Unix.putenv name value) !changes)
      (fun () ->
        List.iter
          (fun (name, _) ->
            if not (Hashtbl.mem provided (String.uppercase_ascii name)) then set name "")
          (ordinary_environment_bindings (Unix.environment ()));
        List.iter (fun (name, value) -> set name value) requested;
        f ())

  let system_directory () =
    match Charamel_os_win32.system_directory () with
    | Some directory -> directory
    | None -> raise (Unix.Unix_error (Unix.ENOENT, "GetSystemDirectoryW", ""))

  (* Windows has no process groups; a job object is the kernel's counterpart. Every
     process a member starts joins the job too, and [TerminateJobObject] ends them all,
     so a [cmd /c] wrapper cannot leave a grandchild holding the pipes a caller drains.
     The child joins just after [CreateProcess] returns, so a program it starts within
     that instant stays outside. When the system refuses the job, the tree operations
     reach the child alone. *)
  let contain pid =
    match Charamel_os_win32.create_job () with
    | None -> None
    | Some job when Charamel_os_win32.assign_process job ~pid -> Some job
    | Some job ->
        Charamel_os_win32.close_job job;
        None

  (* The job handle lives exactly as long as the [t] that can still stop its members.
     Closing it ends nothing: the job carries no kill-on-close limit, so a program the
     child left running on purpose outlives the handle. *)
  let release { job; _ } = Option.iter Charamel_os_win32.close_job job

  let spawn ?cwd ?env ?(stdin = `Inherit) ?(stdout = `Inherit) ?(stderr = `Inherit) argv =
    (* The temporary directory Windows reports ends in a separator, and [CreateProcess]
       fails such a working directory, so the one spawn strips it here, keeping a bare
       drive root intact, instead of at each caller. *)
    let cwd = Option.map Dirs.strip_trailing_separators cwd in
    match argv with
    | [] -> invalid_arg "Charamel_os.Process.spawn: argv is empty"
    | _ :: _ ->
        (* [Lwt_process] hands the program to [CreateProcess] as its application name,
           and a bare name misses there: [cmd] arrives as ["No such file or directory"]
           even with the system directory on the search path. The absolute path always
           resolves, so a bare name is resolved first — from the current directory, then
           [PATH] — and a miss goes through unchanged so the system reports it exactly
           as before. The command interpreter and the URL handler come from the system
           directory instead, so a checkout cannot supply them. A resolved batch file
           runs through that [cmd.exe] with its absolute path in the command text,
           because [CreateProcess] would otherwise look it up again from the child's
           directory. The lookup runs while [env] is applied, so it reads the child's
           [PATH] and [PATHEXT], not the parent's. *)
        let system_directory = system_directory () in
        let launch () =
          let application, line = Exe.spawn_command ~system_directory argv in
          let stdin', stdin_w = input_redir stdin in
          let stdout', stdout_r = output_redir stdout in
          let stderr', stderr_r = output_redir stderr in
          (* [Lwt_process] writes each argument through [Filename.quote], which always
             quotes and escapes by the C runtime rules; [cmd.exe] reads neither, so a
             quoted ["/c"] and its escaped command text reach it as one quoted command
             name and it answers that the file name syntax is incorrect.
             [Exe.spawn_command] builds the line each program reads, and
             [Lwt_process]'s ["\000"] inline prefix hands it to [CreateProcess]
             unchanged. *)
          let process =
            new Lwt_process.process_none
              (application, [| "\000" ^ line |])
              ?cwd ~stdin:stdin' ~stdout:stdout' ~stderr:stderr'
          in
          let job = contain process#pid in
          let child =
            {
              process;
              job;
              stdin_w;
              stdout_r;
              stderr_r;
              code = Lwt.map exit_code process#status;
              signal = Lwt.map signal_of process#status;
            }
          in
          if Option.is_some job then Gc.finalise release child;
          child
        in
        Mutex.protect env_lock (fun () ->
            match env with Some env -> with_env env launch | None -> launch ())

  let pid { process; _ } = process#pid
  let stdin_w { stdin_w; _ } = get stdin_w "stdin_w"
  let stdout_r { stdout_r; _ } = get stdout_r "stdout_r"
  let stderr_r { stderr_r; _ } = get stderr_r "stderr_r"
  let await { code; _ } = code
  let signal { signal; _ } = signal

  (* [TerminateProcess] fails with [ERROR_ACCESS_DENIED] on a child that has exited
     before [Lwt_process] collected its status, and the handle is this process's own, so
     that answer means the child is already gone, which is not an error. *)
  let terminate { process; _ } =
    try process#terminate
    with Unix.Unix_error (Unix.EACCES, "TerminateProcess", _) -> ()

  let alive { process; _ } = process#state = Lwt_process.Running

  (* There is no graceful request to a tree on Windows: [TerminateProcess] is already
     the only stop {!terminate} has, so asking the tree to stop and forcing it are the
     same [TerminateJobObject], with the exit code {!terminate} uses. *)
  let kill_tree ({ job; _ } as t) =
    match job with
    | Some job when Charamel_os_win32.terminate_job job ~exit_code:1 -> ()
    | Some _ | None -> terminate t

  let terminate_tree = kill_tree
  let group_alive = alive
end
