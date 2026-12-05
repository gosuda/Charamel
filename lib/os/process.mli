(** Child programs: start, talk to, wait for, and stop.

    {2 POSIX}

    A child is started with [posix_spawnp] — which searches [PATH] for a program naming no
    directory separator — never with [fork]: once [Lwt_process] or any other component has
    started a [Lwt_preemptive] worker thread, forking this process would copy a runtime
    whose locks may be held by threads that do not exist in the child, and [Lwt_process]'s
    own documentation warns against exactly that combination. [posix_spawnp] is a single
    system call into libc, so the window in which that could matter does not open. The
    child is placed in a process group of its own by [POSIX_SPAWN_SETPGROUP], which is
    what gives {!val:kill_tree} something to signal.

    A [`Pipe] stream is a named pipe that this process creates under
    [Filename.temp_dir_name], opens before spawning, and hands to the child by {e path}
    through [posix_spawn_file_actions_addopen]: a descriptor number never has to cross
    between [Unix.file_descr] and a raw [int], because there is no such conversion in
    either direction. The parent opens the stdin end [O_RDWR] and the output ends
    [O_RDONLY], all [O_NONBLOCK], so no side waits for the other and the child never
    blocks in its own [open]. Because the parent's write end is [O_RDWR], the child sees
    end-of-file on its stdin when the caller closes {!val:stdin_w} rather than when the
    program exits. The pipes are deleted when the child is reaped.

    [Lwt_unix.wait4] is started as soon as the child exists, so the status is collected
    even for a caller that never awaits, and {!val:alive} and {!val:await} agree.

    {2 Windows}

    The same operations go through [Lwt_process], whose [CreateProcess]-based spawn has no
    fork to avoid and whose redirection arguments provide [Keep], [Dev_null] and private
    pipes natively. There are no process groups, so the child is placed in a job object of
    its own right after [CreateProcess] returns: every program it starts joins that job,
    and the tree operations end the job. A program the child starts before it joins, or a
    child the system refuses to place in a job, stays outside, and the tree operations
    then reach the child alone. Two more Windows differences are visible here, and both
    are documented rather than papered over: a bare program name is resolved before the
    spawn through [Charamel_os.Exe.for_spawn] — the current directory first, then [PATH]
    with [PATHEXT] — and handed over as the absolute path it answers, because
    [CreateProcess] misses a bare name passed as its application name; and [argv] reaches
    the child as the one command line [Charamel_os.Exe.spawn_command] builds, which the
    child splits again — by the C runtime rules for most programs, while the words after
    [cmd.exe]'s [/c] are its command text, verbatim. With [~env], the lookup reads the
    [PATH] and [PATHEXT] of [env], the environment the child receives, not the parent's.
    The system's per-drive working directories are inherited even with [~env]. The command
    interpreter ([cmd]) and the URL handler ([rundll32]) are never searched: they come
    from the system directory [GetSystemDirectoryW] reports, so a file in an untrusted
    working directory or on [PATH] cannot replace them. A program that resolves to a batch
    file runs through that [cmd.exe] with the script's absolute path and its arguments
    quoted for the command interpreter, so the script the parent resolved is the one that
    runs and an argument is never read as command text. *)

type t = Os_platform.Process.t
(** A running child together with the channels that reach it. *)

type redir = Os_platform.Process.redir
(** What to do with one of the child's standard descriptors. *)

val spawn :
  ?cwd:string ->
  ?env:string array ->
  ?stdin:redir ->
  ?stdout:redir ->
  ?stderr:redir ->
  string list ->
  t
(** [spawn argv] starts [argv], the program first and then its arguments, in [cwd] with
    the environment [env] — both defaulting to the current ones; [env] replaces the
    environment rather than adding to it. Each redirection defaults to [`Inherit], which
    is what a program that should simply share the parent's terminal wants, and [`Null]
    sends output to [/dev/null] or [NUL].
    @raise Invalid_argument
      when [argv] is empty, or on Windows when a batch file argument holds a line break.
    @raise Unix_error
      when the program cannot be started, including a [PATH] miss ([ENOENT]). *)

val pid : t -> int
(** The child's process id, which is also its process-group id on POSIX. *)

val stdin_w : t -> Lwt_io.output_channel
(** The writing end of the child's stdin. Closing it is how a caller says "input is over":
    the child reads end-of-file.
    @raise Invalid_argument when [~stdin] was not [`Pipe]. *)

val stdout_r : t -> Lwt_io.input_channel
(** The reading end of the child's stdout.
    @raise Invalid_argument when [~stdout] was not [`Pipe]. *)

val stderr_r : t -> Lwt_io.input_channel
(** The reading end of the child's stderr.
    @raise Invalid_argument when [~stderr] was not [`Pipe]. *)

val await : t -> int Lwt.t
(** [await t] is the child's exit code: the status it exited with, or [128 + n] when a
    signal [n] killed it — the shell convention, and the only one that survives being
    reported as an integer. Stopped children are reported the same way as signalled ones,
    since [wait4] only observes a stop when [WUNTRACED] was asked for and it is not.
    Calling it repeatedly is safe; the wait began at {!val:spawn}. *)

val signal : t -> int option Lwt.t
(** [signal t] settles with the child, like {!val:await}: [Some n] when signal [n] stopped
    it and [None] when it exited on its own — disambiguating the cases {!val:await} folds
    into [128 + n]. *)

val terminate : t -> unit
(** Ask the child to stop: [SIGTERM] to the child itself on POSIX, [TerminateProcess] with
    exit code 1 on Windows, where [TerminateProcess] is the only one of the two that
    works. A child that has already exited is not an error. This does not touch a
    [SIGTERM]-ignoring grandchild; {!val:kill_tree} is for that. *)

val kill_tree : t -> unit
(** Force the child, and everything still in its process group, to stop with [SIGKILL]. On
    Windows the child's job object stands in for the group: [TerminateJobObject] ends
    every process in it with exit code 1, so a grandchild of a [cmd /c] wrapper stops with
    the wrapper. *)

val alive : t -> bool
(** Whether the child is still running, as far as the reaper has noticed: [true] until the
    promise {!val:await} returns settles, which means a stopped or just-exited child not
    yet collected still answers [true]. *)

val grace : float
(** {!val:stop}'s default graceful window, in seconds: the time a child is given to react
    to the first request before it is forced away. *)

val terminate_tree : t -> unit
(** Ask the child and everything in its process group to stop with [SIGTERM], ignoring a
    group that is already gone or refuses the signal. Use it when the child is a shell
    wrapper whose grandchildren must also be told to stop; {!val:terminate} reaches only
    the child. Windows has no request to stop, so this is {!val:kill_tree} there. *)

val group_alive : t -> bool
(** Whether the child's process group still holds a live member, tested with signal [0]. A
    group this process may not signal counts as alive. On Windows this is {!val:alive}:
    the job is not polled, because the console host the system can start beside a console
    child stays in the job a moment after the child exits. *)

val stop : ?grace:float -> t -> unit Lwt.t
(** [stop ?grace t] ends the child and everything still in its process group: it asks them
    to stop with {!val:terminate_tree}, gives the child until [grace] seconds (default
    {!val:grace}) to leave on its own, and then forces whatever is still in the group away
    with {!val:kill_tree}. The wait ends as soon as the child exits, so a child that
    leaves promptly costs nothing. It never waits for the exit status, which {!val:await}
    reports separately, and it signals nothing once the group is empty, so a recycled
    process id is never reached. *)

val stop_after_grace : ?grace:float -> t -> unit Lwt.t
(** [stop_after_grace ?grace t] is {!val:stop} for a caller that must hold the whole
    window open instead of returning as soon as the child is gone: the group is asked to
    stop, the full [grace] seconds elapse, and whatever is still in the group is then
    forced away. Use it where a deadline owns the kill and the caller measures the window
    it waited. *)
