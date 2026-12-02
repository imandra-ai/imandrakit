module Popen = Imandrakit_io.Popen

let ( let@ ) = ( @@ )

(* Hang guard *)
let () = ignore (Unix.alarm 60)

(** Run test [f], reporting [name] on stderr if it raises. *)
let test (name : string) (f : unit -> unit) : unit =
  try f ()
  with e ->
    let bt = Printexc.get_raw_backtrace () in
    Printf.eprintf "Test %S failed\n%!" name;
    Printexc.raise_with_backtrace e bt

let is_killed : (int, exn) result -> bool = function
  | Error Popen.Killed -> true
  | _ -> false

let sh (script : string) : Popen.t = Popen.run "sh" [ "-c"; script ]

(* [Popen.await] called before the child exits returns only at the next ticker
   tick. Wake often instead, so the SIGCHLD handler runs promptly, then await. *)
let await_polling (p : Popen.t) : (int, exn) result =
  while Option.is_none (Popen.stop_time p) do
    Thread.delay 0.01
  done;
  Popen.await p

(* Exit codes
   ========== *)

let () =
  let@ () = test "exit 0" in
  let p = Popen.run "true" [] in
  assert (await_polling p = Ok 0)

let () =
  let@ () = test "non-zero exit code" in
  let p = sh "exit 3" in
  assert (await_polling p = Ok 3)

let () =
  let@ () = test "missing command raises ENOENT" in
  match Popen.run "imandrakit-no-such-command" [] with
  | _ -> failwith "process was spawned"
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

(* Standard streams
   ================ *)

let () =
  let@ () = test "stdout" in
  let p = Popen.run "echo" [ "hello"; "world" ] in
  let (out : string) = p |> Popen.stdout |> In_channel.input_all in
  match await_polling p with
  | Ok 0 ->
    assert (out = "hello world\n");
    ()
  | _ -> failwith "hello"

let () =
  let@ () = test "stderr" in
  let p = sh "echo oops >&2" in
  let err =
    let ic = Popen.stderr p in
    In_channel.input_all ic
  in
  let out =
    let ic = Popen.stdout p in
    In_channel.input_all ic
  in
  assert (await_polling p = Ok 0);
  assert (out = "");
  assert (err = "oops\n")

let () =
  let@ () = test "stdin roundtrip" in
  let p = Popen.run "cat" [] in
  output_string (Popen.stdin p) "a\nb\n";
  close_out (Popen.stdin p);
  let out =
    let ic = Popen.stdout p in
    In_channel.input_all ic
  in
  assert (await_polling p = Ok 0);
  assert (out = "a\nb\n")

let () =
  let@ () = test "custom env" in
  let p =
    Popen.run ~env:[| "IMANDRAKIT_TEST=42" |] "sh"
      [ "-c"; "echo $IMANDRAKIT_TEST" ]
  in
  let out =
    let ic = Popen.stdout p in
    In_channel.input_all ic
  in
  assert (await_polling p = Ok 0);
  assert (out = "42\n")

(* Killing and signals
   =================== *)

let () =
  let@ () = test "kill" in
  let p = Popen.run "sleep" [ "30" ] in
  Popen.kill p;
  assert (is_killed (await_polling p))

let () =
  let@ () = test "signal sigkill" in
  let p = Popen.run "sleep" [ "30" ] in
  Popen.signal p Sys.sigkill;
  assert (is_killed (await_polling p))

let () =
  let@ () = test "killed by external signal" in
  let p = sh "kill -TERM $$" in
  assert (is_killed (await_polling p))

(* Metadata and repeated await
   =========================== *)

let () =
  let@ () = test "pid and timing" in
  let p = Popen.run "sleep" [ "0.2" ] in
  assert (Popen.pid p > 0);
  assert (Option.is_none (Popen.stop_time p));
  assert (Option.is_none (Popen.execution_time p));
  assert (await_polling p = Ok 0);
  match Popen.execution_time p with
  | Some (span : Ptime.span) -> assert (Ptime.Span.to_float_s span >= 0.15)
  | None -> failwith "execution_time missing after await"

let () =
  let@ () = test "await twice" in
  let p = sh "exit 5" in
  let r1 = await_polling p in
  let r2 = Popen.await p in
  assert (r1 = Ok 5);
  assert (r2 = Ok 5)

(* =================== *)

(* With main in [await] and the reaper waiting, no OCaml thread runs the SIGCHLD
   handler, so [await] hangs (caught by the hang guard). Hangs on Linux without
   the fix; passes on macOS either way. *)
let () =
  let@ () = test "reg 32: await while all threads are blocked" in
  let p = Popen.run "sleep" [ "0.05" ] in
  assert (Popen.await p = Ok 0)
