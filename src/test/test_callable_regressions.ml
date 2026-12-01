let local_closure_program callee =
  Printf.sprintf
    {|
      fun entry _ =
        let offset = 10 in
        let factor = 3 in
        let local = fun x -> fun y -> sub (add offset (mul factor x)) y in
        let alias = local in
        let apply = fun x -> %s x 2 in
        let partial = %s 5 in
        let output =
          string_of_int (apply 4) + ":" +
          string_of_int (partial 4) + ":" +
          string_of_int (partial 7)
        in
        let _out = console_out_signal (output :: never) in
        start_event_loop ()
    |}
    callee callee

let cases = [
  "nested global closure aliases",
    {|
      fun make offset = fun x -> fun y -> sub (add offset x) y
      let global = make 20
      let first_alias = global
      let second_alias = first_alias
      let partial = second_alias 7
      let initialized = partial 2
      fun apply x = second_alias x 3
      fun entry _ =
        let applied = second_alias 8 1 in
        let output =
          string_of_int initialized + ":" +
          string_of_int (apply 4) + ":" +
          string_of_int applied
        in
        let _out = console_out_signal (output :: never) in
        start_event_loop ()
    |},
    "25:21:27";
  "captured local closure alias", local_closure_program "alias", "20:21:18";
  "annotated captured local closure alias",
    local_closure_program "((alias : Int -> Int -> Int) : Int -> Int -> Int)",
    "20:21:18";
  "annotated global closure alias",
    {|
      fun make offset = fun x -> add offset x
      let global = make 20
      let alias = global
      let initialized = ((alias : Int -> Int) : Int -> Int) 7
      fun apply x = (alias : Int -> Int) x
      fun entry _ =
        let output = string_of_int initialized + ":" + string_of_int (apply 4) in
        let _out = console_out_signal (output :: never) in
        start_event_loop ()
    |},
    "27:24";
  "annotated conditional callee",
    {|
      fun inc x = add x 1
      fun apply choose x =
        let offset = 5 in
        let local = fun n -> mul offset n in
        ((if choose then inc else local) : Int -> Int) x
      fun entry _ =
        let output = string_of_int (apply true 7) + ":" + string_of_int (apply false 4) in
        let _out = console_out_signal (output :: never) in
        start_event_loop ()
    |},
    "8:20";
]

let tests =
  List.map
    (fun (name, program, expected) ->
      Alcotest.test_case name `Quick (fun () ->
        let outputs, status = Test_end_to_end.run_console_program ~program ~input:"trigger" () in
        (match status with
         | Unix.WEXITED code -> Alcotest.(check int) "process exit code" 0 code
         | Unix.WSIGNALED signal -> Alcotest.failf "Process was terminated by signal %d" signal
         | Unix.WSTOPPED signal -> Alcotest.failf "Process was stopped by signal %d" signal);
        Alcotest.(check (list string)) "stdout" [expected] outputs))
    cases
