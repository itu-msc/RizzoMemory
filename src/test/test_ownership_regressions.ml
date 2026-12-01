let check_ownership_tick_outputs ~program ~inputs ~expected =
  let outputs, status =
    Test_end_to_end.run_console_program ~program ~input:(String.concat "\n" inputs) ()
  in
  Alcotest.(check (list string)) "outputs in tick order" expected outputs;
  match status with
  | Unix.WEXITED code -> Alcotest.(check int) "process exit code" 0 code
  | Unix.WSIGNALED signal -> Alcotest.failf "Process was terminated by signal %d" signal
  | Unix.WSTOPPED signal -> Alcotest.failf "Process was stopped by signal %d" signal

let test_borrowed_values_survive_signal_ticks () =
  let program =
    {|
      let shared_pair = ("north", "south")
      let shared_outer = (("east", "west"), 0)

      fun render_pair (left, right) = left + "," + right

      fun render_shared_pair _ =
        let flipped =
          match shared_pair with
          | (left, right) -> (right, left)
        in
        render_pair shared_pair + "/" + render_pair flipped

      fun render_projected_pair _ =
        let flipped =
          match fst shared_outer with
          | (left, right) -> (right, left)
        in
        render_pair (fst shared_outer) + "/" + render_pair flipped

      fun render_borrowed_tick label =
        label + ":" + render_shared_pair () + ":" + render_projected_pair ()

      fun entry _ =
        let input = "initial" :: mk_sig_of_channel console in
        let _output = console_out_signal (map render_borrowed_tick input) in
        start_event_loop ()
    |}
  in
  let inputs = ["alpha"; "beta"; "alpha"; "gamma"] in
  let expected =
    List.map
      (fun label -> label ^ ":north,south/south,north:east,west/west,east")
      ("initial" :: inputs)
  in
  check_ownership_tick_outputs ~program ~inputs ~expected

let test_owned_local_reuses_parcel_across_branches () =
  let program =
    {|
      type Parcel =
        | Forward (String, String)
        | Backward (String, String)

      fun make_parcel label =
        let first = label + ".first" in
        let second = label + ".second" in
        if label == "reverse" then Backward (first, second)
        else Forward (first, second)

      fun transform_owned label =
        let owned = make_parcel label in
        match owned with
        | Forward (first, second) ->
            if label == "keep" then Forward (first, second)
            else Backward (second, first)
        | Backward (first, second) -> Forward (second, first)

      fun render_parcel parcel =
        match parcel with
        | Forward (first, second) -> "forward:" + first + "," + second
        | Backward (first, second) -> "backward:" + first + "," + second

      fun render_owned_tick label = render_parcel (transform_owned label)

      fun entry _ =
        let input = "initial" :: mk_sig_of_channel console in
        let _output = console_out_signal (map render_owned_tick input) in
        start_event_loop ()
    |}
  in
  let initial = ("initial", "backward", true) in
  let cases =
    [
      ("keep", "forward", false);
      ("reverse", "forward", true);
      ("alpha", "backward", true);
      ("keep", "forward", false);
      ("reverse", "forward", true);
      ("beta", "backward", true);
    ]
  in
  let expected =
    List.map
      (fun (label, tag, swap) ->
        let first = label ^ ".first" in
        let second = label ^ ".second" in
        let left, right = if swap then second, first else first, second in
        Printf.sprintf "%s:%s,%s" tag left right)
      (initial :: cases)
  in
  let inputs = List.map (fun (label, _, _) -> label) cases in
  check_ownership_tick_outputs ~program ~inputs ~expected

let tests = [
  "borrowed values survive repeated signal ticks", `Quick, test_borrowed_values_survive_signal_ticks;
  "owned local reuses parcel across branches", `Quick, test_owned_local_reuses_parcel_across_branches;
]
