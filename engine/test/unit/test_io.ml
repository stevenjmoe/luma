open Alcotest
module IO = Luma_driver_raylib.Driver.IO

let with_file f =
  let path = Filename.temp_file "luma" ".bin" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      IO.init ();
      Fun.protect ~finally:IO.shutdown (fun () -> f path))

let async_io () =
  with_file (fun path ->
      let missing = path ^ ".missing" in
      let first = IO.read_file missing in
      let data = Bytes.init 131073 (fun i -> Char.chr (i mod 256)) in
      let expected = Bytes.copy data in

      IO.write_file path data;
      Bytes.fill data 0 (Bytes.length data) 'x';

      let second = IO.read_file path in

      let rec await remaining acc =
        let acc = acc @ IO.pump () in
        if List.length acc >= 2 then acc
        else if remaining = 0 then fail "Timed out waiting for reads"
        else (
          Thread.delay 0.001;
          await (remaining - 1) acc)
      in

      match await 2000 [] with
      | [ File_read_err e; File_read_ok ok ] ->
          check int "failed request" first e.id;
          check string "missing file" missing e.path;
          check int "successful request" second ok.id;
          check string "file" path ok.path;
          check bytes "write snapshot" expected ok.bytes;
          check int "events drained" 0 (List.length (IO.pump ()))
      | _ -> fail "Expected a failed read followed by a successful read")

let shutdown () =
  with_file (fun path ->
      ignore (IO.read_file path);
      IO.write_file path (Bytes.of_string "saved");
      IO.shutdown ();

      check string "pending write" "saved" (In_channel.with_open_bin path In_channel.input_all);
      IO.init ();
      check int "no stale events" 0 (List.length (IO.pump ())))

let tests =
  ( "IO",
    [
      test_case "ordered reads and writes" `Quick async_io;
      test_case "shutdown and restart" `Quick shutdown;
    ] )
