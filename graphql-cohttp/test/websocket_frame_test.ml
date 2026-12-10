(* A raw websocket client talking to a cohttp server that serves
   [make_callback] on a loopback TCP socket. *)

open Lwt.Infix

let schema =
  Graphql_lwt.Schema.(
    schema []
      ~subscriptions:
        [
          subscription_field "count" ~typ:(non_null int)
            ~args:Arg.[]
            ~resolve:(fun _info ->
              Lwt_result.return (Lwt_stream.of_list [ 1; 2; 3 ], fun () -> ()));
        ])

let with_server ?max_frame_length f =
  let fd = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt.catch
    (fun () ->
      Lwt_unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
      >|= fun () -> Lwt_unix.listen fd 8)
    (fun exn -> Lwt_unix.close fd >>= fun () -> Lwt.fail exn)
  >>= fun () ->
  let addr = Lwt_unix.getsockname fd in
  let stop, stopper = Lwt.wait () in
  let callback =
    Request_test.Graphql_cohttp_lwt.make_callback ?max_frame_length
      (fun _req -> ())
      schema
  in
  let server =
    Cohttp_lwt_unix.Server.create ~stop
      ~mode:(`TCP (`Socket fd))
      (Cohttp_lwt_unix.Server.make_response_action ~callback ())
  in
  Lwt.finalize
    (fun () -> f addr)
    (fun () ->
      Lwt.wakeup stopper ();
      server)

let read_exactly ic n =
  let buf = Bytes.create n in
  Lwt_io.read_into_exactly ic buf 0 n >|= fun () -> Bytes.to_string buf

(* Sends the upgrade request and reads the response headers. *)
let upgrade ic oc =
  Lwt_io.write oc
    "GET /graphql HTTP/1.1\r\n\
     Host: localhost\r\n\
     Connection: Upgrade\r\n\
     Upgrade: websocket\r\n\
     Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
     Sec-WebSocket-Version: 13\r\n\
     \r\n"
  >>= fun () ->
  Lwt_io.flush oc >>= fun () ->
  Lwt_io.read_line ic >>= fun status ->
  Alcotest.(check string)
    "status line" "HTTP/1.1 101 Switching Protocols" (String.trim status);
  let rec skip_headers () =
    Lwt_io.read_line ic >>= fun line ->
    if String.trim line = "" then Lwt.return_unit else skip_headers ()
  in
  skip_headers ()

(* Opens a websocket connection and passes its socket and channels to [f] once
   the server has answered the upgrade request. *)
let with_connection addr f =
  let fd = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt.finalize
    (fun () ->
      Lwt_unix.connect fd addr >>= fun () ->
      let ic = Lwt_io.of_fd ~close:Lwt.return ~mode:Lwt_io.input fd in
      let oc = Lwt_io.of_fd ~close:Lwt.return ~mode:Lwt_io.output fd in
      upgrade ic oc >>= fun () -> f fd ic oc)
    (fun () -> Lwt_unix.close fd)

(* The header of a masked client frame announcing [len] bytes of payload. *)
let frame_header ~opcode len =
  let byte n = String.make 1 (Char.chr n) in
  let first = byte (0x80 lor opcode) in
  if Int64.compare len 0L >= 0 && Int64.compare len 126L < 0 then
    first ^ byte (0x80 lor Int64.to_int len)
  else if Int64.compare len 0L >= 0 && Int64.compare len 0x10000L < 0 then (
    let ext = Bytes.create 2 in
    EndianBytes.BigEndian.set_int16 ext 0 (Int64.to_int len);
    first ^ byte (0x80 lor 126) ^ Bytes.to_string ext )
  else
    let ext = Bytes.create 8 in
    EndianBytes.BigEndian.set_int64 ext 0 len;
    first ^ byte (0x80 lor 127) ^ Bytes.to_string ext

let mask = "\x12\x34\x56\x78"

let masked payload =
  String.mapi
    (fun i c -> Char.chr (Char.code c lxor Char.code mask.[i mod 4]))
    payload

let send oc data = Lwt_io.write oc data >>= fun () -> Lwt_io.flush oc

let send_frame oc ~opcode payload =
  send oc
    ( frame_header ~opcode (Int64.of_int (String.length payload))
    ^ mask ^ masked payload )

let send_text oc payload = send_frame oc ~opcode:1 payload

(* Reads an unmasked server frame and returns its opcode and payload. *)
let read_frame ic =
  read_exactly ic 2 >>= fun hdr ->
  let opcode = Char.code hdr.[0] land 0xf in
  ( match Char.code hdr.[1] land 0x7f with
  | 126 -> read_exactly ic 2 >|= fun s -> EndianString.BigEndian.get_uint16 s 0
  | 127 ->
      read_exactly ic 8 >|= fun s ->
      Int64.to_int (EndianString.BigEndian.get_int64 s 0)
  | len -> Lwt.return len )
  >>= fun len ->
  read_exactly ic len >|= fun payload -> (opcode, payload)

let check_end_of_connection ic =
  Lwt.catch
    (fun () ->
      read_frame ic >|= fun _ -> Alcotest.fail "Expected end of connection")
    (function End_of_file -> Lwt.return_unit | exn -> Lwt.fail exn)

let check_closed_with ic code =
  read_frame ic >>= fun (opcode, payload) ->
  Alcotest.(check int) "close opcode" 8 opcode;
  Alcotest.(check int)
    "close code" code
    (EndianString.BigEndian.get_uint16 payload 0);
  check_end_of_connection ic

let read_message ic =
  read_frame ic >|= fun (opcode, payload) ->
  Alcotest.(check int) "text opcode" 1 opcode;
  Yojson.Basic.from_string payload

let check_message ic ~typ expected_payload =
  read_message ic >|= fun json ->
  let open Yojson.Basic.Util in
  Alcotest.(check string) "type" typ (json |> member "type" |> to_string);
  Alcotest.(check string)
    "payload"
    (Yojson.Basic.to_string expected_payload)
    (Yojson.Basic.to_string (json |> member "payload"))

(* Bytes allocated by the whole process while [f] runs. *)
let allocated_during f =
  let before = Gc.allocated_bytes () in
  f () >|= fun () -> Gc.allocated_bytes () -. before

let check_small_allocation allocated =
  if allocated > 1048576. then
    Alcotest.failf "%.0f bytes allocated, expected less than 1 MiB" allocated

let max_frame_length = 256

let test name f =
  ( name, `Quick, fun () -> Lwt_main.run (Lwt_unix.with_timeout 10. f) )

let suite =
  [
    test "subscription with frames up to the limit" (fun () ->
        with_server ~max_frame_length @@ fun addr ->
        with_connection addr @@ fun _ ic oc ->
        send_text oc {|{"type":"connection_init"}|} >>= fun () ->
        check_message ic ~typ:"connection_ack" `Null >>= fun () ->
        let start =
          {|{"type":"start","id":"1",|}
          ^ {|"payload":{"query":"subscription { count }"}}|}
        in
        (* JSON whitespace pads the frame to exactly the limit. *)
        let start =
          start ^ String.make (max_frame_length - String.length start) ' '
        in
        send_text oc start >>= fun () ->
        let data n = `Assoc [ ("data", `Assoc [ ("count", `Int n) ]) ] in
        check_message ic ~typ:"data" (data 1) >>= fun () ->
        check_message ic ~typ:"data" (data 2) >>= fun () ->
        check_message ic ~typ:"data" (data 3) >>= fun () ->
        check_message ic ~typ:"complete" `Null);
    test "frame longer than a read chunk" (fun () ->
        with_server @@ fun addr ->
        with_connection addr @@ fun _ ic oc ->
        send_text oc ({|{"type":"connection_init"}|} ^ String.make 10_000 ' ')
        >>= fun () -> check_message ic ~typ:"connection_ack" `Null);
    test "control frames are not subject to the limit" (fun () ->
        with_server ~max_frame_length:0 @@ fun addr ->
        with_connection addr @@ fun _ ic oc ->
        send_frame oc ~opcode:9 "ping" >>= fun () ->
        read_frame ic >|= fun (opcode, _) ->
        Alcotest.(check int) "pong opcode" 10 opcode);
    test "control frame longer than 125 bytes is refused" (fun () ->
        with_server @@ fun addr ->
        with_connection addr @@ fun _ ic oc ->
        send_frame oc ~opcode:9 (String.make 126 'a') >>= fun () ->
        check_closed_with ic 1002);
    test "frame over the limit is refused" (fun () ->
        with_server ~max_frame_length @@ fun addr ->
        with_connection addr @@ fun _ ic oc ->
        send oc (frame_header ~opcode:1 (Int64.of_int (max_frame_length + 1)))
        >>= fun () -> check_closed_with ic 1009);
    test "huge frame is refused without allocating it" (fun () ->
        with_server @@ fun addr ->
        with_connection addr @@ fun _ ic oc ->
        allocated_during (fun () ->
            (* 16 GiB *)
            send oc (frame_header ~opcode:1 0x4_0000_0000L) >>= fun () ->
            check_closed_with ic 1009)
        >|= check_small_allocation);
    test "64-bit length with the most significant bit set is refused"
      (fun () ->
        with_server @@ fun addr ->
        with_connection addr @@ fun _ ic oc ->
        send oc (frame_header ~opcode:1 0x8000_0000_0000_0005L) >>= fun () ->
        check_closed_with ic 1002);
    test "memory grows with the data received" (fun () ->
        (* Much more than what [check_small_allocation] accepts. *)
        let len = 16 * 1024 * 1024 in
        with_server ~max_frame_length:len @@ fun addr ->
        with_connection addr @@ fun fd ic oc ->
        allocated_during (fun () ->
            (* Announce a frame at the limit, but send only 1000 bytes of it
               before closing the connection. Only cohttp 5, whose [IO.read]
               allocates the requested size up front, needs the reads in
               chunks to pass. *)
            send oc
              ( frame_header ~opcode:1 (Int64.of_int len)
              ^ mask ^ String.make 1000 'a' )
            >>= fun () ->
            Lwt_unix.shutdown fd Unix.SHUTDOWN_SEND;
            check_end_of_connection ic)
        >|= check_small_allocation);
    ( "negative limit is refused",
      `Quick,
      fun () ->
        Alcotest.check_raises "make_callback"
          (Invalid_argument
             "Graphql_cohttp.make_callback: negative max_frame_length")
          (fun () ->
            let (_ : _ Request_test.Graphql_cohttp_lwt.callback) =
              Request_test.Graphql_cohttp_lwt.make_callback
                ~max_frame_length:(-1)
                (fun _req -> ())
                schema
            in
            ()) );
  ]
