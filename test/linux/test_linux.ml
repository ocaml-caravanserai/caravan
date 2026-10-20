(* The test_linux suite (plan-m2 K17): the behavior of caravan on the OS, in
   Weft_linux.run. Each test runs one time on 1 domain and one time on 4
   domains. A test waits for events, never for a time. The only real-time item
   is the failure limit of 10 s for each test. *)

open Windtrap
open Weft
open Caravan
module Buf_reader = Private.Buf_reader

let loopback = Server_support.loopback

let config = Server_support.config

let read_response = Server_support.read_response

let get = Server_support.get

(* The failure limit stops a test that hangs. It is not a wait for an event. *)
let limit = Span.s 10

(* [in_world ~domains f] runs [f] in a new Linux world with [domains] domains.
   After the failure limit, the world cancels [f], and the test fails. *)
let in_world ~domains f =
  Weft_linux.run ~domains (fun () ->
      match Fiber.with_timeout Mono limit f with
      | v ->
          v
      | exception Fiber.Timeout ->
          fail "the test did not end before the failure limit of 10 s" )

(* The number of open socket fds of the process: the targets of /proc/self/fd
   that start with "socket:". The world has other fds (epoll, timerfd, eventfd)
   and its thread pool can open and close fds, so the tests count only the
   sockets (spec-tests 6.2). *)
let socket_fds () =
  let is_socket fd =
    match Unix.readlink ("/proc/self/fd/" ^ fd) with
    | target ->
        String.starts_with ~prefix:"socket:" target
    | exception Unix.Unix_error _ ->
        (* The fd of the readdir closed before the readlink. *)
        false
  in
  List.length
    (List.filter is_socket (Array.to_list (Sys.readdir "/proc/self/fd")))

(* [in_world_with_no_leak ~msg ~domains f] is [in_world ~domains f], and it
   makes sure that the process has the same socket fds after the world as before
   it. The count is outside the world: if a different domain has a registration
   of a socket, weft does the close(2) later, on the thread of that domain. The
   world ends only after each close(2) of the sockets that fibers closed. *)
let in_world_with_no_leak ~msg ~domains f =
  let before = socket_fds () in
  in_world ~domains f ;
  equal int ~msg before (socket_fds ())

(* [with_refused_port f] calls [f port] with a port that refuses connections: a
   socket that is bound and does not listen. The socket keeps the port, so a
   different process cannot take it during [f]. Call it outside a world: it uses
   [Unix]. *)
let with_refused_port f =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close s)
  @@ fun () ->
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) ;
  match Unix.getsockname s with
  | Unix.ADDR_INET (_, port) ->
      f port
  | Unix.ADDR_UNIX _ ->
      fail "the socket has no port"

let port_of server =
  match Server.local_addr server with
  | Net.Tcp (_, port) ->
      port
  | Net.Unix _ ->
      fail "the server has no port"

let url ?(host = "127.0.0.1") port path =
  Printf.sprintf "http://%s:%d%s" host port path

let read_one flow = Flow.read flow (Bytes.create 1) 0 1

(* [find_sub sub s] is the index of the first [sub] in [s], if one. *)
let find_sub sub s =
  let n = String.length sub in
  let rec at i =
    if i + n > String.length s then None
    else if String.sub s i n = sub then Some i
    else at (i + 1)
  in
  at 0

(* 1. EADDRINUSE *)

let in_use ~domains () =
  in_world_with_no_leak ~msg:"the socket fds after the two starts" ~domains
  @@ fun () ->
  Server_support.with_server (fun server ->
      let second =
        Fiber.scope (fun sw ->
            match
              Server.start
                ~config:{config with addr= Server.local_addr server}
                sw Server_support.handler
            with
            | s ->
                Server.abort s ; Server.wait s ; "a second server started"
            | exception Net.Error (In_use, _) ->
                "In_use" )
      in
      equal string ~msg:"the second start" "In_use" second ;
      let flow, r = Server_support.connect server in
      Flow.write_string flow (get "/hello") ;
      equal string ~msg:"the first server serves" {|200 "hello"|}
        (read_response r) ;
      Flow.close flow )

(* 2. ECONNREFUSED *)

let refused ~domains () =
  with_refused_port
  @@ fun port ->
  in_world ~domains
  @@ fun () ->
  let cause =
    Caravan_client.run (fun c ->
        match Caravan_client.get c (url port "/") with
        | _ ->
            "a response"
        | exception Caravan_client.Error (Connect cause) ->
            cause )
  in
  equal string ~msg:"the cause of Error (Connect _)" "Connection refused" cause

(* 3. Clients during a shutdown *)

(* [shutdown_client addr ~answered ~ten] connects to [addr], sends a request
   that closes the connection and reads the response. The tenth answered client
   fills [ten]. A client that comes during the shutdown can get a refused
   connect, a reset or the end of the stream. *)
let shutdown_client addr ~answered ~ten () =
  match Tcp.connect addr with
  | exception Net.Error ((Refused | Reset), _) ->
      ()
  | flow -> (
      Fun.protect ~finally:(fun () -> Flow.close flow)
      @@ fun () ->
      match
        Flow.write_string flow (get ~conn:"close" "/hello") ;
        read_response (Buf_reader.of_flow flow)
      with
      | response ->
          equal string {|200 "hello" close|} response ;
          if Atomic.fetch_and_add answered 1 = 9 then
            ignore (Ivar.try_fill ten ())
      | exception (Flow.Closed | Buf_reader.Eof) ->
          () )

let clients_during_shutdown ~domains () =
  in_world_with_no_leak ~msg:"the socket fds after the shutdown" ~domains
  @@ fun () ->
  Fiber.scope (fun sw ->
      let server =
        Server.start
          ~config:{config with max_connections= 8}
          sw Server_support.handler
      in
      let addr = Server.local_addr server in
      let answered = Atomic.make 0 and ten = Ivar.create () in
      Fiber.scope (fun clients ->
          for _ = 1 to 50 do
            Fiber.fork clients (shutdown_client addr ~answered ~ten)
          done ;
          (* The shutdown comes while the other clients connect, wait in the
             queue or get their responses. *)
          sync (Ivar.read ten) ;
          Server.shutdown server ;
          Server.wait server ) )

(* 4. The fds of the client *)

let client_fds ~domains () =
  with_refused_port
  @@ fun refused ->
  in_world_with_no_leak ~msg:"the socket fds after the client and the server"
    ~domains
  @@ fun () ->
  Server_support.with_server (fun server ->
      Caravan_client.run (fun c ->
          let resp = Caravan_client.get c (url (port_of server) "/hello") in
          equal string ~msg:"the GET" "hello"
            (Body.to_string (Caravan_client.body resp)) ;
          match Caravan_client.get c (url refused "/") with
          | _ ->
              fail "a response from a refused port"
          | exception Caravan_client.Error (Connect _) ->
              () ) )

(* 5 and 6. Caravan_run.run in a child process *)

(* The child program, serve_until_signal.exe. The rule of test/linux/dune gives
   its path. *)
let program () = Sys.getenv "CARAVAN_SERVE_UNTIL_SIGNAL"

let status =
  let pp ppf : Process.status -> unit = function
    | Exited n ->
        Format.fprintf ppf "Exited %d" n
    | Signaled SIGINT ->
        Format.pp_print_string ppf "Signaled SIGINT"
    | Signaled SIGTERM ->
        Format.pp_print_string ppf "Signaled SIGTERM"
    | Signaled SIGKILL ->
        Format.pp_print_string ppf "Signaled SIGKILL"
    | Signaled _ ->
        Format.pp_print_string ppf "Signaled (a different signal)"
  in
  Testable.make ~pp ~equal:( = )

(* [lines pipe] gives a function that reads the next CRLF line of [pipe]. *)
let lines pipe =
  let pending = Buffer.create 64 and chunk = Bytes.create 256 in
  let rec next () =
    let s = Buffer.contents pending in
    match String.index_opt s '\r' with
    | Some i when i + 1 < String.length s && s.[i + 1] = '\n' ->
        Buffer.clear pending ;
        Buffer.add_substring pending s (i + 2) (String.length s - i - 2) ;
        String.sub s 0 i
    | _ -> (
      match Pipe.read pipe chunk 0 (Bytes.length chunk) with
      | 0 ->
          fail "the output of the program ended"
      | n ->
          Buffer.add_subbytes pending chunk 0 n ;
          next () )
  in
  next

(* [with_program f] starts the child program and calls [f p line], with [line
   ()] the next line of the output of the child. [f] waits for the child. If [f]
   raises, also at the failure limit, the child gets SIGKILL: only this child,
   by its pidfd. *)
let with_program f =
  let p = Process.spawn ~stdout:Piped (program ()) [] in
  let out = Option.get (Process.stdout p) in
  let waited = ref false in
  let wait () =
    let s = Process.wait p in
    waited := true ;
    s
  in
  Fun.protect
    ~finally:(fun () ->
      Fiber.shield (fun () ->
          Pipe.close out ;
          if not !waited then begin
            Process.kill p SIGKILL ;
            ignore (Process.wait p)
          end ) )
    (fun () -> f p (lines out) wait)

(* The talk with the child uses plain [Net], not caravan: thus these tests reach
   no mutant of caravan (spec-tests 6.1). *)
let send_get port path =
  let sock = Net.connect (Net.Tcp ("127.0.0.1", port)) in
  Net.write sock (Printf.sprintf "GET %s HTTP/1.1\r\nHost: x\r\n\r\n" path) ;
  sock

(* [response sock] reads [sock] to its end, and gives the summary of the
   response, as [Server_support.summary] does. *)
let response sock =
  let out = Buffer.create 256 and buf = Bytes.create 4096 in
  let rec read () =
    match Net.read sock buf 0 4096 with
    | 0 ->
        ()
    | n ->
        Buffer.add_subbytes out buf 0 n ;
        read ()
  in
  read () ;
  let s = Buffer.contents out in
  match String.split_on_char '\n' s with
  | status :: _ when String.length s > 12 -> (
      let code = int_of_string (String.sub status 9 3) in
      let lower = String.lowercase_ascii s in
      let close = Option.is_some (find_sub "\r\nconnection: close\r\n" lower) in
      match find_sub "\r\n\r\n" s with
      | Some i ->
          Server_support.summary code
            (String.sub s (i + 4) (String.length s - i - 4))
            close
      | None ->
          "no end of the head: " ^ s )
  | _ ->
      Printf.sprintf "no response (%S)" s

let sigterm_ends_request ~domains () =
  in_world ~domains
  @@ fun () ->
  with_program
  @@ fun p line wait ->
  let port = int_of_string (line ()) in
  let sock = send_get port "/slow" in
  Fun.protect ~finally:(fun () -> Net.close sock)
  @@ fun () ->
  equal string "started" (line ()) ;
  Process.kill p SIGTERM ;
  (* /slow gives "timeout" after 2 s with no stop. *)
  equal string ~msg:"the response" {|200 "done" close|} (response sock) ;
  (* The linger of the server waits for the end of our stream. *)
  Net.close sock ;
  equal status ~msg:"the exit" (Exited 0) (wait ())

let third_sigint ~domains () =
  in_world ~domains
  @@ fun () ->
  with_program
  @@ fun p line wait ->
  let port = int_of_string (line ()) in
  let sock = send_get port "/deaf" in
  Fun.protect ~finally:(fun () -> Net.close sock)
  @@ fun () ->
  (* The OS merges two signals of one type that wait. Thus the test waits for
     the line that shows the effect of a signal before it sends the next. *)
  equal string "started" (line ()) ;
  Process.kill p SIGINT ;
  equal string "stopping" (line ()) ;
  Process.kill p SIGINT ;
  equal string "cancelled" (line ()) ;
  (* The handler waits 10 s, deaf to the cancel. Thus a child that does not end
     at the third signal passes the failure limit. *)
  Process.kill p SIGINT ;
  equal status ~msg:"the exit" (Signaled SIGINT) (wait ())

(* 7. N9 *)

(* [with_tcp_pair f] calls [f ~client ~server] with the two sockets of a TCP
   connection on the loopback interface. *)
let with_tcp_pair f =
  let l = Tcp.Listener.listen loopback in
  Fun.protect ~finally:(fun () -> Tcp.Listener.close l)
  @@ fun () ->
  let client = Net.connect (Tcp.Listener.addr l) in
  Fun.protect ~finally:(fun () -> Net.close client)
  @@ fun () ->
  let server, _ = Tcp.Listener.accept l in
  Fun.protect ~finally:(fun () -> Net.close server)
  @@ fun () -> f ~client ~server

let linger_then_close ~domains () =
  in_world ~domains
  @@ fun () ->
  with_tcp_pair
  @@ fun ~client ~server ->
  let client = Tcp.flow client in
  let server = Server_support.counted (Tcp.flow server) in
  Flow.write_string client "req" ;
  Flow.shutdown_send client ;
  let deadline = Private.Deadline.from_now (Span.s 5) in
  Flow.set_read_deadline server.flow deadline ;
  Flow.linger server.flow ~max:100 ;
  equal int ~msg:"the bytes that the linger read" 3
    (Atomic.get server.read_bytes) ;
  is_false ~msg:"the linger ends before its deadline"
    (Private.Deadline.has_passed deadline) ;
  Flow.close server.flow ;
  (* A close with unread input sends a reset. After the linger, no input
     stays. *)
  equal int ~msg:"the end of the stream, not a reset" 0 (read_one client)

(* 8. N11 *)

let shutdown_after_reset ~domains () =
  in_world ~domains
  @@ fun () ->
  with_tcp_pair
  @@ fun ~client ~server ->
  let server = Tcp.flow server in
  Net.reset client ;
  (* The read waits for the reset itself. *)
  raises Flow.Closed (fun () -> read_one server) ;
  (* Linux gives ENOTCONN. *)
  Flow.shutdown_send server ;
  Flow.close server

(* 9. The names of three accept errors. weft 4cb5868 gave their strerror text,
   and weft ae27e3d gives their names. [classify] knows the two forms. *)

let errnames ~domains () =
  in_world ~domains
  @@ fun () ->
  List.iter
    (fun (errno, name, text) ->
      let e = Weft_posix.errname errno in
      is_true
        ~msg:(Printf.sprintf "errname %d is %S or %S, not %S" errno text name e)
        (e = text || e = name) ;
      is_true
        ~msg:(Printf.sprintf "classify (Other %S) is `Connection" e)
        (Private.Accept_error.classify (Other e) = `Connection) )
    [ (71, "EPROTO", "Protocol error")
    ; (64, "ENONET", "Machine is not on the network")
    ; (112, "EHOSTDOWN", "Host is down") ]

(* 10. Date on several domains *)

(* 8 fibers make 20 000 dates each. The seconds come from a set of 4, so that
   the domains change the cache at the same time and also read the second of the
   other domains. *)
let dates ~domains () =
  in_world ~domains
  @@ fun () ->
  let expected p =
    Format.asprintf "%a" Http_date.pp (Private.Date.of_utc (Time.to_utc p))
  in
  let seconds =
    Array.init 4 (fun i ->
        Time.posix_of_unix_s (784_111_777. +. Float.of_int i) )
  in
  let dates = Array.map expected seconds in
  let wrong = Atomic.make None in
  Fiber.scope (fun s ->
      for k = 0 to 7 do
        Fiber.fork s (fun () ->
            for i = 1 to 20_000 do
              let n = (i + k) land 3 in
              let d = Private.Date.of_posix seconds.(n) in
              if d <> dates.(n) then
                ignore
                  (Atomic.compare_and_set wrong None
                     (Some (Printf.sprintf "%S for %S" d dates.(n))) ) ;
              if i mod 1000 = 0 then Fiber.yield ()
            done )
      done ) ;
  is_none ~msg:"a wrong date" ~pp:Format.pp_print_string (Atomic.get wrong)

(* The suite *)

let tests =
  [ ( "1. EADDRINUSE: a start on the port of a running server gives In_use"
    , in_use )
  ; ( "2. ECONNREFUSED: a client GET to a closed port gives Error (Connect \
       \"Connection refused\")"
    , refused )
  ; ("3. clients during a shutdown leave no socket fd", clients_during_shutdown)
  ; ( "4. a client GET, a connect failure and the end of the client leave no \
       socket fd"
    , client_fds )
  ; ( "5. Caravan_run.run: SIGTERM ends the request in progress, then exit 0"
    , sigterm_ends_request )
  ; ( "6. Caravan_run.run: a third SIGINT ends a server with a deaf handler"
    , third_sigint )
  ; ( "7. N9: linger, then close, gives the peer the end of the stream"
    , linger_then_close )
  ; ( "8. N11: shutdown_send after a peer reset does nothing (ENOTCONN)"
    , shutdown_after_reset )
  ; ("9. the errnames of classify (71, 64, 112)", errnames)
  ; ("10. Date on several domains", dates) ]

let on ~domains name =
  group name (List.map (fun (n, t) -> test n (t ~domains)) tests)

let () =
  exit
    (Windtrap.run "linux" [on ~domains:1 "1 domain"; on ~domains:4 "4 domains"])
