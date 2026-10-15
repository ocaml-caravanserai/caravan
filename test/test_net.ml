(* Tests over real loopback sockets, inside affect's scheduler. *)

open Windtrap
open Affect
open Caravan
module Mtime = Affect_unix.Mtime

let domain_count = Server_support.domain_count

let in_main f = Affect_unix.Unix.main ~domain_count f

let loopback = Server_support.loopback

module Fake = Fake_time

let ( +: ) = Fake.( +: )

let within_2s = Server_support.within_2s

let read_all flow =
  let buf = Bytes.create 65536 and out = Buffer.create 65536 in
  let rec loop () =
    match Flow.read flow buf 0 (Bytes.length buf) with
    | 0 ->
        Buffer.contents out
    | n ->
        Buffer.add_subbytes out buf 0 n ;
        loop ()
  in
  loop ()

let read_exactly flow n =
  let buf = Bytes.create n in
  let rec loop got =
    if got < n then loop (got + Flow.read flow buf got (n - got))
  in
  loop 0 ; Bytes.to_string buf

let deadline_in n =
  Mtime.add_span (Mtime.now ()) Mtime.Span.(n * ms) |> Option.get

let get_2s = Server_support.get_2s

(* Server *)

let quiet = Server_support.config

(* Set when /pause starts, so that a test can stop the server while it is in
   progress. *)
let started = ref (Cell.Once.make ())

let handler req =
  match Request.path_only req with
  | "/pause" ->
      Cell.Once.try_set !started () ;
      Mtime.wait_for Mtime.Span.(300 * ms) ;
      Response.string "done"
  | "/id" ->
      Response.string
        ( match Request.conn req with
        | Some c ->
            string_of_int (Conn_info.id c)
        | None ->
            "-" )
  | _ ->
      Response.string "hello"

let get ?(close = false) path =
  Printf.sprintf "GET %s HTTP/1.1\r\nHost: x\r\n%s\r\n" path
    (if close then "Connection: close\r\n" else "")

(* Reads one response with a Content-Length body from [r]. [field] gets each
   field line. *)
let read_response_from ?(field = ignore) r =
  let status = Private.Buf_reader.read_line r ~max:1000 in
  let rec headers len =
    match Private.Buf_reader.read_line r ~max:1000 with
    | "" ->
        len
    | line ->
        field line ;
        let lower = String.lowercase_ascii line in
        if String.starts_with ~prefix:"content-length: " lower then
          headers (int_of_string (String.sub line 16 (String.length line - 16)))
        else headers len
  in
  let len = headers 0 in
  let buf = Bytes.create len in
  let rec body got =
    if got < len then
      match Private.Buf_reader.read_into r buf got (len - got) with
      | 0 ->
          failwith "the response ended early"
      | n ->
          body (got + n)
  in
  body 0 ;
  (status, Bytes.to_string buf)

let read_response flow = read_response_from (Private.Buf_reader.of_flow flow)

let with_server ?(config = quiet) ?engine f =
  Server_support.with_server ~config ?engine ~handler f

let server_tests =
  group "Server"
    [ test "serves a GET on a free port" (fun () ->
          with_server
          @@ fun server ->
          let c = Tcp.connect (Server.local_addr server) in
          Flow.write_string c (get ~close:true "/") ;
          equal string
            "HTTP/1.1 200 OK\r\n\
             Content-Type: text/plain; charset=utf-8\r\n\
             Content-Length: 5\r\n\
             Connection: close\r\n\
             \r\n\
             hello"
            (read_all c) ;
          Flow.close c )
    ; test "keeps a connection alive" (fun () ->
          with_server
          @@ fun server ->
          let c = Tcp.connect (Server.local_addr server) in
          let r = Private.Buf_reader.of_flow c in
          Flow.write_string c (get "/id") ;
          let status, id1 = read_response_from r in
          Flow.write_string c (get "/id") ;
          let _, id2 = read_response_from r in
          equal string "HTTP/1.1 200 OK" status ;
          equal string id1 id2 ;
          Flow.close c )
    ; test "connections are numbered in order from 0" (fun () ->
          with_server
          @@ fun server ->
          let id () =
            let c = Tcp.connect (Server.local_addr server) in
            Flow.write_string c (get ~close:true "/id") ;
            let _, id = read_response c in
            Flow.close c ; id
          in
          let first = id () in
          let second = id () in
          equal (list string) ["0"; "1"] [first; second] )
    ; test "serves 20 clients at once" (fun () ->
          with_server
          @@ fun server ->
          let clients =
            List.init 20 (fun _ ->
                Fun.Async.call (fun () ->
                    let c = Tcp.connect (Server.local_addr server) in
                    Flow.write_string c (get ~close:true "/") ;
                    let _, body = read_response c in
                    Flow.close c ; body ) )
          in
          equal (list string)
            (List.init 20 (fun _ -> "hello"))
            (Fun.Async.get_all clients) )
    ; test "max_connections holds back extra connections" (fun () ->
          with_server ~config:{quiet with max_connections= 1}
          @@ fun server ->
          let first = Tcp.connect (Server.local_addr server) in
          Flow.write_string first (get "/") ;
          ignore (read_response first) ;
          let second = Tcp.connect (Server.local_addr server) in
          Flow.write_string second (get ~close:true "/") ;
          Flow.set_read_deadline second (Some (deadline_in 200)) ;
          raises Flow.Timeout (fun () -> Flow.read second (Bytes.create 1) 0 1) ;
          Flow.set_read_deadline second None ;
          Flow.close first ;
          let _, body = read_response second in
          equal string "hello" body ; Flow.close second )
    ; test "an engine sees the server stopping" (fun () ->
          let engine (ctx : Engine.ctx) flow _handler =
            let before = ctx.is_stopping () in
            Flow.write_string flow "ready " ;
            Action.invoke ctx.stopping ;
            Flow.write_string flow
              (Printf.sprintf "%b %b" before (ctx.is_stopping ()))
          in
          in_main
          @@ fun () ->
          let server = Server.start ~config:quiet ~engine handler in
          let c = Tcp.connect (Server.local_addr server) in
          equal string "ready " (read_exactly c 6) ;
          Server.shutdown server ;
          Server.wait server ;
          equal string "false true" (read_all c) ;
          Flow.close c )
    ; test "with every slot busy, shutdown still refuses new clients at once"
        (fun () ->
          let started = Cell.Once.make () and release = Cell.Once.make () in
          let handler _ =
            Cell.Once.try_set started () ;
            Cell.Once.get release ;
            Response.string "done"
          in
          in_main
          @@ fun () ->
          let server =
            Server.start ~config:{quiet with max_connections= 1} handler
          in
          (* A failure must not hang: the request ends with the test. *)
          Fun.protect ~finally:(fun () -> Cell.Once.try_set release ())
          @@ fun () ->
          let addr = Server.local_addr server in
          let c = Tcp.connect addr in
          Flow.write_string c (get "/") ;
          within_2s (fun () -> Cell.Once.get started) ;
          Server.shutdown server ;
          (* The listener closes while the only slot is still taken. The test
             tries again for 2 s at most. *)
          let deadline = deadline_in 2000 in
          let rec refused () =
            let retry () =
              Mtime.is_earlier (Mtime.now ()) ~than:deadline
              &&
              ( Mtime.wait_for Mtime.Span.(5 * ms) ;
                refused () )
            in
            match Tcp.connect addr with
            | exception Unix.Unix_error (Unix.ECONNREFUSED, _, _) ->
                true
            (* Queued just as the listener closed. *)
            | exception Unix.Unix_error (Unix.ECONNRESET, _, _) ->
                retry ()
            | c ->
                Flow.close c ; retry ()
          in
          is_true ~msg:"refused" (refused ()) ;
          Cell.Once.try_set release () ;
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          let _, body = read_response c in
          equal string "done" body ;
          Flow.close c ;
          within_2s (fun () -> Server.wait server) )
    ; test "200 starts and shutdowns in a row all finish" (fun () ->
          (* Readiness of the listener can be spurious: the acceptor must not
             then block in accept, deaf to the stop. *)
          let engine _ctx flow _handler = Flow.write_string flow "x" in
          for _ = 1 to 200 do
            in_main
            @@ fun () ->
            let server = Server.start ~config:quiet ~engine handler in
            let c = Tcp.connect (Server.local_addr server) in
            Flow.set_read_deadline c (Some (deadline_in 2000)) ;
            equal string "x" (read_all c) ;
            Flow.close c ;
            Server.shutdown server ;
            Server.wait server
          done )
    ; test "after shutdown, new clients are refused" (fun () ->
          in_main
          @@ fun () ->
          let server = Server.start ~config:quiet handler in
          let addr = Server.local_addr server in
          Server.shutdown server ;
          Server.wait server ;
          raises_match
            (function
              | Unix.Unix_error (Unix.ECONNREFUSED, _, _) -> true | _ -> false )
            (fun () -> Tcp.connect addr) )
    ; test "clients arriving during shutdown leave no descriptor behind"
        (fun () ->
          in_main
          @@ fun () ->
          let fds () = Array.length (Sys.readdir "/proc/self/fd") in
          let before = fds () in
          let server =
            Server.start ~config:{quiet with max_connections= 8} handler
          in
          let addr = Server.local_addr server in
          (* Over 10ms, clients connect, send a request and read until the
             server closes; some arrive after it stopped. *)
          let client i () =
            let delay = i * 200 in
            Mtime.wait_for Mtime.Span.(delay * us) ;
            match Tcp.connect addr with
            | exception Unix.Unix_error _ ->
                ()
            | c -> (
                Fun.protect ~finally:(fun () -> Flow.close c)
                @@ fun () ->
                Flow.set_read_deadline c (Some (deadline_in 2000)) ;
                try
                  Flow.write_string c (get "/") ;
                  ignore (read_all c)
                with Flow.Closed -> () )
          in
          let clients = List.init 50 (fun i -> Fun.Async.call (client i)) in
          Mtime.wait_for Mtime.Span.(5 * ms) ;
          Server.shutdown server ;
          Server.wait server ;
          ignore (Fun.Async.get_all clients) ;
          equal int before (fds ()) )
    ; test "an address in use is an error" (fun () ->
          with_server
          @@ fun server ->
          raises_match
            (function
              | Unix.Unix_error (Unix.EADDRINUSE, _, _) -> true | _ -> false )
            (fun () ->
              Server.start
                ~config:{quiet with addr= Server.local_addr server}
                handler ) )
    ; test "the engine can be replaced" (fun () ->
          let engine _ctx flow _handler =
            Flow.write_string flow "custom engine"
          in
          with_server ~engine
          @@ fun server ->
          let c = Tcp.connect (Server.local_addr server) in
          equal string "custom engine" (read_all c) ;
          Flow.close c )
    ; test "an engine that raises is reported and the server goes on" (fun () ->
          let errors = Atomic.make [] and calls = Atomic.make 0 in
          let on_error e _ =
            Atomic.set errors (Printexc.to_string e :: Atomic.get errors)
          in
          let engine _ctx flow _handler =
            if Atomic.fetch_and_add calls 1 = 0 then failwith "engine"
            else Flow.write_string flow "ok"
          in
          with_server ~config:{quiet with on_error} ~engine
          @@ fun server ->
          let a = Tcp.connect (Server.local_addr server) in
          equal string "" (read_all a) ;
          Flow.close a ;
          let b = Tcp.connect (Server.local_addr server) in
          equal string "ok" (read_all b) ;
          Flow.close b ;
          equal (list string) [{|Failure("engine")|}] (Atomic.get errors) ) ]

(* Races between stopping and the supervisor, which show with more than two
   domains; mutation testing runs with one. *)

let race_tests =
  let domains = if domain_count = 1 then 1 else 4 in
  let cycles stop config =
    for _ = 1 to 200 do
      Affect_unix.Unix.main ~domain_count:domains (fun () ->
          let server = Server.start ~config handler in
          Fun.Async.yield () ; stop server ; Server.wait server )
    done
  in
  group "Stopping races"
    [ test "abort right after start never makes wait raise" (fun () ->
          cycles Server.abort quiet )
    ; test "a shutdown with no grace never makes wait raise" (fun () ->
          cycles Server.shutdown {quiet with shutdown_grace= Mtime.Span.(0 * ms)} )
    ]

(* The accept loop, with a fake listener. A real socket cannot make accept(2)
   fail on demand: EMFILE needs a process without free descriptors, and Linux
   does not give ECONNABORTED for a reset queued connection. *)

(* A listener without a socket. [try_accept] gives its steps in order. After the
   last step, it waits for clients that never come. But if the server does not
   stop in 2 s, it raises ETIMEDOUT, so that a test that does not stop the
   server ends: the acceptor stops on this error. *)
module Fake_listener = struct
  (* A step: a connection, an accept(2) error, or a gate that holds the next
     steps until its action is enabled. *)
  type step =
    | Conn of Unix.file_descr
    | Error of Unix.error
    | Gate of unit Action.t

  type t =
    { mutable steps: step list (* Only the acceptor changes it. *)
    ; calls: Mtime.t list Atomic.t (* When try_accept ran, the last first. *)
    ; closed: bool Atomic.t
    ; deadline: Mtime.t }

  let make steps =
    { steps
    ; calls= Atomic.make []
    ; closed= Atomic.make false
    ; deadline= deadline_in 2000 }

  let is_late l = not (Mtime.is_earlier (Mtime.now ()) ~than:l.deadline)

  let addr _ = Unix.ADDR_UNIX "fake"

  let wait_acceptable l tag =
    match l.steps with
    | [] ->
        if is_late l then Action.always tag
        else Mtime.wait_for' (Mtime.span (Mtime.now ()) l.deadline) tag
    | Gate gate :: _ ->
        Action.map (fun () -> tag) gate
    | (Conn _ | Error _) :: _ ->
        Action.always tag

  let try_accept l =
    Atomic.set l.calls (Mtime.now () :: Atomic.get l.calls) ;
    match l.steps with
    | [] ->
        if is_late l then
          raise (Unix.Unix_error (ETIMEDOUT, "Fake_listener", "no stop in 2 s"))
        else None
    | Gate _ :: rest ->
        (* A spurious readiness. *)
        l.steps <- rest ;
        None
    | Conn fd :: rest ->
        l.steps <- rest ;
        Some (fd, addr l)
    | Error e :: rest ->
        l.steps <- rest ;
        raise (Unix.Unix_error (e, "accept", ""))

  let close l = Atomic.set l.closed true
end

(* The server end, as the listener gives it, and the client flow of a
   connection. *)
let socket_pair () =
  let server, client =
    Unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  Unix.set_nonblock server ;
  Unix.set_nonblock client ;
  (server, Tcp.flow client)

(* Serves [handler] with [config] and [engine] on a [Fake_listener] with
   [steps]. [f] gets the listener, the server and the errors that [on_error]
   got: the helper sets [on_error] of [config]. Then the server stops, if it did
   not before, and the [clients] flows and the connections that the server did
   not take close. A server that does not stop makes the test fail after 2 s
   with ETIMEDOUT, unless the last step is a gate that is never enabled. *)
let with_fake_listener ?(clients = []) ?(config = quiet) ?(handler = handler)
    ?engine steps f =
  let errors = Atomic.make [] in
  let config =
    { config with
      on_error= (fun e _ -> Atomic.set errors (e :: Atomic.get errors)) }
  in
  in_main
  @@ fun () ->
  let l = Fake_listener.make steps in
  let server =
    Server.start_with ~config ?engine (module Fake_listener) l handler
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter Flow.close clients ;
      Server.abort server ;
      (* The acceptor stopped: the steps do not change. *)
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (function
              | Fake_listener.Conn fd -> Unix.close fd | Error _ | Gate _ -> () )
            l.steps )
        (fun () ->
          (* The error of a test that stops the server with EBADF. *)
          try Server.wait server with Unix.Unix_error (EBADF, _, _) -> () ) )
    (fun () -> f l server errors)

(* All that [c] gets until it ends, in 2 s at most. Then [c] closes, so that the
   server does not linger on the connection. *)
let response c =
  Flow.set_read_deadline c (Some (deadline_in 2000)) ;
  Fun.protect ~finally:(fun () -> Flow.close c) (fun () -> read_all c)

let ends_with suffix s = is_true ~msg:s (String.ends_with ~suffix s)

let contains s sub =
  let n = String.length sub in
  let rec at i =
    i + n <= String.length s && (String.sub s i n = sub || at (i + 1))
  in
  at 0

let accept_loop_tests =
  group "Accept loop"
    [ (* A test does not prove that the retry has no pause: a limit on the time
         makes a test fail on a slow machine. *)
      test "ECONNABORTED is not reported, and the server accepts again"
        (fun () ->
          let fd, c = socket_pair () in
          with_fake_listener ~clients:[c] [Error ECONNABORTED; Conn fd]
          @@ fun _ _ errors ->
          Flow.write_string c (get ~close:true "/") ;
          ends_with "hello" (response c) ;
          equal int 0 (List.length (Atomic.get errors)) )
    ; test
        "EBADF stops the server: the listener closes, a request in progress \
         finishes, and wait raises EBADF" (fun () ->
          started := Cell.Once.make () ;
          let fd, c = socket_pair () in
          with_fake_listener ~clients:[c]
            [Conn fd; Gate (Cell.Once.get' !started); Error EBADF]
          @@ fun l server errors ->
          Flow.write_string c (get "/pause") ;
          let r = response c in
          ends_with "done" r ;
          is_true ~msg:"the response ends the connection"
            (contains r "\r\nConnection: close\r\n") ;
          raises_match
            (function
              | Unix.Unix_error (EBADF, "accept", _) -> true | _ -> false )
            (fun () -> Server.wait server) ;
          is_true ~msg:"listener closed" (Atomic.get l.closed) ;
          equal int ~msg:"calls of try_accept: no call after EBADF" 3
            (List.length (Atomic.get l.calls)) ;
          equal int 0 (List.length (Atomic.get errors)) )
    ; test "a server that cannot start closes the listener" (fun () ->
          in_main
          @@ fun () ->
          let l = Fake_listener.make [] in
          raises_match
            (function Invalid_argument _ -> true | _ -> false)
            (fun () ->
              Server.start_with
                ~config:{quiet with max_connections= -1}
                (module Fake_listener)
                l handler ) ;
          is_true ~msg:"listener closed" (Atomic.get l.closed) )
    ; test "a shutdown closes the listener" (fun () ->
          with_fake_listener []
          @@ fun l server _ ->
          Server.shutdown server ;
          Server.wait server ;
          is_true ~msg:"listener closed" (Atomic.get l.closed) ) ]

(* A stop before the supervisor runs. These tests use one domain, whatever
   TEST_DOMAINS is: there, the calls that Server.start makes do not run before
   the caller blocks, so an abort right after start cancels the supervisor
   before it sees the stop. The tests depend on this order of affect: with more
   domains, the supervisor can end normally, and a cancelled caller of
   Fun.Async.get then gets its result. *)

let early_stop_tests =
  let start () =
    Server.start_with ~config:quiet
      (module Fake_listener)
      (Fake_listener.make [Gate Action.never])
      handler
  in
  group "A stop before the supervisor runs"
    [ (* The supervisor ends with Cancelled: the grace call gets it from the
         supervisor, and wait gets it too. The two take it as the end. *)
      test "an abort right after start: wait returns" (fun () ->
          Affect_unix.Unix.main ~domain_count:1
          @@ fun () ->
          let server = start () in
          Server.abort server ;
          within_2s (fun () -> Server.wait server) )
    ; (* wait takes Cancelled from the supervisor as the end, but not the cancel
         of its own caller. *)
      test "after that abort, a cancelled caller of wait gets Cancelled"
        (fun () ->
          Affect_unix.Unix.main ~domain_count:1
          @@ fun () ->
          let server = start () in
          Server.abort server ;
          within_2s (fun () -> Server.wait server) ;
          let w =
            Fun.Async.call (fun () ->
                Fun.Async.cancel_current () ;
                Server.wait server )
          in
          (* If this fails on correct code, examine affect first: the test needs
             a call that does not run before its caller blocks, on one
             domain. *)
          raises
            ~msg:
              "Cancelled (needs: on one domain, a call of start runs only \
               after the caller blocks)" Fun.Async.Cancelled (fun () ->
              get_2s w ) ) ]

(* Stop_signal. Only installing: SIGUSR2 is never sent. test_stop_signal.ml
   sends signals to its own process, and test_server.ml to a child process. *)

let stop_signal_tests =
  group "Stop_signal"
    [ test "installing again gives the same value, with the same signals only"
        (fun () ->
          let t = Stop_signal.install ~signals:[Sys.sigusr2] () in
          is_true ~msg:"same value"
            (t == Stop_signal.install ~signals:[Sys.sigusr2] ()) ;
          raises_match
            (function Invalid_argument _ -> true | _ -> false)
            (fun () -> Stop_signal.install ()) )
    ; test "release unblocks the signals, and installing again blocks them"
        (fun () ->
          let blocked () =
            List.mem Sys.sigusr2 (Thread.sigmask Unix.SIG_BLOCK [])
          in
          let t = Stop_signal.install ~signals:[Sys.sigusr2] () in
          is_true ~msg:"installed" (blocked ()) ;
          Stop_signal.release t ;
          is_true ~msg:"released" (not (blocked ())) ;
          is_true ~msg:"same value"
            (t == Stop_signal.install ~signals:[Sys.sigusr2] ()) ;
          is_true ~msg:"installed again" (blocked ()) ) ]

(* Date across domains *)

let date_tests =
  group "Date"
    [ test "dates are computed safely on several domains at once" (fun () ->
          in_main
          @@ fun () ->
          let expected t =
            Format.asprintf "%a" Http_date.pp (Private.Date.of_unix_time t)
          in
          let worker k =
            Fun.Async.call (fun () ->
                for i = 0 to 20_000 do
                  (* A new second each time, so that every call formats. *)
                  let t = Float.of_int ((i * 8) + k) in
                  let p = Option.get (Affect_unix.Ptime.of_float_s t) in
                  if Private.Date.of_posix p <> expected t then
                    failwith (Printf.sprintf "wrong date for %.0f" t) ;
                  if i mod 1000 = 0 then Fun.Async.yield ()
                done )
          in
          ignore (Fun.Async.get_all (List.init 8 worker)) ) ]

(* The server on a fake time line *)

(* The spans and the config of the server on a fake time line. *)
let header_h = Server_support.header_h

let idle_i = Server_support.idle_i

let grace_g = Server_support.grace_g

let linger_l = Server_support.linger_l

let read_r = Server_support.read_r

let write_w = Server_support.write_w

let fake_config = Server_support.fake_config

(* [with_fake_listener] with the fake time [f] and the config [config] (default
   [fake_config f]). When [test] ends, also by a failure, the fake time advances
   one day: then each wait on it ends, and the server can stop. *)
let with_fake_server f ?(config = fake_config f) ?handler ?engine ~clients steps
    test =
  with_fake_listener ~config ?handler ?engine ~clients steps
  @@ fun l server errors ->
  Fun.protect
    ~finally:(fun () -> Fake.advance f Mtime.Span.day)
    (fun () -> test l server errors)

let half_head = Server_support.half_head

let status_is code (status, _) =
  is_true ~msg:status (String.starts_with ~prefix:("HTTP/1.1 " ^ code) status)

let fake_time_tests =
  group "Server on a fake time line"
    [ test "with_fake_time_server ends when a request is in progress" (fun () ->
          (* Only a cancel ends the handler. A shutdown in place of the abort
             can compute the grace deadline after the advance, and then wait for
             ever. *)
          let f = Fake.make () and started = Cell.Once.make () in
          let handler _ =
            Cell.Once.try_set started () ;
            Cell.Once.get (Cell.Once.make ())
          in
          Server_support.with_fake_time_server f ~handler
          @@ fun server ->
          (* The client stays open: the server must end it. *)
          let c = Tcp.connect (Server.local_addr server) in
          Flow.write_string c (get "/") ;
          within_2s (fun () -> Cell.Once.get started) )
    ; test "EMFILE pauses the accepts for 100 ms" (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let fd, c = socket_pair () in
          with_fake_server f ~clients:[c]
            [Error EMFILE; Conn fd; Gate Action.never]
          @@ fun l server errors ->
          Fake.wait_mono_timer f ~since:m (t0 +: Mtime.Span.(100 * ms)) ;
          equal int ~msg:"calls of try_accept in the pause" 1
            (List.length (Atomic.get l.calls)) ;
          is_true ~msg:"one EMFILE reported"
            ( match Atomic.get errors with
            | [Unix.Unix_error (EMFILE, "accept", _)] ->
                true
            | _ ->
                false ) ;
          Fake.advance f Mtime.Span.(100 * ms) ;
          Flow.write_string c (get ~close:true "/") ;
          ends_with "hello" (response c) ;
          (* The gate is never enabled: no more calls come. *)
          equal int ~msg:"calls of try_accept: the EMFILE and the connection" 2
            (List.length (Atomic.get l.calls)) ;
          equal bool true (Server.local_addr server = Unix.ADDR_UNIX "fake") )
    ; (* No advance of the fake time: only the stop can end the pause. *)
      test "a shutdown ends the pause after EMFILE at once" (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          with_fake_server f ~clients:[] [Error EMFILE; Gate Action.never]
          @@ fun _ server errors ->
          Fake.wait_mono_timer f ~since:m (t0 +: Mtime.Span.(100 * ms)) ;
          is_true ~msg:"the EMFILE reported before the pause"
            ( match Atomic.get errors with
            | [Unix.Unix_error (EMFILE, "accept", _)] ->
                true
            | _ ->
                false ) ;
          Server.shutdown server ;
          within_2s (fun () -> Server.wait server) )
    ; test "a head that completes 1 ns before the header timeout gets 200"
        (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let fd, c = socket_pair () in
          with_fake_server f ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ _ _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          half_head f c ~t0 ~since:m ;
          Fake.advance f Mtime.Span.(header_h - ns) ;
          Flow.write_string c "Host: x\r\n\r\n" ;
          status_is "200" (read_response c) )
    ; test "a head that is not complete at the header timeout gets 408"
        (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let fd, c = socket_pair () in
          with_fake_server f ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ _ _ ->
          half_head f c ~t0 ~since:m ;
          Fake.advance f header_h ;
          let r = response c in
          is_true ~msg:r (String.starts_with ~prefix:"HTTP/1.1 408" r) )
    ; test "a kept-alive connection closes at the idle timeout" (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let fd, c = socket_pair () in
          with_fake_server f ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ _ _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          Fake.wait_mono_timer f ~since:m (t0 +: header_h) ;
          let r = Private.Buf_reader.of_flow c in
          let m = Fake.mark f in
          Flow.write_string c (get "/") ;
          status_is "200" (read_response_from r) ;
          Fake.wait_mono_timer f ~since:m (t0 +: idle_i) ;
          Fake.advance f Mtime.Span.(idle_i - ns) ;
          let m = Fake.mark f in
          Flow.write_string c (get "/") ;
          status_is "200" (read_response_from r) ;
          let t2 = t0 +: Mtime.Span.(idle_i - ns) in
          Fake.wait_mono_timer f ~since:m (t2 +: idle_i) ;
          Fake.advance f idle_i ;
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          equal int ~msg:"the end of the stream" 0
            (Private.Buf_reader.read_into r (Bytes.create 1) 0 1) )
    ; test "the Date field is on the POSIX time line of the config" (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let fd, c = socket_pair () in
          let config = {(fake_config f) with date_header= true} in
          with_fake_server f ~config ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ _ _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          let r = Private.Buf_reader.of_flow c in
          let date () =
            let date = ref "none" in
            let field line =
              if String.starts_with ~prefix:"Date: " line then date := line
            in
            Flow.write_string c (get "/") ;
            status_is "200" (read_response_from ~field r) ;
            !date
          in
          equal string "Date: Sun, 06 Nov 1994 08:49:37 GMT" (date ()) ;
          (* The connection waits for the next request until t0 + I. An advance
             of 1 s is before each deadline of the test. *)
          Fake.wait_mono_timer f ~since:m (t0 +: idle_i) ;
          Fake.advance f Mtime.Span.s ;
          equal string "Date: Sun, 06 Nov 1994 08:49:38 GMT" (date ()) )
    ; test "a body read that waits until the read timeout gets 408" (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let handler req =
            Response.string (Body.to_string (Request.body req))
          in
          let fd, c = socket_pair () in
          with_fake_server f ~handler ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ _ _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          Flow.write_string c
            "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n" ;
          (* The handler reads the body: each read waits [read_timeout]. *)
          Fake.wait_mono_timer f ~since:m (t0 +: read_r) ;
          Fake.advance f Mtime.Span.(read_r - ns) ;
          let m = Fake.mark f in
          Flow.write_string c "a" ;
          let t1 = t0 +: Mtime.Span.(read_r - ns) in
          Fake.wait_mono_timer f ~since:m (t1 +: read_r) ;
          Fake.advance f read_r ;
          let r = response c in
          is_true ~msg:r (String.starts_with ~prefix:"HTTP/1.1 408" r) )
    ; test
        "a response write that waits until the write timeout ends the \
         connection" (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          (* More than the buffers of the socket pair hold. *)
          let size = 8 * 1024 * 1024 in
          let handler req =
            match Request.path_only req with
            | "/big" ->
                Response.string (String.make size 'x')
            | _ ->
                Response.string "hello"
          in
          let fd, c = socket_pair () and fd2, c2 = socket_pair () in
          let config = {(fake_config f) with max_connections= 1} in
          with_fake_server f ~config ~handler ~clients:[c; c2]
            [Conn fd; Conn fd2; Gate Action.never]
          @@ fun _ _ _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          Flow.write_string c (get "/big") ;
          (* The client does not read until the timeout: only an advance can
             wake the write that waits. A read before the timeout wakes the
             write more than once, and then the test cannot prove which wait is
             the last. *)
          Fake.wait_mono_timer f ~since:m (t0 +: write_w) ;
          (* [c2] waits for the only slot, which [c] holds until the write
             timeout. *)
          Flow.write_string c2 (get ~close:true "/") ;
          Fake.advance f Mtime.Span.(write_w - ns) ;
          let r2 = Fun.Async.call (fun () -> response c2) in
          is_false ~msg:"no slot 1 ns before the write timeout"
            (Fake.ends_within_50ms r2) ;
          Fake.advance f Mtime.Span.ns ;
          let rest = read_all c in
          is_true ~msg:"the connection ends before the whole body"
            (String.length rest < size) ;
          (* The end of the connection frees its slot. *)
          ends_with "hello" (get_2s r2) )
    ; test "a stop gives the requests in progress the shutdown grace" (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f in
          let started_a = Cell.Once.make ()
          and started_b = Cell.Once.make ()
          and release_a = Cell.Once.make ()
          and release_b = Cell.Once.make ()
          and cancelled_a = Cell.Once.make () in
          let handler req =
            match Request.path_only req with
            | "/a" -> (
                Cell.Once.try_set started_a () ;
                match Cell.Once.get release_a with
                | () ->
                    Response.string "a"
                | exception Fun.Async.Cancelled ->
                    Cell.Once.try_set cancelled_a () ;
                    raise Fun.Async.Cancelled )
            | _ ->
                Cell.Once.try_set started_b () ;
                Cell.Once.get release_b ;
                Response.string "b"
          in
          let fd1, c1 = socket_pair () and fd2, c2 = socket_pair () in
          with_fake_server f ~handler ~clients:[c1; c2]
            [Conn fd1; Conn fd2; Gate Action.never]
          @@ fun _ server _ ->
          Flow.write_string c1 (get "/a") ;
          Flow.write_string c2 (get "/b") ;
          within_2s (fun () ->
              Cell.Once.get started_a ; Cell.Once.get started_b ) ;
          (* The grace starts at the stop, not at the start of the server. *)
          Fake.advance f Mtime.Span.s ;
          let m = Fake.mark f in
          Server.shutdown server ;
          Fake.wait_mono_timer f ~since:m (t0 +: Mtime.Span.s +: grace_g) ;
          Fake.advance f Mtime.Span.(grace_g - ns) ;
          Cell.Once.try_set release_b () ;
          let r = response c2 in
          ends_with "b" r ;
          is_true ~msg:"the response ends the connection"
            (contains r "\r\nConnection: close\r\n") ;
          Fake.advance f Mtime.Span.ns ;
          within_2s (fun () -> Server.wait server) ;
          is_true ~msg:"the request in progress is cancelled"
            (Cell.Once.is_set cancelled_a) )
    ; test "abort cancels requests in progress without a grace" (fun () ->
          (* No advance: the fake grace never ends. Thus only the abort can end
             the request. *)
          let f = Fake.make () and started = Cell.Once.make () in
          let handler _ =
            Cell.Once.try_set started () ;
            Cell.Once.get (Cell.Once.make () : unit Cell.Once.t) ;
            Response.string "late"
          in
          let fd, c = socket_pair () in
          with_fake_server f ~handler ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ server _ ->
          Flow.write_string c (get "/") ;
          within_2s (fun () -> Cell.Once.get started) ;
          Server.abort server ;
          within_2s (fun () -> Server.wait server) ;
          (* The cancelled request ends its connection with no bytes. *)
          equal string "" (response c) )
    ; test "idle connections close at once on shutdown" (fun () ->
          (* No advance: the fake idle timeout and the fake grace never end.
             Thus this test shows that [Server.wait] ends when the last
             connection ends. *)
          let f = Fake.make () in
          let fd, c = socket_pair () in
          with_fake_server f ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ server _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          let r = Private.Buf_reader.of_flow c in
          Flow.write_string c (get "/") ;
          ignore (read_response_from r) ;
          Server.shutdown server ;
          equal int ~msg:"the end of the stream" 0
            (Private.Buf_reader.read_into r (Bytes.create 1) 0 1) ;
          within_2s (fun () -> Server.wait server) )
    ; test "each of 20 idle connections closes on shutdown" (fun () ->
          (* Each connection waits on its own stop cell (#11): the stop must
             reach each one. No advance, as above. *)
          let f = Fake.make () in
          let pairs = List.init 20 (fun _ -> socket_pair ()) in
          let clients = List.map snd pairs in
          with_fake_server f ~clients
            ( List.map (fun (fd, _) -> Fake_listener.Conn fd) pairs
            @ [Gate Action.never] )
          @@ fun _ server _ ->
          let readers =
            List.map
              (fun c ->
                Flow.set_read_deadline c (Some (deadline_in 2000)) ;
                let r = Private.Buf_reader.of_flow c in
                Flow.write_string c (get "/") ;
                ignore (read_response_from r) ;
                r )
              clients
          in
          Server.shutdown server ;
          List.iteri
            (fun i r ->
              equal int
                ~msg:(Printf.sprintf "the end of stream %d" i)
                0
                (Private.Buf_reader.read_into r (Bytes.create 1) 0 1) )
            readers ;
          within_2s (fun () -> Server.wait server) )
    ; test "a handler that masks the cancel sees the stop after abort"
        (fun () ->
          let f = Fake.make () in
          let started = Cell.Once.make () and saw = Cell.Once.make () in
          let handler req =
            Fun.Async.mask_cancellation (fun () ->
                Cell.Once.try_set started () ;
                (* The real limit ends the handler if the stop does not come:
                   then the test fails, and does not hang. *)
                match
                  Action.invoke
                    (Action.choose
                       [ Action.map
                           (fun () -> `Stop)
                           (Conn_info.stopping (Option.get (Request.conn req)))
                       ; Affect_unix.Mtime.wait_for' Mtime.Span.(3 * s) `Limit
                       ] )
                with
                | `Stop ->
                    Cell.Once.try_set saw ()
                | `Limit ->
                    () ) ;
            Response.string "late"
          in
          let fd, c = socket_pair () in
          with_fake_server f ~handler ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ server _ ->
          Flow.write_string c (get "/") ;
          within_2s (fun () -> Cell.Once.get started) ;
          Server.abort server ;
          within_2s (fun () -> Cell.Once.get saw) ;
          within_2s (fun () -> Server.wait server) )
    ; test
        "a handler that masks the cancel sees the stop when the caller of the \
         server is cancelled" (fun () ->
          (* No shutdown: the cancel of the caller stops the server. *)
          let started = Cell.Once.make () and saw = Atomic.make false in
          let handler req =
            Fun.Async.mask_cancellation (fun () ->
                Cell.Once.try_set started () ;
                match
                  Action.invoke
                    (Action.choose
                       [ Action.map
                           (fun () -> `Stop)
                           (Conn_info.stopping (Option.get (Request.conn req)))
                       ; Affect_unix.Mtime.wait_for' Mtime.Span.(3 * s) `Limit
                       ] )
                with
                | `Stop ->
                    Atomic.set saw true
                | `Limit ->
                    () ) ;
            Response.string "late"
          in
          let fd, c = socket_pair () in
          in_main
          @@ fun () ->
          let caller =
            Fun.Async.call (fun () ->
                let l = Fake_listener.make [Conn fd; Gate Action.never] in
                let server =
                  Server.start_with ~config:quiet
                    (module Fake_listener)
                    l handler
                in
                Server.wait server )
          in
          Stdlib.Fun.protect ~finally:(fun () -> Flow.close c)
          @@ fun () ->
          Flow.write_string c (get "/") ;
          within_2s (fun () -> Cell.Once.get started) ;
          Fun.Async.cancel caller ;
          (* The masked handler ends at the stop, or after its 3 s limit. With 4
             domains this test can miss a missing stop: the finally of the
             connection and that of the supervisor race. With 1 or 2 domains it
             is deterministic. *)
          ( match
              Server_support.within
                Mtime.Span.(5 * s)
                (fun () -> Fun.Async.get caller)
            with
          | () ->
              ()
          | exception Fun.Async.Cancelled ->
              () ) ;
          is_true ~msg:"the handler saw the stop" (Atomic.get saw) )
    ; test
        "a connection that ends while the server runs does not enable stopping"
        (fun () ->
          let f = Fake.make () in
          let kept = ref None in
          let handler req =
            kept := Request.conn req ;
            Response.string "one"
          in
          let fd, c = socket_pair () in
          with_fake_server f ~handler ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ server _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          Flow.write_string c (get ~close:true "/") ;
          ignore (read_response c) ;
          Flow.close c ;
          Server_support.eventually ~msg:"the connection ended" (fun () ->
              Server.open_connections server = 0 ) ;
          is_true ~msg:"the action is not enabled"
            (not (Fake.within_50ms (Conn_info.stopping (Option.get !kept)))) )
    ; test "a response after a shutdown in its handler closes the connection"
        (fun () ->
          (* The engine polls the cell of the server when it decides to keep the
             connection. *)
          let f = Fake.make () in
          let server_ref = ref None in
          let handler _ =
            Server.shutdown (Option.get !server_ref) ;
            Response.string "bye"
          in
          let fd, c = socket_pair () in
          with_fake_server f ~handler ~clients:[c] [Conn fd; Gate Action.never]
          @@ fun _ server _ ->
          server_ref := Some server ;
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          Flow.write_string c (get "/") ;
          let fields = ref [] in
          ignore
            (read_response_from
               ~field:(fun l -> fields := String.lowercase_ascii l :: !fields)
               (Private.Buf_reader.of_flow c) ) ;
          is_true
            ~msg:(String.concat "; " !fields)
            (List.mem "connection: close" !fields) )
    ; test "an idle connection closes when the listener fails" (fun () ->
          (* Only the supervisor sets the cells here: no shutdown. No advance:
             the idle timeout never ends. *)
          let f = Fake.make () in
          let fd, c = socket_pair () in
          let fail = Cell.Once.make () in
          with_fake_server f ~clients:[c]
            [Conn fd; Gate (Cell.Once.get' fail); Error EBADF]
          @@ fun _ _ _ ->
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          let r = Private.Buf_reader.of_flow c in
          Flow.write_string c (get "/") ;
          ignore (read_response_from r) ;
          Cell.Once.try_set fail () ;
          equal int ~msg:"the end of the stream" 0
            (Private.Buf_reader.read_into r (Bytes.create 1) 0 1) )
    ; test "the server forgets each connection that ends" (fun () ->
          let f = Fake.make () in
          let pairs = List.init 50 (fun _ -> socket_pair ()) in
          let clients = List.map snd pairs in
          with_fake_server f ~clients
            ( List.map (fun (fd, _) -> Fake_listener.Conn fd) pairs
            @ [Gate Action.never] )
          @@ fun _ server _ ->
          List.iter
            (fun c ->
              Flow.set_read_deadline c (Some (deadline_in 2000)) ;
              Flow.write_string c (get ~close:true "/") ;
              ignore (read_response c) ;
              (* The server lingers until the client closes: the fake linger
                 timeout never ends. *)
              Flow.close c )
            clients ;
          Server_support.eventually ~msg:"no open connection" (fun () ->
              Server.open_connections server = 0 ) )
    ; test "a connection that the server ends lingers for the linger timeout"
        (fun () ->
          let f = Fake.make () in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let served = Cell.Once.make () in
          let engine ctx flow handler =
            Fun.protect
              ~finally:(fun () -> Cell.Once.try_set served ())
              (fun () -> Private.H1_server.serve ctx flow handler)
          in
          let fd, c = socket_pair () and fd2, c2 = socket_pair () in
          let config = {(fake_config f) with max_connections= 1} in
          with_fake_server f ~config ~engine ~clients:[c; c2]
            [Conn fd; Conn fd2; Gate Action.never]
          @@ fun _ _ _ ->
          Flow.write_string c (get ~close:true "/") ;
          (* The server half-closes at once: the client gets the response and
             the end of the stream, and keeps its socket open. *)
          Flow.set_read_deadline c (Some (deadline_in 2000)) ;
          ends_with "hello" (read_all c) ;
          (* [c2] waits for the only slot, which [c] holds while the server
             lingers on it. *)
          Flow.write_string c2 (get ~close:true "/") ;
          Fake.wait_mono_timer f ~since:m (t0 +: linger_l) ;
          Fake.advance f Mtime.Span.(linger_l - ns) ;
          let m = Fake.mark f in
          Flow.write_string c "more" ;
          (* The linger read the bytes and waits again, to the same deadline. *)
          Fake.wait_mono_timer f ~since:m (t0 +: linger_l) ;
          is_false ~msg:"the engine ended" (Cell.Once.is_set served) ;
          Fake.advance f Mtime.Span.ns ;
          within_2s (fun () -> Cell.Once.get served) ;
          (* The end of the linger frees the slot. *)
          ends_with "hello" (response c2) )
    ; test "the engine uses the time line of its flow" (fun () ->
          in_main
          @@ fun () ->
          let f = Fake.make () in
          let fd, c = socket_pair () in
          let flow = Tcp.flow ~time:(Fake.mono f) fd in
          let ctx =
            { Engine.config= {(fake_config f) with mono_time= Time.mono}
            ; conn=
                Conn_info.make ~id:1 ~peer:(Unix.ADDR_UNIX "peer")
                  ~local:(Unix.ADDR_UNIX "local") ()
            ; stopping= Action.never
            ; is_stopping= (fun () -> false) }
          in
          let t0 = Fake.mono_now f and m = Fake.mark f in
          let serving =
            Fun.Async.call (fun () -> Private.H1_server.serve ctx flow handler)
          in
          Fun.protect ~finally:(fun () ->
              Fun.Async.cancel serving ; Flow.close c ; Flow.close flow )
          @@ fun () ->
          half_head f c ~t0 ~since:m ;
          Fake.advance f header_h ;
          let r = response c in
          is_true ~msg:r (String.starts_with ~prefix:"HTTP/1.1 408" r) ) ]

let () =
  exit
    (run "net"
       [ server_tests
       ; race_tests
       ; accept_loop_tests
       ; early_stop_tests
       ; fake_time_tests
       ; stop_signal_tests
       ; date_tests ] )
