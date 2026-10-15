(* The helpers of the caravan tests on the simulator. At C1b (plan-m2 K10) it
   has only the core helpers. C2b adds the server helpers. *)

open Weft
open Caravan

(* A numeric host, so that a client needs no DNS answer. Port 0 gets a free
   port. *)
let loopback = Net.Tcp ("127.0.0.1", 0)

(* More than the capacity of a socket of the simulator (64 KiB). Thus a write of
   [big] bytes that the peer does not read waits. *)
let big = 256 * 1024

(* [with_flows sim f] gives [f] the two sides of a TCP connection of the
   simulator as flows of [Tcp.flow]. The two sockets close when [f] ends, also
   when [f] raises. *)
let with_flows sim f =
  Sim_support.with_pair sim (fun client server ->
      f ~server:(Tcp.flow server) ~client:(Tcp.flow client) )

(* [read_all ~size flow] reads [flow] to the end, [size] bytes at a time
   (default 65536), and gives the bytes. *)
let read_all ?(size = 65536) flow =
  let buf = Bytes.create size and out = Buffer.create size in
  let rec loop () =
    match Flow.read flow buf 0 size with
    | 0 ->
        Buffer.contents out
    | n ->
        Buffer.add_subbytes out buf 0 n ;
        loop ()
  in
  loop ()

(* [read_exactly flow n] reads [n] bytes of [flow] and gives them. An end of the
   stream before the [n] bytes raises [Failure]. *)
let read_exactly flow n =
  let buf = Bytes.create n in
  let rec loop got =
    if got < n then
      match Flow.read flow buf got (n - got) with
      | 0 ->
          failwith "read_exactly: the end of the stream before the bytes"
      | k ->
          loop (got + k)
  in
  loop 0 ; Bytes.to_string buf

(* [span] compares two spans in a check, for example an end time. *)
let span = Windtrap.Testable.make ~pp:Span.pp ~equal:Span.equal

(* [inner] with counts, as proof that the code took data or set a deadline: the
   bytes that reads gave, and the calls of [set_write_deadline]. [write]
   replaces the write of [inner], and [on_write_deadline] gets each write
   deadline.

   On main 43460ae, test_client and test_websocket count the write deadlines,
   and this counter is for them. K20 moves the write limits of the client and
   the websocket to [set_write_timeout]. Thus C3 and C4 change this counter to
   what their tests need. [counted] forwards the two timeouts, so that the flow
   keeps the timeouts of the code under test. *)
type counted =
  {flow: Flow.t; read_bytes: int Atomic.t; write_deadlines: int Atomic.t}

let counted ?write ?(on_write_deadline = ignore) inner =
  let read_bytes = Atomic.make 0 and write_deadlines = Atomic.make 0 in
  let took n = ignore (Atomic.fetch_and_add read_bytes n) in
  let read buf off len =
    let n = Flow.read inner buf off len in
    took n ; n
  in
  let read_now buf off len =
    let r = Flow.read_now inner buf off len in
    Option.iter took r ; r
  in
  let set_write_deadline d =
    Atomic.incr write_deadlines ;
    on_write_deadline d ;
    Flow.set_write_deadline inner d
  in
  let write = Option.value write ~default:(Flow.write inner) in
  let flow =
    Flow.make ~read ~read_now ~write ~readable:(Flow.readable inner)
      ~shutdown_send:(fun () -> Flow.shutdown_send inner)
      ~close:(fun () -> Flow.close inner)
      ~reset:(fun () -> Flow.reset inner)
      ~set_read_deadline:(Flow.set_read_deadline inner)
      ~set_write_deadline
      ~set_read_timeout:(Flow.set_read_timeout inner)
      ~set_write_timeout:(Flow.set_write_timeout inner)
      ()
  in
  {flow; read_bytes; write_deadlines}
