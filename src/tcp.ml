open Weft

(* The errors that tell that the connection or the socket ended. *)
let is_closed : Net.error -> bool = function
  | Bad_fd | Reset | Broken_pipe | Other ("ENOTCONN" | "ECONNABORTED") ->
      true
  | _ ->
      false

(* [read_now] and [write_now] are the calls of [Net] with no wait. They raise
   [Flow.Closed] for an error that ends the connection. *)
let read_now s buf off len =
  try Net.read_now s buf off len
  with Net.Error (e, _) when is_closed e -> raise Flow.Closed

let write_now s buf off len =
  try Net.write_now s buf off len
  with Net.Error (e, _) when is_closed e -> raise Flow.Closed

(* Waits for [ready]. [timeout] is the deadline of the call, fixed at its first
   wait. A passed deadline wins over the other events. A new deadline from a
   different fiber applies also to a wait that started before it. A close from a
   different fiber makes [ready] ready, and the next operation raises
   Flow.Closed. *)
let rec wait ready ~timeout seen =
  let d = Deadline.earlier timeout (Var.value seen) in
  if Deadline.has_passed d then raise Flow.Timeout ;
  match
    sync
      (choose
         [ wrap ready (fun () -> `Ready)
         ; wrap (Var.changed seen) (fun v -> `Changed v)
         ; wrap (Deadline.at d) (fun () -> `Timeout) ] )
  with
  | `Ready ->
      ()
  | `Changed v ->
      wait ready ~timeout v
  | `Timeout ->
      raise Flow.Timeout

(* The engines set the same deadline again before many reads. Each Var.set wakes
   the waiters, also for an equal value. *)
let set_deadline v d = if not (Deadline.equal (Var.get v) d) then Var.set v d

(* The deadline of a call from the timeout of the flow. Only a call that waits
   reads the clock. *)
let call_deadline timeout = Option.bind (Atomic.get timeout) Deadline.from_now

(* The deadline of a write call: [Unset] until its first wait. *)
type call_deadline = Unset | Fixed of Clock.mono option

let flow s =
  let read_d = Var.create None and write_d = Var.create None in
  let read_t = Atomic.make None and write_t = Atomic.make None in
  let read buf off len =
    Cancel.check () ;
    match read_now s buf off len with
    | Some n ->
        n
    | None ->
        let timeout = call_deadline read_t in
        let rec again () =
          wait (Net.readable s) ~timeout (Var.view read_d) ;
          match read_now s buf off len with Some n -> n | None -> again ()
        in
        again ()
  in
  let rec write_from timeout buf off len =
    if len > 0 then begin
      Cancel.check () ;
      match write_now s buf off len with
      | Some n ->
          write_from timeout buf (off + n) (len - n)
      | None ->
          let d =
            match timeout with Fixed d -> d | Unset -> call_deadline write_t
          in
          wait (Net.writable s) ~timeout:d (Var.view write_d) ;
          write_from (Fixed d) buf off len
    end
  in
  let shutdown_send () =
    try Net.shutdown s with Net.Error (e, _) when is_closed e -> ()
  in
  Flow.make ~read ~read_now:(read_now s) ~write:(write_from Unset)
    ~readable:(Net.readable s) ~shutdown_send
    ~close:(fun () -> Net.close s)
    ~reset:(fun () -> Net.reset s)
    ~set_read_deadline:(set_deadline read_d)
    ~set_write_deadline:(set_deadline write_d)
    ~set_read_timeout:(Atomic.set read_t)
    ~set_write_timeout:(Atomic.set write_t) ()

(* weft sets no TCP_NODELAY. A Unix socket refuses the option. A failure is not
   important: the next read of a broken connection gives the error. *)
let set_no_delay addr s =
  match (addr : Net.addr) with
  | Tcp _ -> (
    try Net.set_option s No_delay true with Net.Error _ -> () )
  | Unix _ ->
      ()

(* [Net.connect] closes the socket on an error and on a cancel. No sync occurs
   after it. *)
let connect addr =
  let s = Net.connect addr in
  set_no_delay addr s ; flow s

module Listener = struct
  type t = {sock: Net.t; addr: Net.addr}

  let listen ?(backlog = 1024) addr =
    let sock = Net.listen ~backlog addr in
    match Net.local_addr sock with
    | addr ->
        {sock; addr}
    | exception e ->
        Net.close sock ; raise e

  let addr l = l.addr

  let accept l =
    let s, peer = Net.accept l.sock in
    set_no_delay l.addr s ; (s, peer)

  let close l = Net.close l.sock
end
