type t =
  | Connect of string
  | Timeout of [`Connect | `Response | `Read | `Write]
  | Closed
  | Truncated
  | Bad_response of string
  | Unsupported of string

exception Error of t

let to_string = function
  | Connect s ->
      "cannot connect: " ^ s
  | Timeout `Connect ->
      "connect timeout"
  | Timeout `Response ->
      "response timeout"
  | Timeout `Read ->
      "read timeout"
  | Timeout `Write ->
      "write timeout"
  | Closed ->
      "the connection closed before the response"
  | Truncated ->
      "the response body is truncated"
  | Bad_response s ->
      "bad response: " ^ s
  | Unsupported s ->
      "unsupported: " ^ s

let () =
  Printexc.register_printer (function
    | Error e ->
        Some ("Caravan_client.Error: " ^ to_string e)
    | _ ->
        None )

let fail e = raise (Error e)

(* The refusal of a request to a closed client. *)
let refuse_closed () = invalid_arg "Caravan_client: the client is closed"

(* The text of an error of a connect or of a lookup. A refusal and a reset have
   the text of strerror(3), as with affect. [No_resources] and [Other] have the
   name of the errno that weft gives, for example EMFILE or ETIMEDOUT. A connect
   and a lookup give no other error. *)
let net_text : Weft.Net.error -> string = function
  | Refused ->
      "Connection refused"
  | (Reset [@mutate off "the simulator gives no reset to a connect"]) ->
      "Connection reset by peer"
  | No_resources s ->
      "no resources (" ^ s ^ ")"
  | Other s ->
      s
  | (_ [@mutate off "a connect and a lookup give no other error"]) ->
      "error"
