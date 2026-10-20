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

(* The text of an error of a socket or of a lookup, as strerror(3) gives it for
   the errno of the error. *)
let net_text : Weft.Net.error -> string = function
  | Would_block ->
      "Resource temporarily unavailable"
  | Bad_fd ->
      "Bad file descriptor"
  | Refused ->
      "Connection refused"
  | Reset ->
      "Connection reset by peer"
  | Broken_pipe ->
      "Broken pipe"
  | In_use ->
      "Address already in use"
  | No_entry ->
      "No such file or directory"
  | Exists ->
      "File exists"
  | Not_dir ->
      "Not a directory"
  | Is_dir ->
      "Is a directory"
  | Not_empty ->
      "Directory not empty"
  | No_resources s | Other s ->
      s
