type t = [`Connection | `Resources | `Listener]

let classify : Weft.Net.error -> t = function
  | No_resources _ ->
      `Resources
  | Other
      ( "EINTR"
      | "ENETDOWN"
      | "ENOPROTOOPT"
      | "EHOSTUNREACH"
      | "EOPNOTSUPP"
      | "ENETUNREACH"
      | "EPERM"
      (* Not in the name table of weft: it gives the text of strerror. *)
      | "EPROTO"
      | "Protocol error"
      | "ENONET"
      | "Machine is not on the network"
      | "EHOSTDOWN"
      | "Host is down" ) ->
      `Connection
  | _ ->
      `Listener
