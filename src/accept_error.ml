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
      (* The name table of weft 4cb5868 has no entry for the next three errors,
         so weft gives their strerror text. The names stay for a weft that adds
         them to its table. *)
      | "EPROTO"
      | "Protocol error"
      | "ENONET"
      | "Machine is not on the network"
      | "EHOSTDOWN"
      | "Host is down" ) ->
      `Connection
  | _ ->
      `Listener
