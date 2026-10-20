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
      (* weft gives the names of the next three errors since ae27e3d. An older
         weft gave their strerror text, so the texts stay. *)
      | "EPROTO"
      | "Protocol error"
      | "ENONET"
      | "Machine is not on the network"
      | "EHOSTDOWN"
      | "Host is down" ) ->
      `Connection
  | _ ->
      `Listener
