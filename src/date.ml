let weekdays = [|`Sun; `Mon; `Tue; `Wed; `Thu; `Fri; `Sat|]

let of_utc (u : Weft.Time.utc) =
  `IMF
    ( weekdays.(u.weekday)
    , (u.year, u.month, u.day)
    , (u.hour, u.minute, u.second) )

(* The date of the last call and its string: one string for each second, for all
   domains. A race only computes the same string again. The first value has a
   year that no time has. *)
let cache =
  Atomic.make
    ( { Weft.Time.year= min_int
      ; month= 1
      ; day= 1
      ; hour= 0
      ; minute= 0
      ; second= 0
      ; weekday= 0 }
    , "" )

let of_posix p =
  (* [to_utc] gives the exact floor of the second. A float can round a fraction
     near 1 s up to the next second. *)
  let u = Weft.Time.to_utc p in
  let cached_utc, cached = Atomic.get cache in
  if u = cached_utc then cached
  else begin
    (* Not Http_date.encode: it formats through the global Format.str_formatter,
       which domains must not share. *)
    let date = Format.asprintf "%a" Http_date.pp (of_utc u) in
    Atomic.set cache (u, date) ;
    date
  end
