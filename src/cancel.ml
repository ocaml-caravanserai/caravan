open Weft

(* A sync first reads the cancel flags of the context of the fiber. A flag wins
   over a ready event (weft src/core/sched.ml, the self commit of a cancel). *)
let check () = sync (always ())

let is_cancelled () =
  match check () with () -> false | exception Fiber.Cancelled _ -> true
