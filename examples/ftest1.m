(* Final Verification 1 (Revised) *)

let val f = (
  let val useless = malloc 0 in
  fn x => x
  end
)
in
  (f 1, f true)
end

(* Expected Result: Type Checking Failed *)