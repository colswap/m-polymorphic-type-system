(* Additional Test 4: Equatable but not Writable (loc) *)

let val l1 = malloc true
    val l2 = malloc false
in
  if l1 = l2 then
    write l1  (* This line should cause a type error *)
  else
    true
end

(* Expected Result : Type Checking Failed *)