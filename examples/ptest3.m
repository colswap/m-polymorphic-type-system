(* Additional Test 3 (Revised): Nested lets with higher-order functions *)

let val I = fn x => x in
  let val K = fn x => fn y => x in
    ( (I (K 1)) true, (I (K "s")) 2 )
  end
end

(* Expected Result : (int, string) *)