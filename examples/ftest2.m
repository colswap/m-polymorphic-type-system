(* Final Verification 2 (Revised) *)

let
  val apply = fn f => fn x => f x
  val const_maker = fn y => fn z => y
  val const_10 = apply const_maker 10
in
  let
    val specialized_app = apply const_10
  in
    (specialized_app "hello", specialized_app false)
  end
end


(* Expected Result: (int, int) *)