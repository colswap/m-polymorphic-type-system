(* Additional Test 1: Polymorphism with let rec *)

let rec map = fn f => fn l =>
  if l = 1 then 1
  else (f l.1, map f l.2)
in
  let val list1 = (1, (2, 1))
      val list2 = (true, (false, 1))
  in
    (map (fn x => x + 1) list1, map (fn x => x or true) list2)
  end

(* Expected Result : ((int, (int, int)), (bool, (bool, bool))) *)