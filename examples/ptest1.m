(* Additional Test 1 (Final Version): Polymorphism with let rec *)

let rec make_list = fn n => fn x =>
  if n = 0 then x
  else (x, make_list (n - 1) x)
in
  (make_list 2 true, make_list 3 100)
end

(* Expected Result : ((bool, bool), (int, (int, (int, int)))) *)