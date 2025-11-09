(* Polymorphic toy 1 *)

let val f = fn x => x in
  (f 1, f true)
end

(* Result : (int, bool) *)
(* Polymorphic toy 2 (type error) *)

let val f = fn x => x + 1 in
  (f 1, f true)
end

(* Result : type error *)
(* Polymorphic toy 2 *)

let val I = fn x => x
    val fst = fn x => x.1
    val const = fn n => 10
in
  (I 1, I true);
  fst (1, true) + fst (2, "4190.310") - 
  const 1 + const true + const "programming language"
end

(* Result : int *)
(* Polymorphic toy 2 (type error) *)

let val I = fn x => x
    val fst = fn x => x.1
    val const = fn n => 10
in
  (I 1, I true);
  fst (1, true) + fst ("wrong", "4190.310") - 
  const 1 + const true + const "programming language"
end

(* Result : type error *)
(* Polymorphic toy with imperatives *)

let val f = fn x => malloc x in 
  let val a = f 10 
      val b = f "pl"
      val c = f true 
  in
    a := !a + 1; 
    (b := "type checker", c := !c or false)
  end
end

(* Result : (string, bool) *)
(* Polymorphic toy with imperatives (type error) *)

let val f = fn x => malloc x in 
  let val a = f 10 
      val b = f "pl"
      val c = f true 
  in
    a := !a + 1; 
    (c := !c + 1; b := "type checker")
  end
end

(* Result : type error *)
(* Polymorphic swap *)

let val swap = (fn order_pair => 
  if (order_pair.1) (order_pair.2) then
    (order_pair.2)
  else 
    (order_pair.2.2, order_pair.2.1))
in
  ( swap (fn pair => pair.1 + 1 = pair.2, (1, 2)),
    swap (fn pair => pair.1 or pair.2, (true, false))
  )
end

(* Result : ((int, int), (bool, bool)) *)
(* Polymorphic swap (type error) *)

let val swap = (fn order_pair => 
  if (order_pair.1) (order_pair.2) then
    (order_pair.2)
  else 
    (order_pair.2.2, order_pair.2.1))
in
  ( swap (fn pair => pair.1 + 1 = pair.2, (1, 2)),
    swap (fn pair => pair.1 or pair.2, (4, 3))
  )
end

(* Result : type error *)
(* SKI combinators *)

let val I = fn x => x
    val K = fn x => fn y => x
    val S = fn x => fn y => fn z => (x z) (y z)
in
  S (K (S I)) (S (K K) I) 1 (fn x => x + 1)
end

(* Result : int *)
(* SKI combinators (type error) *)

let val I = fn x => x
    val K = fn x => fn y => x
    val S = fn x => fn y => fn z => (x z) (y z)
in
  S (K (S I)) (S (K K) I) 1 (fn x => x or 1)
end

(* Result : type error *)
(* Self applicative function *)

let val f = fn x => x in
  f ((f f) 1, f "abc")
end

(* Result : (int, string) *)
(* Self applicative function *)

let val f = fn x => x + 1 in
  ((f f) 1, f 2)
end

(* Result : type error *)
(* Polymorphism with recursion *)

let rec iter = fn f => fn n => fn a =>
  if n = 0 then a else (iter f (n - 1) (f a))
in
  ( iter (fn x => x + 1) 10 100, 
    iter (fn x => x or false) 10 false
  )
end

(* Result : (int, bool) *)
(* Polymorphism with recursion (type error) *)

let rec iter = fn f => fn n => fn a =>
  if n = 0 then a else (iter f (n - 1) (f a))
in
  ( iter (fn x => x + 1) 10 100, 
    iter (fn x => x or false) "wrong" false
  )
end

(* Result : type error *)
(* Polymorphism with WRITE *)

let val print = fn x => 
  (write x; true)
in
  (print 1, (print "hello world", print true))
end

(* Reseult : (bool, (bool, bool)) *)
(* Polymorphism with WRITE (type error) *)

let val print = fn x => 
  (write x; true) 
in
  (print 1, (print (fn x => x), print true))
end

(* Result : type error *)
(* Polymorphism with EQUAL *)

let val foo = fn x => fn y =>
  if x = y then x else y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (
      (foo i 2, foo s "bye world"), 
      (foo b false, foo l (malloc 20))
    )
  end
end

(* Reseult : ((int, string), (bool, loc (int))) *)
(* Polymorphism with EQUAL (type error) *)

let val foo = fn x => fn y =>
  if x = y then x else y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (
      (foo i 2, foo s "bye world"), 
      (foo (fn x => x + 1) (fn y => y - 1), foo l (malloc 20))
    )
  end
end

(* Reseult : type error *)
(* Polymorphism with WRITE + EQUAL *)

let val bar = fn x => fn y =>
  if x = y then 
    write x
  else 
    write y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (bar i 2, bar s "bye world");
    (fn z => (z, bar "aa" "bb")) (bar b false)
  end
end
    
(* Result : (bool, string) *)
(* Polymorphism with WRITE + EQUAL (type error)*)

let val bar = fn x => fn y =>
  if x = y then 
    write x
  else 
    write y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (bar i 2, bar s "bye world");
    (fn z => (z, bar (malloc "aa") (malloc "bb"))) (bar b false)
  end
end
    
(* Result : type erro *)
(* Polymorphism trap (type scheme generalization) : type check success *)

let val k = fn x =>
  (* This y should not be generalized, since x is in type env *)
  let val y = x in 
    (y false, y true)
  end
in
  k (fn x => x or true)
end

(* Result : (bool, bool) *)
(* Polymorphism trap (type scheme generalization) : type check fail *)

let val k = fn x =>
  (* This y should not be generalized, since x is in type env *)
  let val y = x in 
    (y 1, y true)
  end
in
  k (fn x => x or true)
end

(* Result : type error *)
(* Polymorphism trap (malloc) : type check success *)

let rec f = fn x => malloc (fn x => x) in (* This does not invoke malloc *)
  write ((!(f 10)) true); write ((!(f true)) "hello")
end

(* Result : string *)
(* Polymorphism trap (malloc) : type check fail *)

let val my_malloc = fn x => malloc x in
  let val f = (write "calling my_malloc"; my_malloc (fn x => x)) in 
    f := (fn x => x + 1); write ((!f) 10); (!f) true
  end
end

(* Result : type error *)
(* Polymorphic toy 1 *)

let val f = fn x => x in
  (f 1, f true)
end

(* Result : (int, bool) *)
(* SKI combinators (type error) *)

let val I = fn x => x
    val K = fn x => fn y => x
    val S = fn x => fn y => fn z => (x z) (y z)
in
  S (K (S I)) (S (K K) I) 1 (fn x => x or 1)
end

(* Result : type error *)
(* Self applicative function *)

let val f = fn x => x in
  f ((f f) 1, f "abc")
end

(* Result : (int, string) *)
(* Self applicative function *)

let val f = fn x => x + 1 in
  ((f f) 1, f 2)
end

(* Result : type error *)
(* Polymorphism with recursion *)

let rec iter = fn f => fn n => fn a =>
  if n = 0 then a else (iter f (n - 1) (f a))
in
  ( iter (fn x => x + 1) 10 100, 
    iter (fn x => x or false) 10 false
  )
end

(* Result : (int, bool) *)
(* Polymorphism with recursion (type error) *)

let rec iter = fn f => fn n => fn a =>
  if n = 0 then a else (iter f (n - 1) (f a))
in
  ( iter (fn x => x + 1) 10 100, 
    iter (fn x => x or false) "wrong" false
  )
end

(* Result : type error *)
(* Polymorphism with WRITE *)

let val print = fn x => 
  (write x; true)
in
  (print 1, (print "hello world", print true))
end

(* Reseult : (bool, (bool, bool)) *)
(* Polymorphism with WRITE (type error) *)

let val print = fn x => 
  (write x; true) 
in
  (print 1, (print (fn x => x), print true))
end

(* Result : type error *)
(* Polymorphism with EQUAL *)

let val foo = fn x => fn y =>
  if x = y then x else y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (
      (foo i 2, foo s "bye world"), 
      (foo b false, foo l (malloc 20))
    )
  end
end

(* Reseult : ((int, string), (bool, loc (int))) *)
(* Polymorphism with EQUAL (type error) *)

let val foo = fn x => fn y =>
  if x = y then x else y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (
      (foo i 2, foo s "bye world"), 
      (foo (fn x => x + 1) (fn y => y - 1), foo l (malloc 20))
    )
  end
end

(* Reseult : type error *)
(* Polymorphism with WRITE + EQUAL *)

let val bar = fn x => fn y =>
  if x = y then 
    write x
  else 
    write y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (bar i 2, bar s "bye world");
    (fn z => (z, bar "aa" "bb")) (bar b false)
  end
end
    
(* Result : (bool, string) *)
(* Polymorphic toy 2 (type error) *)

let val f = fn x => x + 1 in
  (f 1, f true)
end

(* Result : type error *)
(* Polymorphism with WRITE + EQUAL (type error)*)

let val bar = fn x => fn y =>
  if x = y then 
    write x
  else 
    write y
in
  let val i = 1
      val s = "hello world" 
      val b = true 
      val l = malloc 10
  in
    (bar i 2, bar s "bye world");
    (fn z => (z, bar (malloc "aa") (malloc "bb"))) (bar b false)
  end
end
    
(* Result : type erro *)
(* Polymorphism trap (type scheme generalization) : type check success *)

let val k = fn x =>
  (* This y should not be generalized, since x is in type env *)
  let val y = x in 
    (y false, y true)
  end
in
  k (fn x => x or true)
end

(* Result : (bool, bool) *)
(* Polymorphism trap (type scheme generalization) : type check fail *)

let val k = fn x =>
  (* This y should not be generalized, since x is in type env *)
  let val y = x in 
    (y 1, y true)
  end
in
  k (fn x => x or true)
end

(* Result : type error *)
(* Polymorphism trap (malloc) : type check success *)

let rec f = fn x => malloc (fn x => x) in (* This does not invoke malloc *)
  write ((!(f 10)) true); write ((!(f true)) "hello")
end

(* Result : string *)
(* Polymorphism trap (malloc) : type check fail *)

let val my_malloc = fn x => malloc x in
  let val f = (write "calling my_malloc"; my_malloc (fn x => x)) in 
    f := (fn x => x + 1); write ((!f) 10); (!f) true
  end
end

(* Result : type error *)
(* Polymorphic toy 2 *)

let val I = fn x => x
    val fst = fn x => x.1
    val const = fn n => 10
in
  (I 1, I true);
  fst (1, true) + fst (2, "4190.310") - 
  const 1 + const true + const "programming language"
end

(* Result : int *)
(* Polymorphic toy 2 (type error) *)

let val I = fn x => x
    val fst = fn x => x.1
    val const = fn n => 10
in
  (I 1, I true);
  fst (1, true) + fst ("wrong", "4190.310") - 
  const 1 + const true + const "programming language"
end

(* Result : type error *)
(* Polymorphic toy with imperatives *)

let val f = fn x => malloc x in 
  let val a = f 10 
      val b = f "pl"
      val c = f true 
  in
    a := !a + 1; 
    (b := "type checker", c := !c or false)
  end
end

(* Result : (string, bool) *)
(* Polymorphic toy with imperatives (type error) *)

let val f = fn x => malloc x in 
  let val a = f 10 
      val b = f "pl"
      val c = f true 
  in
    a := !a + 1; 
    (c := !c + 1; b := "type checker")
  end
end

(* Result : type error *)
(* Polymorphic swap *)

let val swap = (fn order_pair => 
  if (order_pair.1) (order_pair.2) then
    (order_pair.2)
  else 
    (order_pair.2.2, order_pair.2.1))
in
  ( swap (fn pair => pair.1 + 1 = pair.2, (1, 2)),
    swap (fn pair => pair.1 or pair.2, (true, false))
  )
end

(* Result : ((int, int), (bool, bool)) *)
(* Polymorphic swap (type error) *)

let val swap = (fn order_pair => 
  if (order_pair.1) (order_pair.2) then
    (order_pair.2)
  else 
    (order_pair.2.2, order_pair.2.1))
in
  ( swap (fn pair => pair.1 + 1 = pair.2, (1, 2)),
    swap (fn pair => pair.1 or pair.2, (4, 3))
  )
end

(* Result : type error *)
(* SKI combinators *)

let val I = fn x => x
    val K = fn x => fn y => x
    val S = fn x => fn y => fn z => (x z) (y z)
in
  S (K (S I)) (S (K K) I) 1 (fn x => x + 1)
end

(* Result : int *)
