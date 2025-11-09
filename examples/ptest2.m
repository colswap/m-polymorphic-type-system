(* Additional Test 2 (Revised): Expansive check with side-effects *)

let val f = (
  let val r = malloc 0 in
    (r := 1; fn x => x)
  end
)
in
  (f 1, f true)
end

(* Expected Result : Type Checking Failed *)
(* let 바인딩의 표현식이 expansive하므로 f의 타입이 일반화되지 않아, 첫 사용에 타입이 int -> int로 고정되어야 합니다. *)