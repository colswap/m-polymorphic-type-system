# M Language: Let-Polymorphic Type System ("High-protein M")

This project implements a "let-polymorphic" type system for the M language .

This is a significant upgrade from the "simple type system" (HW7), which would reject powerful and correct programs. This new system, based on Hindley-Milner principles, can correctly infer and handle polymorphic types, allowing for far greater code reusability [cite: 1084-1085].

## Project Context

* **Course:** 4190.310 Programming Languages (Spring 2025)
* **Institution:** Seoul National University
* **Tech Stack:** **OCaml**

---

## Core Implementation

* **Let-Polymorphism:** Implements a type inference engine that correctly handles polymorphism.
* **Polymorphic Functions:** The system can type-check reusable polymorphic functions, such as the identity function (`let val I = fn x => x in I I; I 1 + I true`), which was impossible in the simple type system [cite: 1087-1097].
* **SKI Combinators:** Successfully types complex polymorphic programs like the SKI combinators (`S(K (SI)) (S (KK) I)`) [cite: 1119-1125].
* **Imperative Features:** Safely handles the interaction between polymorphism and imperative features (like `malloc`), a notoriously difficult problem in type system design [cite: 1098-1109]. For example, it correctly types `let val f = fn x => malloc x in f 10; f true`.

This type checker statically guarantees that well-typed M programs will not have type errors at runtime.