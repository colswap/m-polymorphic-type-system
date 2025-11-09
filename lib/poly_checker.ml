(* Without LSP *)
(*
 * SNU 4190.310 Programming Languages
 * Let-Polymorphic Type Checker (Final Corrected Version)
 *)

open M

type var = string
type flag = Top | Equatable | Writable

type typ =
  | TInt
  | TBool
  | TString
  | TPair of typ * typ
  | TLoc of typ
  | TFun of typ * typ
  | TVar of tvar
and tvar = { id : int; mutable link : typ option; mutable flag : flag }

type typ_scheme =
  | SimpleTyp of typ
  | GenTyp of tvar list * typ

type typ_env = (M.id * typ_scheme) list

let tvar_count = ref 0
let new_tvar flag =
  tvar_count := !tvar_count + 1;
  TVar { id = !tvar_count; link = None; flag = flag }

let rec repr ty =
  match ty with
  | TVar ({ link = Some t; _ } as tv) ->
      let final_type = repr t in
      tv.link <- Some final_type;
      final_type
  | _ -> ty

let ftv t =
  let rec ftv_rec t visited_ids =
    match repr t with
    | TVar tv ->
        if List.mem tv.id visited_ids then (visited_ids, [])
        else (tv.id :: visited_ids, [tv])
    | TPair (t1, t2) | TFun (t1, t2) ->
        let visited1, ftv1 = ftv_rec t1 visited_ids in
        let visited2, ftv2 = ftv_rec t2 visited1 in
        (visited2, ftv1 @ ftv2)
    | TLoc t' -> ftv_rec t' visited_ids
    | _ -> (visited_ids, [])
  in
  let _, result = ftv_rec t [] in
  List.fold_left (fun acc tv -> if List.exists (fun t -> t.id = tv.id) acc then acc else tv :: acc) [] result

let ftv_of_env env =
  List.fold_left
    (fun acc (_, scheme) ->
      let tvs = match scheme with
        | SimpleTyp t -> ftv t
        | GenTyp (vars, t) ->
            let body_tvs = ftv t in
            let bound_ids = List.map (fun tv -> tv.id) vars in
            List.filter (fun tv -> not (List.mem tv.id bound_ids)) body_tvs
      in
      List.fold_left (fun inner_acc tv -> if List.exists (fun t -> t.id = tv.id) inner_acc then inner_acc else tv :: inner_acc) acc tvs)
    [] env

let generalize env t =
  let env_ftv = ftv_of_env env in
  let typ_ftv = ftv t in
  let generalizable_tvs =
    List.filter (fun tv -> not (List.exists (fun etv -> etv.id = tv.id) env_ftv)) typ_ftv
  in
  if generalizable_tvs = [] then SimpleTyp t
  else GenTyp (generalizable_tvs, t)

let instantiate scheme =
  match scheme with
  | SimpleTyp t -> t
  | GenTyp (vars, t) ->
      let subst_map = List.map (fun tv -> (tv.id, new_tvar tv.flag)) vars in
      let rec clone t =
        match repr t with
        | TVar tv as original_tvar ->
            (try List.assoc tv.id subst_map with Not_found -> original_tvar)
        | TPair (t1, t2) -> TPair (clone t1, clone t2)
        | TLoc t' -> TLoc (clone t')
        | TFun (t1, t2) -> TFun (clone t1, clone t2)
        | other -> other
      in
      clone t

exception Unification_error

(* 제약 조건 검사 함수 최종 수정 *)
let is_writable_type t =
  match repr t with
  | TPair _ | TLoc _ | TFun _ -> false
  | _ -> true

let is_equatable_type t =
  match repr t with
  | TFun _ -> false
  | _ -> true

let get_rank = function Writable -> 0 | Equatable -> 1 | Top -> 2
let min_flag f1 f2 = if get_rank f1 <= get_rank f2 then f1 else f2

let rec unify t1 t2 =
  let t1 = repr t1 in
  let t2 = repr t2 in
  match (t1, t2) with
  | TVar tv1, TVar tv2 when tv1.id == tv2.id -> ()
  | TVar tv, t | t, TVar tv ->
      if List.exists (fun ftv -> ftv.id == tv.id) (ftv t) then
        raise Unification_error;

      (match tv.flag with
      | Top -> ()
      | Equatable -> if not (is_equatable_type t) then raise Unification_error
      | Writable -> if not (is_writable_type t) then raise Unification_error);

      (match repr t with
      | TVar tv2 -> tv.flag <- min_flag tv.flag tv2.flag
      | _ -> ());
      tv.link <- Some t

  | TPair (a1, b1), TPair (a2, b2) | TFun (a1, b1), TFun (a2, b2) ->
      unify a1 a2;
      unify b1 b2
  | TLoc t1', TLoc t2' -> unify t1' t2'
  | _, _ when t1 = t2 -> ()
  | _, _ -> raise Unification_error

let rec is_expansive (exp : M.exp) : bool =
  match exp with
  | CONST _ | VAR _ | FN _ | READ -> false
  | APP _ -> true
  | LET (VAL (_, e1), e2) -> is_expansive e1 || is_expansive e2
  | LET (REC (_, _, e1), e2) -> is_expansive e1 || is_expansive e2
  | IF (e1, e2, e3) -> is_expansive e1 || is_expansive e2 || is_expansive e3
  | BOP _ -> true
  | WRITE e -> is_expansive e
  | MALLOC _ -> true
  | ASSIGN (e1, e2) -> is_expansive e1 || is_expansive e2
  | BANG e -> is_expansive e
  | SEQ (e1, e2) -> is_expansive e1 || is_expansive e2
  | PAIR (e1, e2) -> is_expansive e1 || is_expansive e2
  | FST e | SND e -> is_expansive e

let rec w (env : typ_env) (exp : M.exp) : typ =
  try
    match exp with
    | CONST (N _) -> TInt
    | CONST (S _) -> TString
    | CONST (B _) -> TBool
    | VAR x ->
        let ty_scheme = try List.assoc x env with Not_found -> raise (M.TypeError ("Unbound variable: " ^ x)) in
        instantiate ty_scheme
    | FN (x, e) ->
        let alpha = new_tvar Top in
        w ((x, SimpleTyp alpha) :: env) e |> fun body_t ->
        TFun (alpha, body_t)
    | APP (e1, e2) ->
        let fun_t = w env e1 in
        let arg_t = w env e2 in
        let ret_t = new_tvar Top in
        unify fun_t (TFun (arg_t, ret_t));
        ret_t
    | LET (VAL (x, e1), e2) ->
        let t1 = w env e1 in
        let t_scheme = if is_expansive e1 then SimpleTyp t1 else generalize env t1 in
        w ((x, t_scheme) :: env) e2
    | LET (REC (f, x, e1), e2) ->
        let alpha = new_tvar Top in
        let t_f = w ((f, SimpleTyp alpha) :: env) (FN (x, e1)) in
        unify alpha t_f;
        let t_scheme = generalize env alpha in
        w ((f, t_scheme) :: env) e2
    | IF (e1, e2, e3) ->
        unify (w env e1) TBool;
        let t2 = w env e2 in
        let t3 = w env e3 in
        unify t2 t3;
        t2
    | BOP (op, e1, e2) ->
        let t1 = w env e1 in
        let t2 = w env e2 in
        (match op with
        | ADD | SUB -> unify t1 TInt; unify t2 TInt; TInt
        | AND | OR -> unify t1 TBool; unify t2 TBool; TBool
        | EQ -> let alpha = new_tvar Equatable in unify t1 alpha; unify t2 alpha; TBool)
    | READ -> TInt
    | WRITE e ->
        let t = w env e in
        unify t (new_tvar Writable);
        t
    | MALLOC e -> TLoc (w env e)
    | ASSIGN (e1, e2) ->
        let t1 = w env e1 in
        let t2 = w env e2 in
        unify t1 (TLoc t2);
        t2
    | BANG e ->
        let t = w env e in
        let alpha = new_tvar Top in
        unify t (TLoc alpha);
        alpha
    | SEQ (e1, e2) -> ignore (w env e1); w env e2
    | PAIR (e1, e2) -> TPair (w env e1, w env e2)
    | FST e ->
        let pair_t = w env e in
        let t1 = new_tvar Top in
        unify pair_t (TPair (t1, new_tvar Top));
        t1
    | SND e ->
        let pair_t = w env e in
        let t2 = new_tvar Top in
        unify pair_t (TPair (new_tvar Top, t2));
        t2
  with
  | Unification_error -> raise (M.TypeError "Type unification failed")
  | M.TypeError msg -> raise (M.TypeError msg)

let rec m_of_typ t : M.typ =
  match repr t with
  | TInt -> M.TyInt
  | TBool -> M.TyBool
  | TString -> M.TyString
  | TPair (t1, t2) -> M.TyPair (m_of_typ t1, m_of_typ t2)
  | TLoc t' -> M.TyLoc (m_of_typ t')
  | TFun _ -> raise (M.TypeError "Program has a function type.")
  | TVar tv -> raise (M.TypeError ("Program has an unresolved polymorphic type: " ^ string_of_int tv.id))

let check (exp : M.exp) : M.typ =
  tvar_count := 0;
  w [] exp |> m_of_typ