(*
   CatML Abstract Syntax
   ----------------------
*)
module IntMap = Map.Make(Int);;

type var = string
type addr = int

type arith_type =
  | INT
  | BOOL
  | UNIT
  | PAIR of arith_type * arith_type
  | FUN of arith_type * arith_type
  | REF of arith_type


type expr =
  (* mutable refs *)
  | Loc of addr
  | Assignment of expr * expr
  | Ref of expr
  | Deref of expr
  (* unit *)
  | Unit
  (* boolean expression forms *)
  | Bool of bool
  | And of expr * expr
  | Or of expr * expr
  | Not of expr
  (* arithmetic expression forms *)
  | Int of int
  | Plus of expr * expr
  | Mult of expr * expr
  | Equal of expr * expr
  (* conditional expression form *)
  | If of expr * expr * expr
  (* Variables and let expressions *)
  | Var of var
  | Let of var * expr * expr
  (* pairs; functions; and recursive functions *)
  | Pair of expr * expr
  | Fun of arith_type * var * expr
  | First of expr
  | Second of expr
  | Fix of arith_type * var * var * expr
  | App of expr * expr

(* Define a type to represent finite store *)
type store = expr IntMap.t

(* empty_store : store *)
let empty_store : store = IntMap.empty

let rec store_lookup (s, i) : expr =
  IntMap.find i s

let store_new_loc ((s : store), value) : addr * store =
  let location = IntMap.cardinal s in
  (location, IntMap.add location value s)

let store_set_loc ((s : store), l, v) : store =
  IntMap.update l (Option.map (fun _ -> v)) s

(*
  is_val : expr -> bool
  in : AST [[e]]
  out : true iff e is a value
*)
let rec is_val e =
  match e with
  | Int _ -> true
  | Bool _ -> true
  | Unit -> true
  | Pair (e1, e2) -> is_val e1 && is_val e2
  | Fun _ -> true
  | Fix _ -> true
  | Ref _ -> true
  | Loc _ -> true
  | _ -> false

(*************************)
(* Operational Semantics *)
(*************************)

(* Define substitution *)
let rec subst (x, v, e) : expr =
  match e with
  | Assignment(e1,e2) -> Assignment(subst(x,v,e1),subst(x,v,e2))
  | Ref(e1) -> Ref(subst(x,v,e1))
  | Deref(e2) -> Deref(subst(x,v,e2))
  | Loc _ -> e
  | Unit -> Unit
  | Var y -> if x = y then v else Var y
  | Let (y, e1, e2) ->
      Let (y, subst (x, v, e1), if x = y then e2 else subst (x, v, e2))
  | Bool _ | Int _ -> e
  | And (e1, e2) -> And (subst (x, v, e1), subst (x, v, e2))
  | Or (e1, e2) -> Or (subst (x, v, e1), subst (x, v, e2))
  | Not e' -> Not (subst (x, v, e'))
  | Plus (e1, e2) -> Plus (subst (x, v, e1), subst (x, v, e2))
  | Mult (e1, e2) -> Mult (subst (x, v, e1), subst (x, v, e2))
  | Equal (e1, e2) -> Equal (subst (x, v, e1), subst (x, v, e2))
  | If (e0, e1, e2) -> If (subst (x, v, e0), subst (x, v, e1), subst (x, v, e2))
  (* subst in Pair *)
  | Pair (e1, e2) -> Pair (subst (x, v, e1), subst (x, v, e2))
  | First e1 -> First (subst (x, v, e1))
  | Second e1 -> Second (subst (x, v, e1))
  (* subst in Fun *)
  | Fun (t, y, e1) ->
      if x = y then Fun (t, y, e1) else Fun (t, y, subst (x, v, e1))
  (* subst in App *)
  | App (e1, e2) -> App (subst (x, v, e1), subst (x, v, e2))
  (* subst in Fix *)
  | Fix (t, f, y, e1) ->
      if x = y || x = f then Fun (t, y, e1) else Fun (t, y, subst (x, v, e1))

type step_result = Step of expr * store | NotReducible

(*
   step : expr -> step_result
   in : An expression [[e]]
   out : An expression [[e']] if e -> e' in the operational semantics;
         if no such [[e']] exists, returns [[NotReducible]]
*)
let rec step (e : expr) (s : store) : step_result =
  match e with
  | Assignment (e1, e2) -> 
    begin match step e1 s with
      | Step (e1', s') -> Step (Assignment(e1',e2),s')
      | NotReducible -> 
          begin match step e2 s with 
          | Step(e2',s') -> Step(Assignment(e1,e2'),s')
          | NotReducible ->
              begin match e1 with
              | Loc(l) -> Step(Unit, store_set_loc(s, l, e2))
              | _ -> NotReducible
              end
      end
    end
  | Loc(l) -> NotReducible
  | Deref(Loc(l)) -> Step(store_lookup(s, l), s)
  | Deref (e1) -> begin match step e1 s with
    | Step(e1',s') -> Step(Deref(e1'),s')
    | _ -> NotReducible
  end
  | Ref (e1) -> begin match step e1 s with
    | Step(e1',s') -> Step(Ref(e1'),s')
    | _ -> let (l, s) = store_new_loc(s, e1) in
        Step(Loc(l), s)
  end
  | Bool _ | Int _ | Unit -> NotReducible
  | Not (Bool b) -> Step (Bool (not b), s)
  | Not e1 ->
      begin match step e1 s with
      | Step(e1',s) -> Step (Not e1', s)
      | NotReducible -> NotReducible
      end
  | And (Bool b1, Bool b2) -> Step (Bool (b1 && b2), s)
  | And (e1, e2) ->
      begin match step e1 s with
      | Step(e1',s') -> Step (And(e1', e2), s')
      | NotReducible ->
          begin match step e2 s with
          | Step(e2',s') -> Step (And (e1, e2'),s')
          | NotReducible -> NotReducible
          end
      end
  | Or (Bool b1, Bool b2) -> Step (Bool (b1 || b2), s)
  | Or (e1, e2) ->
      begin match step e1 s with
      | Step(e1',s') -> Step (Or (e1', e2),s')
      | NotReducible ->
          begin match step e2 s with
          | Step(e2',s') -> Step (Or (e1, e2'),s')
          | NotReducible -> NotReducible
          end
      end
  | Plus (Int n1, Int n2) -> Step (Int (n1 + n2),s)
  | Plus (e1, e2) ->
      begin match step e1 s with
      | Step (e1',s') -> Step (Plus (e1', e2),s')
      | NotReducible ->
          begin match step e2 s with
          | Step(e2',s') -> Step (Plus (e1, e2'),s')
          | NotReducible -> NotReducible
          end
      end
  | Mult (Int n1, Int n2) -> Step (Int (n1 * n2),s)
  | Mult (e1, e2) ->
      begin match step e1 s with
      | Step (e1',s') -> Step (Mult (e1', e2),s)
      | NotReducible ->
          begin match step e2 s with
          | Step (e2', s') -> Step (Mult (e1, e2'),s')
          | NotReducible -> NotReducible
          end
      end
  | Equal (Int n1, Int n2) -> Step (Bool (n1 = n2),s)
  | Equal (e1, e2) ->
      begin match step e1 s with
      | Step(e1',s') -> Step (Equal (e1', e2),s')
      | NotReducible ->
          begin match step e2 s with
          | Step(e2',s') -> Step (Equal (e1, e2'),s')
          | NotReducible -> NotReducible
          end
      end
  | If (Bool true, e1, _) -> Step (e1,s)
  | If (Bool false, _, e2) -> Step (e2,s)
  | If (e1, e2, e3) ->
      begin match step e1 s with
      | Step(e1',s') -> Step (If (e1', e2, e3),s')
      | NotReducible -> NotReducible
      end
  | Var _ -> NotReducible
  | Let (x, e1, e2) ->
      begin match step e1 s with
      | Step(e1',s') -> Step (Let (x, e1', e2),s')
      | NotReducible ->
          if is_val e1 then Step (subst (x, e1, e2),s) else NotReducible
      end
  (* Step for Pair *)
  (*    Contextual reduction *)
  | Pair (e1, e2) ->
      begin match step e1 s with
      | Step(e1',s') -> Step (Pair (e1', e2),s')
      | NotReducible ->
          begin match step e2 s with
          | Step(e2',s') -> Step (Pair (e1, e2'),s')
          | NotReducible -> NotReducible
          end
      end
  (* Computational reduction for First and Second *)
  | First (Pair (e1, e2)) -> Step (e1,s)
  | First e1 ->
      begin match step e1 s with
      | Step(e1',s) -> Step (First e1', s)
      | NotReducible -> NotReducible
      end
  | Second (Pair (e1, e2)) -> Step (e2,s)
  | Second e1 ->
      begin match step e1 s with
      | Step(e1',s) -> Step (Second e1', s)
      | NotReducible -> NotReducible
      end
  (* Step for Fun *)
  | Fun _ -> NotReducible
  (* Step for Fix *)
  | Fix (t, f, x, e1) -> NotReducible
  (* Step for App *)
  | App (e1, e2) ->
      (*   Contextual reduction L *)
      begin match step e1 s with
      | Step (e1',s') -> Step (App (e1', e2),s')
      | NotReducible ->
          (*    Contextual reduction R *)
          begin match step e2 s with
          | Step (e2',s') -> Step (App (e1, e2'),s')
          | NotReducible ->
              (*    Computational reduction *)
              if is_val e2 then
                begin match e1 with
                | Fix (t, f, x, e) -> Step (subst (f, e1, subst (x, e2, e)),s)
                | Fun (t, x, e) -> Step (subst (x, e2, e),s)
                | _ -> NotReducible
                end
              else NotReducible
          end
      end

(*
   multistep : expr -> expr
   in : AST [[e]]
   out : [[e']] such that e ->* e' -/-> in the operational semantics
*)
let rec multistep e s =
  match step e s with Step (e',s') -> multistep e' s' | NotReducible -> e

(*****************)
(* Type checking *)
(*****************)

(* Define a type to represent finite maps/typing contexts *)
type context = (var * arith_type) list

(* empty_context : context *)
let empty_context : context = []

(* lookup : context * var -> arith_type option
 * input :
 *    g - a typing context
 *    x - a variable
 * output :
 *    if (x,tau) is in g, return Some tau
 *    otherwise, return None
 *)
let rec lookup (g, x) : arith_type option =
  match g with
  | [] -> None
  | (y, tp) :: g' -> if x = y then Some tp else lookup (g', x)

(* extend : context * var * arith_type -> context
 * input:
 *    g - a typing context
 *    x - a variable
 *    tp - an arith_type
 * output:
 *    A typing context that maps x to tp and any other y to g(y)
 *)
let extend (g, x, tp) : context = (x, tp) :: g

let rec type_of_expr (g, e) : arith_type option =
  match e with
  | Loc _ -> None (* We shouldn't encounter Loc during typing stage *)
  | Unit -> Some UNIT
  | Ref e1 ->
    begin match type_of_expr (g, e1) with
    | Some t -> Some (REF t)
    | None -> None
    end
  | Deref e1 ->
    begin match type_of_expr (g, e1) with
    | Some (REF t) -> Some t
    | _ -> None
    end
  | Assignment (e1, e2) ->
    begin match (type_of_expr (g, e1), type_of_expr (g, e2)) with
    | (Some(REF t1), t2) -> Some UNIT
    | _ -> None
    end
  | Var x -> lookup (g, x)
  | Let (x, e1, e2) ->
      begin match type_of_expr (g, e1) with
      | None -> None
      | Some tp -> type_of_expr (extend (g, x, tp), e2)
      end
  | Bool _ -> Some BOOL
  | And (e1, e2) | Or (e1, e2) ->
      begin match (type_of_expr (g, e1), type_of_expr (g, e2)) with
      | Some BOOL, Some BOOL -> Some BOOL
      | _, _ -> None
      end
  | Not e' ->
      begin match type_of_expr (g, e') with Some BOOL -> Some BOOL | _ -> None
      end
  | Int _ -> Some INT
  | Plus (e1, e2) | Mult (e1, e2) ->
      begin match (type_of_expr (g, e1), type_of_expr (g, e2)) with
      | Some INT, Some INT -> Some INT
      | _, _ -> None
      end
  | Equal (e1, e2) ->
      begin match (type_of_expr (g, e1), type_of_expr (g, e2)) with
      | Some INT, Some INT -> Some BOOL
      | _, _ -> None
      end
  | If (e0, e1, e2) ->
      begin match
        (type_of_expr (g, e0), type_of_expr (g, e1), type_of_expr (g, e2))
      with
      | Some BOOL, Some t1, Some t2 -> if t1 = t2 then Some t1 else None
      | _, _, _ -> None
      end
  (* Type of Pair *)
  | Pair (e1, e2) ->
      begin match (type_of_expr (g, e1), type_of_expr (g, e2)) with
      | Some t1, Some t2 -> Some (PAIR (t1, t2))
      | _ -> None
      end
  (* Type of First *)
  | First e1 ->
      begin match type_of_expr (g, e1) with
      | Some (PAIR (t1, _)) -> Some t1
      | _ -> None
      end
  (* Type of Second *)
  | Second e1 ->
      begin match type_of_expr (g, e1) with
      | Some (PAIR (_, t2)) -> Some t2
      | _ -> None
      end
  (* Type of Fun *)
  | Fun (t, x, e1) ->
      begin match type_of_expr (extend (g, x, t), e1) with
      | Some t_out -> Some (FUN (t, t_out))
      | _ -> None
      end
  (* Type of App *)
  | App (e1, e2) ->
      begin match (type_of_expr (g, e1), type_of_expr (g, e2)) with
      | Some t, Some t2 ->
          begin match t with
          | FUN (t1, t') -> if t1 = t2 then Some t' else None
          | _ -> None
          end
      | _ -> None
      end
  (* Type of Fix *)
  | Fix (FUN (t1, t2), f, x, e) ->
      let g' = extend (extend (g, x, t1), f, FUN (t1, t2)) in
      begin match type_of_expr (g', e) with
      | Some t2' -> if t2 = t2' then Some (FUN (t1, t2)) else None
      | None -> None
      end
  | Fix _ -> None

(********************************************)
(* Utility functions for working with ARITH *)
(********************************************)

let rec string_of_type t = 
  match t with 
  | BOOL -> "bool"
  | INT -> "int"
  | PAIR (t1, t2) -> let s1 = string_of_type t1 in let s2 = string_of_type t2 in "(" ^ s1 ^ "," ^ s2 ^ ")"
  | FUN (t1, t2) -> let s1 = string_of_type t1 in let s2 = string_of_type t2 in "(" ^ s1 ^ "->" ^ s2 ^ ")"
  | UNIT -> "unit"
  | REF t -> "ref (" ^ string_of_type t ^ ")"

(*
  string_of_expr : expr -> string
  in : An expression AST [[e]].
  out : The concrete expression e in string format.
*)
let rec string_of_expr e =
  match e with
  | Unit -> "Unit"
  | Assignment(e1,e2) -> string_of_expr e1 ^ " := " ^ string_of_expr e2
  | Ref(e) -> "Ref (" ^ string_of_expr e ^ ")"
  | Deref(e) -> "Deref (" ^ string_of_expr e ^ ")"
  | Loc l -> "Loc " ^ string_of_int l
  | Var x -> x
  | Let (x, e1, e2) ->
      "Let " ^ x ^ " = " ^ string_of_expr e1 ^ " In " ^ string_of_expr e2
  | Bool true -> "True"
  | Bool false -> "False"
  | Int n -> string_of_int n
  | And (e1, e2) -> "(" ^ string_of_expr e1 ^ " And " ^ string_of_expr e2 ^ ")"
  | Or (e1, e2) -> "(" ^ string_of_expr e1 ^ " Or " ^ string_of_expr e2 ^ ")"
  | Not e1 -> "(Not " ^ string_of_expr e1 ^ ")"
  | Plus (e1, e2) -> "(" ^ string_of_expr e1 ^ " + " ^ string_of_expr e2 ^ ")"
  | Mult (e1, e2) -> "(" ^ string_of_expr e1 ^ " x " ^ string_of_expr e2 ^ ")"
  | Equal (e1, e2) -> "(" ^ string_of_expr e1 ^ " = " ^ string_of_expr e2 ^ ")"
  | If (e1, e2, e3) ->
      "If " ^ string_of_expr e1 ^ " Then " ^ string_of_expr e2 ^ " Else "
      ^ string_of_expr e3
  (* String of Pair *)
  | Pair (e1, e2) -> "(" ^ string_of_expr e1 ^ "," ^ string_of_expr e2 ^ ")"
  | First e1 -> "First " ^ string_of_expr e1;
  | Second e2 -> "Second " ^ string_of_expr e2;
  (* String of Fun *)
  | Fun (t, x, e1) -> "Fun " ^  "(" ^ string_of_expr (Var(x)) ^ " : " ^ string_of_type t ^ ") -> "  ^ string_of_expr e1;
  (* String of App *)
  | App (e1, e2) -> string_of_expr e1 ^ " " ^ string_of_expr e2
  (* String of Fix *) (* Fix : type f . x -> expression *)
  | Fix (t, f, x, e1) -> "Fix " ^ " : " ^ (string_of_type t) ^ (string_of_expr (Var(f))) ^ " . " ^ string_of_expr (Var(x)) ^ " -> "  ^ string_of_expr e1


(*
  pretty_trace : expr -> bool -> unit
  in : AST [[e]], stepper flag
  out : ()
  side effects : Pretty prints execution trace of e. Blocks on keystroke
  between reductions if stepper is on.
*)
let rec pretty_trace e (s: store) stepper =
  Printf.printf "%s" (string_of_expr e);
  Printf.printf "\nstore: ";
  IntMap.iter (fun x e -> Printf.printf "%i->%s " (x) (string_of_expr e)) s;

  if stepper then ignore (read_line ()) else ();
  if is_val e then (
    Printf.printf "\n";
    flush stdout)
  else
    match step e s with
    | NotReducible ->
        Printf.printf "  (Bad, Stuck Expression)\n";
        flush stdout
    | Step (e', s') ->
        Printf.printf "->\n";
        flush stdout;
        pretty_trace e' s' stepper

let rec execute e s =
  if is_val e then Printf.printf "%s\n" (string_of_expr e)
  else
    match step e s with
    | NotReducible -> Printf.printf "(Bad, Stuck Expression)"
    | Step (e',s') -> execute e' s'

(* used for test suite to check that evaluated outputs 
are as expected *)
let rec return_string e s =
  if is_val e then string_of_expr e
  else
    match step e s with
    | NotReducible -> "(Bad, Stuck Expression)"
    | Step (e',s') -> return_string e' s'

(*
  stepper : expr -> ()
  in : AST [[e]]
  out : ()
  side effects : Pretty prints execution trace of e. Blocks on keystroke
  between reductions.
*)
let rec stepper e = pretty_trace e empty_store true

(*
  tracer : expr -> ()
  in : AST [[e]]
  out : ()
  side effects : Pretty prints execution trace of e.
*)
let rec tracer e = pretty_trace e empty_store false
