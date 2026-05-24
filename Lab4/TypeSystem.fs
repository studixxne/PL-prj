namespace FMinus

open AST

// Type.infer() must raise this if the input program seems to have a type error.
exception TypeError

// The types available in our F- language.
type Type =
  | Int
  | Bool
  | TyVar of string
  | Func of Type * Type

type TypeEnv = Map<string, Type>
type EquationList = list<Type * Type>

module Type =

  let TyVar_num = ref 0
  let TyVar_num_inc () = TyVar_num := !TyVar_num + 1

  let new_TyVar() : Type = 
    TyVar_num_inc()
    TyVar("t" + string !TyVar_num)

  // Convert the given 'Type' to a string.
  let rec toString (typ: Type): string =
    match typ with
    | Int -> "int"
    | Bool -> "bool"
    | TyVar s -> s
    | Func (t1, t2) -> sprintf "(%s) -> (%s)" (toString t1) (toString t2)

  let rec Gen (tenv : TypeEnv) (exp: Exp) (t : Type) : EquationList =
    match exp with
    | Num i -> [(t, Int)]
    | True | False -> [(t, Bool)]
    | Var var_name -> if Map.containsKey var_name tenv then [(Map.find var_name tenv, t)] else raise TypeError

    | Neg e1 -> [(t, Int)] @ (Gen tenv e1 Int)

    | Add (e1, e2) | Sub (e1, e2) -> [(t, Int)] @ (Gen tenv e1 Int) @ (Gen tenv e2 Int)

    | LessThan (e1, e2) | GreaterThan (e1, e2) -> [(t, Bool)] @ (Gen tenv e1 Int) @ (Gen tenv e2 Int)

    | Equal (e1, e2) | NotEq (e1, e2) -> 
      let new_typeVar = new_TyVar()
      let res = [(t, Bool)] @ (Gen tenv e1 new_typeVar) @ (Gen tenv e2 new_typeVar)
      res

    | IfThenElse (e1, e2, e3) -> (Gen tenv e1 Bool) @ (Gen tenv e2 t) @ (Gen tenv e3 t)

    | LetIn (var_name, e1, e2) -> 
      let new_typeVar = new_TyVar()
      (Gen tenv e1 new_typeVar) @ (Gen (Map.add var_name new_typeVar tenv) e2 t)

    | LetFunIn (fun_name, param_name, e1, e2) ->
      let new_TyVarA = new_TyVar()
      let new_TyVarR = new_TyVar()
      (Gen (Map.add param_name new_TyVarA tenv) e1 new_TyVarR) @ (Gen (Map.add fun_name (Func(new_TyVarA, new_TyVarR)) tenv) e2 t)

    | LetRecIn (fun_name, param_name, e1, e2) ->
      let new_TyVarA = new_TyVar()
      let new_TyVarR = new_TyVar()
      let tenv1 = Map.add fun_name (Func(new_TyVarA, new_TyVarR)) tenv
      let tenv2 = Map.add param_name new_TyVarA tenv1
      (Gen tenv2 e1 new_TyVarR) @ (Gen tenv1 e2 t)

    | Fun (param_name, e1) ->
      let ta = new_TyVar()
      let tr = new_TyVar()
      [(t, Func(ta, tr))] @ (Gen (Map.add param_name ta tenv) e1 tr)

    | App (e1, e2) ->
      let new_TyVarA = new_TyVar()
      (Gen tenv e1 (Func(new_TyVarA, t))) @ (Gen tenv e2 new_TyVarA)

  let rec Apply (tenv: TypeEnv) (t: Type) : Type =
    match t with
    | Int -> Int
    | Bool -> Bool
    | Func(t1, t2) -> Func(Apply tenv t1, Apply tenv t2)
    | TyVar x -> if Map.containsKey x tenv then Apply tenv (Map.find x tenv) else t

  let rec occur (t_var: string) (t: Type) : bool =
    match t with
    | Int -> false
    | Bool -> false
    | TyVar x' -> t_var = x'
    | Func(a, b) -> (occur t_var a) || (occur t_var b)

  let rec Extend (t_var: string) (typ: Type) (prev: TypeEnv) : TypeEnv = 
    let s = Map.map (fun key t -> Apply (Map.add t_var typ Map.empty) t) prev
    let s2 = Map.add t_var typ s
    s2 

  let rec Unify (equation: Type * Type) (prev: TypeEnv) : TypeEnv =
    match equation with
    | Int, Int -> prev
    | Bool, Bool -> prev
    | TyVar a, t ->
      match t with
      | TyVar a' -> if a = a' then prev else Extend a (TyVar a') prev
      | _ -> if occur a t then raise TypeError else Extend  a t prev
    | t, TyVar a -> Unify (TyVar a, t) prev
    | Func (a1, a2), Func (b1, b2) ->
      let s1 = Unify (a1, b1) prev
      let s2 = Unify ((Apply s1 a2), (Apply s1 b2)) s1
      s2
    | _ -> raise TypeError

  let rec Solve (eqaList : list<Type * Type>) (subst: TypeEnv) : TypeEnv =
    match eqaList with
    | [] -> subst
    | (t1, t2) :: tail ->
      let subst2 = Unify ((Apply subst t1), (Apply subst t2)) subst
      Solve tail subst2  

  let print_eqa eqa =
    List.iter (fun (ty1, ty2) -> printfn "%s = %s ^ " (toString ty1) (toString ty2)) eqa

  let print_subs (subs: Map<string, Type>) =
    Map.iter (fun k typ -> printfn "%s = %s" (k) (toString typ)) subs
        
  // Return the inferred type of the input program.
  let infer (prog: Program) : Type =
    let typeEquation = Gen Map.empty prog (TyVar("t0"))

    try
      let substitution = Solve typeEquation Map.empty
      // print_eqa typeEquation
      // print_subs substitution
      let type_res = Apply substitution (TyVar "t0")
      type_res

    with
    | _ -> raise TypeError