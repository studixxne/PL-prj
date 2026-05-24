module FMinus

open AST
open Types

let getInt (v: Val) : int =
  match v with
  | Int i -> i
  | _ -> raise UndefinedSemantics

let isInt (v: Val) : bool =
  match v with
  | Int i -> true
  | _ -> false

let getBool (v: Val) : bool =
  match v with
  | Bool t -> t
  | _ -> raise UndefinedSemantics

let isBool (v: Val) : bool =
  match v with
  | Bool t -> true
  | _ -> false

// Evaluate expression into a value, under the given environment.
let rec evalExp (exp: Exp) (env: Env) : Val =
  match exp with
  | Num i -> Int i
  | True -> Bool true
  | False -> Bool false

  | Var var -> try Map.find var env with | _ -> raise UndefinedSemantics

  | Neg e ->
    let v = evalExp e env
    Int (-1 * (getInt v)) 
     
  | Add (e1, e2) ->
    let val1 = getInt (evalExp e1 env)
    let val2 = getInt (evalExp e2 env)
    Int (val1 + val2)

  | Sub (e1, e2) ->
    let val1 = getInt (evalExp e1 env)
    let val2 = getInt (evalExp e2 env)
    Int (val1 - val2)

  | LessThan (e1, e2) ->
    let val1 = getInt (evalExp e1 env)
    let val2 = getInt (evalExp e2 env)
    if val1 < val2 then Bool true else Bool false

  | GreaterThan (e1, e2) ->
    let val1 = getInt (evalExp e1 env)
    let val2 = getInt (evalExp e2 env)
    if val1 > val2 then Bool true else Bool false

  | Equal (e1, e2) ->
    let val1 = evalExp e1 env
    let val2 = evalExp e2 env
    if isBool val1 && isBool val2 then Bool (val1 = val2) else
    if isInt val1 && isInt val2 then Bool (val1 = val2) else raise UndefinedSemantics

  | NotEq (e1, e2) ->
    let val1 = evalExp e1 env
    let val2 = evalExp e2 env
    if isBool val1 && isBool val2 then Bool (val1 <> val2) else
    if isInt val1 && isInt val2 then Bool (val1 <> val2) else raise UndefinedSemantics

  | IfThenElse (e1, e2, e3) ->
    let val1 = evalExp e1 env
    if getBool val1 then evalExp e2 env else evalExp e3 env
  
  | LetIn (var_name, e1, e2) ->
    let v1 = evalExp e1 env
    evalExp e2 (Map.add var_name v1 env)

  | LetFunIn (f, var_name, e1, e2) ->
    evalExp e2 (Map.add f (Func (var_name, e1, env)) env)

  | LetRecIn (f, var_name, e1, e2) ->
    evalExp e2 (Map.add f (RecFunc (f, var_name, e1, env)) env)

  | Fun (var_name, e1) -> Func (var_name, e1, env)

  | App (e1, e2) ->
    let func_name = evalExp e1 env
    let v_arg = evalExp e2 env

    match func_name with
    | Func (x, e_body, p) ->
      evalExp e_body (Map.add x v_arg p)

    | RecFunc (f, x, e_body, p) ->
      evalExp e_body (Map.add f (RecFunc (f, x, e_body, p)) (Map.add x v_arg p))

    | _ -> raise UndefinedSemantics

// Note: You may define more functions.

// The program starts execution with an empty environment. Do not fix this code.
let run (prog: Program) : Val =
  evalExp prog Map.empty
