module CMinus

open AST
open Types

let isInteger (k: Val) : bool =
  match k with
  | Int i -> true
  | _ -> false

let valToInt (t_val: Val) : int =
  match t_val with
  | Int i -> i
  | _ -> raise UndefinedSemantics

let isBoolean (b: Val) : bool =
  match b with
  | Bool b -> true
  | _ -> false

let valToBool (b: Val) : bool =
  match b with
  | Bool b -> b
  | _ -> raise UndefinedSemantics

// Evaluate expression into a value, under the given memory.
let rec evalExp (exp: Exp) (mem: Mem) : Val =
  match exp with
  | Num i -> Int i
  | True -> Bool true
  | False -> Bool false
  | Var s -> if Map.containsKey s mem then Map.find s mem else raise UndefinedSemantics

  | Add (a, b)-> 
    let i = evalExp a mem 
    let j = evalExp b mem
    if (isInteger i && isInteger j) then Int ((valToInt i) + (valToInt j))
    else raise UndefinedSemantics

  | Sub (a, b) ->
    let i = evalExp a mem 
    let j = evalExp b mem
    if (isInteger i && isInteger j) then Int ((valToInt i) - (valToInt j))
    else raise UndefinedSemantics

  | LessThan (a, b) ->
    let i = evalExp a mem
    let j = evalExp b mem
    if (isBoolean i && isBoolean j) then Bool (valToBool i < valToBool j) else
    if (isInteger i && isInteger j) then Bool (valToInt i < valToInt j) else raise UndefinedSemantics

  | GreaterThan (a, b) ->
    let i = evalExp a mem
    let j = evalExp b mem
    if (isBoolean i && isBoolean j) then Bool (valToBool i > valToBool j) else
    if (isInteger i && isInteger j) then Bool (valToInt i > valToInt j) else raise UndefinedSemantics

  | Equal (a, b) ->
    let i = evalExp a mem
    let j = evalExp b mem
    if (isBoolean i && isBoolean j) then Bool (valToBool i = valToBool j) else
    if (isInteger i && isInteger j) then Bool (valToInt i = valToInt j) else raise UndefinedSemantics

  | NotEq (a, b) ->
    let i = evalExp a mem
    let j = evalExp b mem
    if (isBoolean i && isBoolean j) then Bool (valToBool i <> valToBool j) else
    if (isInteger i && isInteger j) then Bool (valToInt i <> valToInt j) else raise UndefinedSemantics

// Note: You may define more functions.

// Execute a statement and return the updated memory.
let rec exec (stmt: Stmt) (mem: Mem) : Mem =
  match stmt with
  | NOP -> mem // NOP does not change the memory.

  | Assign ((t_var : string), (t_val : Exp)) -> Map.add (VarName (t_var)) (evalExp t_val mem) mem

  | Seq ((t_st1 : Stmt), (t_st2 : Stmt)) -> exec t_st2 (exec t_st1 mem)

  | If ((t_e : Exp), (t_st1 : Stmt), (t_st2 : Stmt)) -> if valToBool (evalExp t_e mem) then exec t_st1 mem else exec t_st2 mem
  
  | While ((t_e : Exp), (t_st : Stmt)) -> if valToBool(evalExp t_e mem) then exec (While (t_e, t_st)) (exec t_st mem) else mem 

// The program starts execution with an empty memory. Do NOT fix this function.
let run (prog: Program) : Mem =
  exec prog Map.empty
