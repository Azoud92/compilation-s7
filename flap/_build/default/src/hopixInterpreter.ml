# 1 "src/hopix/hopixInterpreter.ml"
open Position
open Error
open HopixAST

(** [error pos msg] reports execution error messages. *)
let error positions msg =
  errorN "execution" positions msg

(** Every expression of Hopix evaluates into a [value].

   The [value] type is not defined here. Instead, it will be defined
   by instantiation of following ['e gvalue] with ['e = environment].
   Why? The value type and the environment type are mutually recursive
   and since we do not want to define them simultaneously, this
   parameterization is a way to describe how the value type will use
   the environment type without an actual definition of this type.

*)
type 'e gvalue =
  | VInt       of Mint.t
  | VChar      of char
  | VString    of string
  | VUnit
  | VTagged    of constructor * 'e gvalue list
  | VTuple     of 'e gvalue list
  | VRecord    of (label * 'e gvalue) list
  | VLocation  of Memory.location
  | VClosure   of 'e * pattern located * expression located
  | VPrimitive of string * ('e gvalue Memory.t -> 'e gvalue -> 'e gvalue)

(** Two values for booleans. *)
let ptrue  = VTagged (KId "True", [])
let pfalse = VTagged (KId "False", [])

(**
    We often need to check that a value has a specific shape.
    To that end, we introduce the following coercions. A
    coercion of type [('a, 'e)] coercion tries to convert an
    Hopix value into a OCaml value of type ['a]. If this conversion
    fails, it returns [None].
*)

type ('a, 'e) coercion = 'e gvalue -> 'a option
let fail = None
let ret x = Some x
let value_as_int      = function VInt x -> ret x | _ -> fail
let value_as_char     = function VChar c -> ret c | _ -> fail
let value_as_string   = function VString s -> ret s | _ -> fail
let value_as_tagged   = function VTagged (k, vs) -> ret (k, vs) | _ -> fail
let value_as_record   = function VRecord fs -> ret fs | _ -> fail
let value_as_location = function VLocation l -> ret l | _ -> fail
let value_as_closure  = function VClosure (e, p, b) -> ret (e, p, b) | _ -> fail
let value_as_primitive = function VPrimitive (p, f) -> ret (p, f) | _ -> fail
let value_as_bool = function
  | VTagged (KId "True", []) -> true
  | VTagged (KId "False", []) -> false
  | _ -> assert false

(**
   It is also very common to have to inject an OCaml value into
   the types of Hopix values. That is the purpose of a wrapper.
 *)
type ('a, 'e) wrapper = 'a -> 'e gvalue
let int_as_value x  = VInt x
let bool_as_value b = if b then ptrue else pfalse

(**

  The flap toplevel needs to print the result of evaluations. This is
   especially useful for debugging and testing purpose. Do not modify
   the code of this function since it is used by the testsuite.

*)
let print_value m v =
  (** To avoid to print large (or infinite) values, we stop at depth 5. *)
  let max_depth = 5 in

  let rec print_value d v =
    if d >= max_depth then "..." else
      match v with
        | VInt x ->
          Mint.to_string x
        | VChar c ->
          "'" ^ Char.escaped c ^ "'"
        | VString s ->
          "\"" ^ String.escaped s ^ "\""
        | VUnit ->
          "()"
        | VLocation a ->
          print_array_value d (Memory.dereference m a)
        | VTagged (KId k, []) ->
          k
        | VTagged (KId k, vs) ->
          k ^ print_tuple d vs
        | VTuple (vs) ->
           print_tuple d vs
        | VRecord fs ->
           "{"
           ^ String.concat ", " (
                 List.map (fun (LId f, v) -> f ^ " = " ^ print_value (d + 1) v
           ) fs) ^ "}"
        | VClosure _ ->
          "<fun>"
        | VPrimitive (s, _) ->
          Printf.sprintf "<primitive: %s>" s
    and print_tuple d vs =
      "(" ^ String.concat ", " (List.map (print_value (d + 1)) vs) ^ ")"
    and print_array_value d block =
      let r = Memory.read block in
      let n = Mint.to_int (Memory.size block) in
      "[ " ^ String.concat ", " (
                 List.(map (fun i -> print_value (d + 1) (r (Mint.of_int i)))
                         (ExtStd.List.range 0 (n - 1))
               )) ^ " ]"
  in
  print_value 0 v

let print_values m vs =
  String.concat "; " (List.map (print_value m) vs)

module Environment : sig
  (** Evaluation environments map identifiers to values. *)
  type t

  (** The empty environment. *)
  val empty : t

  (** [bind env x v] extends [env] with a binding from [x] to [v]. *)
  val bind    : t -> identifier -> t gvalue -> t

  (** [update pos x env v] modifies the binding of [x] in [env] so
      that [x ↦ v] ∈ [env]. *)
  val update  : Position.t -> identifier -> t -> t gvalue -> unit

  (** [lookup pos x env] returns [v] such that [x ↦ v] ∈ env. *)
  val lookup  : Position.t -> identifier -> t -> t gvalue

  (** [UnboundIdentifier (x, pos)] is raised when [update] or
      [lookup] assume that there is a binding for [x] in [env],
      where there is no such binding. *)
  exception UnboundIdentifier of identifier * Position.t

  (** [last env] returns the latest binding in [env] if it exists. *)
  val last    : t -> (identifier * t gvalue * t) option

  (** [print env] returns a human readable representation of [env]. *)
  val print   : t gvalue Memory.t -> t -> string
end = struct

  type t =
    | EEmpty
    | EBind of identifier * t gvalue ref * t

  let empty = EEmpty

  let bind e x v =
    EBind (x, ref v, e)

  exception UnboundIdentifier of identifier * Position.t

  let lookup' pos x =
    let rec aux = function
      | EEmpty -> raise (UnboundIdentifier (x, pos))
      | EBind (y, v, e) ->
        if x = y then v else aux e
    in
    aux

  let lookup pos x e = !(lookup' pos x e)

  let update pos x e v =
    lookup' pos x e := v

  let last = function
    | EBind (x, v, e) -> Some (x, !v, e)
    | EEmpty -> None

  let print_binding m (Id x, v) =
    x ^ " = " ^ print_value m !v

  let print m e =
    let b = Buffer.create 13 in
    let push x v = Buffer.add_string b (print_binding m (x, v)) in
    let rec aux = function
      | EEmpty -> Buffer.contents b
      | EBind (x, v, EEmpty) -> push x v; aux EEmpty
      | EBind (x, v, e) -> push x v; Buffer.add_string b "\n"; aux e
    in
    aux e

end

(**
    We have everything we need now to define [value] as an instantiation
    of ['e gvalue] with ['e = Environment.t], as promised.
*)
type value = Environment.t gvalue

(**
   The following higher-order function lifts a function [f] of type
   ['a -> 'b] as a [name]d Hopix primitive function, that is, an
   OCaml function of type [value -> value].
*)
let primitive name ?(error = fun () -> assert false) coercion wrapper f
: value
= VPrimitive (name, fun x ->
    match coercion x with
      | None -> error ()
      | Some x -> wrapper (f x)
  )

type runtime = {
  memory      : value Memory.t;
  environment : Environment.t;
}

type observable = {
  new_memory      : value Memory.t;
  new_environment : Environment.t;
}

(** [primitives] is an environment that contains the implementation
    of all primitives (+, <, ...). *)
let primitives =
  let intbin name out op =
    let error m v =
      Printf.eprintf
        "Invalid arguments for `%s': %s\n"
        name (print_value m v);
      assert false (* By typing. *)
    in
    VPrimitive (name, fun m -> function
      | VInt x ->
         VPrimitive (name, fun m -> function
         | VInt y -> out (op x y)
         | v -> error m v)
      | v -> error m v)
  in
  let bind_all what l x =
    List.fold_left (fun env (x, v) -> Environment.bind env (Id x) (what x v))
      x l
  in
  (* Define arithmetic binary operators. *)
  let binarith name =
    intbin name (fun x -> VInt x) in
  let binarithops = Mint.(
    [ ("`+`", add); ("`-`", sub); ("`*`", mul); ("`/`", div) ]
  ) in
  (* Define arithmetic comparison operators. *)
  let cmparith name = intbin name bool_as_value in
  let cmparithops =
    [ ("`=?`", ( = ));
      ("`<?`", ( < ));
      ("`>?`", ( > ));
      ("`>=?`", ( >= ));
      ("`<=?`", ( <= )) ]
  in
  let boolbin name out op =
    VPrimitive (name, fun _ x -> VPrimitive (name, fun _ y ->
        out (op (value_as_bool x) (value_as_bool y))))
  in
  let boolarith name = boolbin name (fun x -> if x then ptrue else pfalse) in
  let boolarithops =
    [ ("`||`", ( || )); ("`&&`", ( && )) ]
  in
  let generic_printer =
    VPrimitive ("print", fun m v ->
      output_string stdout (print_value m v);
      flush stdout;
      VUnit
    )
  in
  let print s =
    output_string stdout s;
    flush stdout;
    VUnit
  in
  let print_int =
    VPrimitive  ("print_int", fun _ -> function
      | VInt x -> print (Mint.to_string x)
      | _ -> assert false (* By typing. *)
    )
  in
  let print_string =
    VPrimitive  ("print_string", fun _ -> function
      | VString x -> print x
      | _ -> assert false (* By typing. *)
    )
  in
  let bind' x w env = Environment.bind env (Id x) w in
  Environment.empty
  |> bind_all binarith binarithops
  |> bind_all cmparith cmparithops
  |> bind_all boolarith boolarithops
  |> bind' "print"        generic_printer
  |> bind' "print_int"    print_int
  |> bind' "print_string" print_string
  |> bind' "true"         ptrue
  |> bind' "false"        pfalse
  |> bind' "nothing"      VUnit

let initial_runtime () = {
  memory      = Memory.create (640 * 1024 (* should be enough. -- B.Gates *));
  environment = primitives;
}

type mem = value Memory.t
type 'a stateful = mem -> 'a * mem
let return : 'a -> 'a stateful = fun v m -> v, m
let ( >>= ) xm f m = let x, m = xm m in f x m
let ( let+ ) = ( >>= )

let rec evaluate runtime ast =
  try
    let runtime' = List.fold_left definition runtime ast in
    (runtime', extract_observable runtime runtime')
  with Environment.UnboundIdentifier (Id x, pos) ->
    Error.error "interpretation" pos (Printf.sprintf "`%s' is unbound." x)

(** [definition pos runtime d] evaluates the new definition [d]
    into a new runtime [runtime']. In the specification, this
    is the judgment:

                        E, M ⊢ dv ⇒ E', M'

*)
and definition runtime d =
  match Position.value d with
  | DefineValue val_def ->
    let (new_env, new_mem) = define_value (Position.dummy) runtime.environment runtime.memory val_def in
    { environment = new_env; memory = new_mem }
  | _ -> runtime    

and expression' environment memory e =
  expression (position e) environment memory (value e)

  (** [expression pos runtime e] evaluates into a value [v] if

                          E, M ⊢ e ⇓ v, M'

   and E = [runtime.environment], M = [runtime.memory].
*)
and expression pos environment memory = function
  | Literal l ->
      (match Position.value l with (* Position.value sinon on a des problèmes comme c'est located, on veut accéder à la valeur direct *)
        | LInt n -> return (VInt n)
        | LChar c -> return (VChar c)
        | LString s -> return (VString s)
      )

  | Variable (id, _) ->
      let id = Position.value id in
      return (Environment.lookup pos id environment)

  | Tagged (constr, _, expr_lst) ->
    let constr = Position.value constr in
    let+ values = tagged_value pos environment memory (List.map Position.value expr_lst) in
    return (VTagged (constr, values))

  | Tuple expr_lst ->
    let+ values = tuple_value pos environment memory (List.map Position.value expr_lst) in
    return (VTuple values)

  | Record (enreg, _) ->
    let+ values = record_value pos environment memory enreg in
    return (VRecord values)

  | Field (expr, label, _) ->
    let+ v = expression pos environment memory (Position.value expr) in
    let label = Position.value label in
    field_value v label

  | Sequence exprs ->
    seq_value pos environment memory (List.map Position.value exprs)

  | Define (val_def, expr) ->
    let (new_env, new_mem) = define_value pos environment memory val_def in
    expression pos new_env new_mem (Position.value expr)
  
  | Fun (FunctionDefinition (pattern, expr)) ->
    return (VClosure (environment, pattern, expr))

  | Apply (expr1, expr2) ->
    let+ val1 = expression pos environment memory (Position.value expr1) in
    let+ val2 = expression pos environment memory (Position.value expr2) in
    apply_value pos memory val1 val2

  | Ref expr ->
    let+ v = expression pos environment memory (Position.value expr) in
    let a = Memory.allocate memory Mint.one v in (* On alloue un bloc de taille 1 initialisé avec v *)
    return (VLocation a)

  | Read expr ->
    let+ v = expression pos environment memory (Position.value expr) in
    read_value v

  | Assign (expr1, expr2) ->
    let+ v1 = expression pos environment memory (Position.value expr1) in
    let+ v2 = expression pos environment memory (Position.value expr2) in
    asgn_values v1 v2

  | Case (expr, branches) ->
    let+ value = expression pos environment memory (Position.value expr) in
    case_value pos environment memory value branches

  | IfThenElse (expr1, expr2, expr3) ->
    let+ v1 = expression pos environment memory (Position.value expr1) in
    if_value pos environment memory v1 expr2 expr3

  | While (expr_condition, expr2) ->
    while_value pos environment memory expr_condition expr2

  (* TODO : les do-while *)

  | For (x, expr1, expr2, expr3) -> (* Les boucles For avec x la variable, expr1 l'initialisation, expr2 la condition d'itération, expr3 ce qu'on fait *)
    let+ v1 = expression pos environment memory (Position.value expr1) in (* On évalue l'initialisation *)
    let+ v2 = expression pos environment memory (Position.value expr2) in (* On évalue la condition d'itération *)
    for_value pos environment memory x v1 v2 expr3 (* On évalue la boucle; expr3 car ce qu'on fait peut ne pas être évalué / l'être plusieurs fois *)

  | _ -> failwith "ill-typed"


and case_value pos environment memory value = function
  | [] -> failwith "Erreur : Le pattern matché n'existe pas"
  | branch_located :: branches ->
    let Branch (pattern, expr) = Position.value branch_located in
      match match_pattern pos environment value (Position.value pattern) with
      | None -> case_value pos environment memory value branches
      | Some env -> expression pos env memory (Position.value expr)

and match_pattern pos environment value = function
  | PWildcard -> Some environment
  | PVariable id -> Some (Environment.bind environment (Position.value id) value)
  | PTypeAnnotation (p, _) -> match_pattern pos environment value (Position.value p)
  | PLiteral l -> 
    (match value, Position.value l with
      | VInt n1, LInt n2 when n1 = n2 -> Some environment
      | VChar c1, LChar c2 when c1 = c2 -> Some environment
      | VString s1, LString s2 when s1 = s2 -> Some environment
      | _ -> None)
  | PTuple patterns -> 
    (match value with
      | VTuple values when List.length values = List.length patterns -> 
        fold_patterns pos environment values patterns
      | _ -> None)
  | PTaggedValue (constr, _, patterns) -> 
    (match value with
      | VTagged (tag, values) when tag = Position.value constr && List.length values = List.length patterns -> 
        fold_patterns pos environment values patterns
      | _ -> None)
  | PRecord (fields, _) ->
    (match value with
      | VRecord record ->
        List.fold_left (fun acc (label, pattern) ->
          match acc, List.assoc_opt (Position.value label) record with
            | None, _ | _, None -> None
            | Some env, Some v -> match_pattern pos env v (Position.value pattern)
          ) (Some environment) fields
      | _ -> None)
  | POr patterns -> 
    List.fold_left (fun acc p ->
      match acc with
        | Some _ -> acc
        | None -> match_pattern pos environment value (Position.value p)
      ) None patterns
  | PAnd patterns -> 
    List.fold_left (fun acc p ->
      match acc with
        | None -> None
        | Some env -> match_pattern pos env value (Position.value p)
      ) (Some environment) patterns

and fold_patterns pos environment values patterns = (* Fonction auxiliaire pour eviter la répétition dans PTuple et PTaggedValue *)
  List.fold_left2 (fun acc v p ->
    match acc with
    | None -> None
    | Some env -> match_pattern pos env v (Position.value p)
  ) (Some environment) values patterns

and apply_value pos memory v1 v2 =
  match v1 with
  | VPrimitive (_, f) -> return (f memory v2)
  | VClosure (env, pattern, expr) -> 
    let new_env = bind_pattern pos env v2 (Position.value pattern) in
    expression pos new_env memory (Position.value expr)
  | _ -> failwith "ill-typed"

and bind_pattern pos environment v = function
(* A verifier/completer*)
  | PWildcard -> environment
  | PVariable id -> Environment.bind environment (Position.value id) v
  | PTypeAnnotation (p, _) -> bind_pattern pos environment v (Position.value p)
  | PTuple patterns -> 
    let vs = match v with 
      | VTuple vs -> vs
      | _ -> failwith "ill-typed" in
    List.fold_left2 (fun env v p -> bind_pattern pos env v (Position.value p)) environment vs patterns
  | _ -> failwith "ill-typed"

and define_value pos environment memory = function
  | SimpleValue (id, _, expr) ->
      let v, new_mem = expression pos environment memory (Position.value expr) memory in
      let new_env = Environment.bind environment (Position.value id) v in
      (new_env, new_mem)
  | RecFunctions defs ->
    let closures = List.map (fun (id, _, _) -> (Position.value id, ref VUnit)) defs in
    let temp_env = List.fold_left (fun env (id, closure_ref) -> Environment.bind env id !closure_ref) environment closures in
    List.iter2 (fun (_, _, FunctionDefinition (pattern, expr)) (_, closure_ref) ->
      closure_ref := VClosure (temp_env, pattern, expr)
    ) defs closures;
    let new_env = List.fold_left (fun env (id, closure_ref) -> Environment.bind env id !closure_ref) environment closures in
    (new_env, memory)

and tagged_value pos environment memory = function (* Les constructeurs *)
  | [] -> return []
  | expr :: exprs ->
    let+ v = expression pos environment memory expr in (* On évalue la valeur courante *)
    let+ vs = tagged_value pos environment memory exprs in (* Puis le reste du constructeur *)
    return (v :: vs) (* On retourne la valeur courante évaluée et le reste du constructeur évalué lui aussi *)

and tuple_value pos environment memory = function (* Les tuples *)
  | [] -> return []
  | expr :: exprs ->
    let+ v = expression pos environment memory expr in (* On évalue la valeur courante *)
    let+ vs = tuple_value pos environment memory exprs in (* Puis le reste du tuple *)
    return (v :: vs) (* On retourne la valeur courante évaluée et le reste du tuple évalué lui aussi *)

and record_value pos environment memory = function (* Les enregistrements *)
  | [] -> return []
  | (label, expr) :: enreg ->
    let+ v = expression pos environment memory (Position.value expr) in (* On évalue l'expression courante de l'enregistrement *)
    let+ vs = record_value pos environment memory enreg in (* Le reste de l'enregistrement *)
    return ((Position.value label, v) :: vs) (* et on retourne le champ courant évalué avec le reste de l'enregistrement *)

and field_value v label = (* Les champs *)
  match v with
  | VRecord enreg ->
    (match List.assoc_opt label enreg with (* On cherche le champ dans l'enregistrement *)
      | Some v -> return v
      | None -> failwith "Erreur : le champ n'existe pas"
    )
  | _ -> failwith "ill-typed"

and seq_value pos environment memory = function (* Les séquences *)
| [] -> return VUnit (* Pas d'expression donc Unit *)
| [expr] -> expression pos environment memory expr (* Une seule expression donc on l'évalue *)
| expr :: exprs -> (* Liste non vide d'expressions *)
    let+ v = expression pos environment memory expr in (* Déjà on évalue l'expression courante *)
    match v with 
    | VUnit -> seq_value pos environment memory exprs (* Si le résultat c'est unit c'est bon donc on continue avec les suivantes *)
    | _ -> failwith "ill-typed"

and read_value v = (* Les déréférencements *)
  match v with
  | VLocation a -> (* v contient un bloc de mémoire *)
    fun m ->
      let block = Memory.dereference m a in (* On récupère le bloc de mémoire lié à v *)
      Memory.read block Mint.zero, m (* On retourne la valeur de v et la mémoire inchangée *)
  | _ -> failwith "ill-typed"

and asgn_values v1 v2 = (* Les assignations *)
  match v1 with
  | VLocation a -> (* v1 contient un bloc de mémoire *)
    fun m ->
      let block = Memory.dereference m a in (* On récupère le bloc de mémoire lié à v1 *)
      Memory.write block Mint.zero v2; (* On remplace la valeur de v1 par v2 *)
      VUnit, m (* On retourne VUnit et la mémoire mise à jour *)
  | _ -> failwith "ill-typed"

and if_value pos environment memory v1 expr2 expr3 = (* Les If Then Else *)
  match value_as_bool v1 with
  | true -> expression pos environment memory (Position.value expr2) (* Si v1 est True on va dans le Then *)
  | false -> expression pos environment memory (Position.value expr3) (* Sinon dans le Else *)

and while_value pos environment memory expr_condition expr2 = (* les While *)
  let (v1, new_mem) = expression pos environment memory (Position.value expr_condition) memory in (* On évalue la condition pour savoir si on est tjs dans la boucle *)
  match value_as_bool v1 with
  | true ->
    let+ _ = expression pos environment new_mem (Position.value expr2) in (* On exécute le corps de la boucle *)
    while_value pos environment new_mem expr_condition expr2 (* On réitère *)
  | false -> return VUnit (* Si la condition est fausse on sort de la boucle donc on renvoie unit *)

and for_value pos environment memory x v1 v2 expr3 = (* Les boucles For *)
  match v1, v2 with
  | VInt n1, VInt n2 -> (* On a bien deux nombres entiers pour l'init. et la condition *)
    if n1 > n2 then return VUnit (* Finde boucle donc on s'arrête en renvoyant unit *)
    else
      let env = Environment.bind environment (Position.value x) v1 in (* On fait pointer x vers n1 dans l'environnement comme demandé dans le sujet *)
      let+ _ = expression pos env memory (Position.value expr3) in (* On exécute le corps de la boucle *)
      let n1 = Int64.add n1 1L in (* Obligé de faire comme ça pour incrémenter sinon on a une erreur comme c'est des Int64 on peut pas faire n1 + 1 *)
      let v1 = VInt n1 in (* On maj l'initialisation *)
      for_value pos env memory x v1 v2 expr3 (* On réitère *)
  | _ -> failwith "ill-typed"

(** This function returns the difference between two runtimes. *)
and extract_observable runtime runtime' =
  let rec substract new_environment env env' =
    if env == env' then new_environment
    else
      match Environment.last env' with
        | None -> assert false (* Absurd. *)
        | Some (x, v, env') ->
          let new_environment = Environment.bind new_environment x v in
          substract new_environment env env'
  in
  {
    new_environment =
      substract Environment.empty runtime.environment runtime'.environment;
    new_memory =
      runtime'.memory
  }

(** This function displays a difference between two runtimes. *)
let print_observable (_ : runtime) observation =
  Environment.print observation.new_memory observation.new_environment
