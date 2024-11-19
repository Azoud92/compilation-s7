(** This module implements a bidirectional type checker for Hopix. *)

open HopixAST

(** Error messages *)

let invalid_instantiation pos given expected =
  HopixTypes.type_error pos (
      Printf.sprintf
        "Invalid number of types in instantiation: \
         %d given while %d were expected." given expected
    )

let check_equal_types pos ~expected ~given =
  if expected <> given
  then
    HopixTypes.(type_error pos
                  Printf.(sprintf
                            "Type mismatch.\nExpected:\n  %s\nGiven:\n  %s"
                            (string_of_aty expected)
                            (string_of_aty given)))

(** Linearity-checking code for patterns *)

let rec check_pattern_linearity
        : identifier list -> pattern Position.located -> identifier list
  = fun vars Position.{ value; position; } ->
  match value with
  | PVariable v ->
    if List.mem (Position.value v) vars
    then (* Quand on a plus d'une variable identique (du genre on a x qui figure déjà dans vars) *)
      HopixTypes.type_error position
        "Erreur" (* TODO : faire les erreurs propres quand les tests marcheront *)
    else
      (Position.value v) :: vars (* Sinon on l'ajoute à vars pour ne pas qu'elle soit en double ensuite*)
  | PWildcard -> vars (* Le wildcard peut apparaître autant de fois qu'on veut donc on ne fait rien *)
  | PTypeAnnotation (pattern, _) -> check_pattern_linearity vars pattern (* On vérifie récursivement puisque on a un pattern dans l'annotation *)
  | PLiteral _ -> vars (* Pas une variable donc on ne fait rien *)
  | PTaggedValue (_, _, patterns) | PTuple patterns | POr patterns | PAnd patterns ->
    List.fold_left check_pattern_linearity vars patterns (* Comme les annotations ici c'est la liste de pattern qui nous intéresse donc on vérifie récursivement. On regroupe les 4 cas ensemble car le principe est le même *)
  | PRecord (fields, _) ->
    List.fold_left (fun acc (_, pattern) -> check_pattern_linearity acc pattern) vars fields (* Pareil ici on s'intéresse aux champs, on décompose chacun d'entre eux pour parcourir les pattern récursivement *)

(** Type-checking code *)

let check_type_scheme :
      HopixTypes.typing_environment ->
      Position.t ->
      HopixAST.type_scheme ->
      HopixTypes.aty_scheme * HopixTypes.typing_environment
  = fun env pos (ForallTy (ts, ty)) ->
  failwith "Students! This is your job!"

let synth_literal : HopixAST.literal -> HopixTypes.aty =
  fun l ->
  match l with
  | LInt _ -> HopixTypes.hint
  | LString _ -> HopixTypes.hstring
  | LChar _ -> HopixTypes.hchar

let rec check_pattern :
          HopixTypes.typing_environment ->
          HopixAST.pattern Position.located ->
          HopixTypes.aty ->
          HopixTypes.typing_environment
  = fun env Position.({ value = p; position = pos; } as pat) expected ->
  failwith "Students! This is your job!"

and synth_pattern :
      HopixTypes.typing_environment ->
      HopixAST.pattern Position.located ->
      HopixTypes.aty * HopixTypes.typing_environment
  = fun env Position.{ value = p; position = pos; } ->
  failwith "Students! This is your job!"

let rec synth_expression :
      HopixTypes.typing_environment ->
      HopixAST.expression Position.located ->
      HopixTypes.aty
  = fun env Position.{ value = e; position = pos; } ->
  failwith "Students! This is your job!"

and check_expression :
      HopixTypes.typing_environment ->
      HopixAST.expression Position.located ->
      HopixTypes.aty ->
      unit
  = fun env (Position.{ value = e; position = pos; } as exp) expected ->
  failwith "Students! This is your job!"

and check_value_definition :
      HopixTypes.typing_environment ->
      HopixAST.value_definition ->
      HopixTypes.typing_environment
  = fun env def ->
  failwith "Students! This is your job!"

let check_definition env = function
  | DefineValue vdef ->
     check_value_definition env vdef

  | DefineType (t, ts, tdef) ->
     let ts = List.map Position.value ts in
     HopixTypes.bind_type_definition (Position.value t) ts tdef env

  | DeclareExtern (x, tys) ->
     let tys, _ = Position.located_pos (check_type_scheme env) tys in
     HopixTypes.bind_value (Position.value x) tys env

let typecheck env program =
  List.fold_left
    (fun env d -> Position.located (check_definition env) d)
    env program

type typing_environment = HopixTypes.typing_environment

let initial_typing_environment = HopixTypes.initial_typing_environment

let print_typing_environment = HopixTypes.string_of_typing_environment
