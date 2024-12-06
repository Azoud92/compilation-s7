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
    let id = match Position.value v with HopixAST.Id s -> s in
    HopixTypes.type_error position
    (Printf.sprintf "The variable %s has already appeared in this pattern." id)
    else
      (Position.value v) :: vars (* Sinon on l'ajoute à vars pour ne pas qu'elle soit en double ensuite*)
  | PWildcard -> vars (* Le wildcard peut apparaître autant de fois qu'on veut donc on ne fait rien *)
  | PTypeAnnotation (pattern, _) -> check_pattern_linearity vars pattern (* On vérifie récursivement puisque on a un pattern dans l'annotation *)
  | PLiteral _ -> vars (* Pas une variable donc on ne fait rien *)
  | PTaggedValue (_, _, patterns) | PTuple patterns | PAnd patterns ->
    List.fold_left check_pattern_linearity vars patterns (* Comme les annotations ici c'est la liste de pattern qui nous intéresse donc on vérifie récursivement. On regroupe les 4 cas ensemble car le principe est le même *)
  | PRecord (fields, _) ->
    List.fold_left (fun acc (_, pattern) -> check_pattern_linearity acc pattern) vars fields (* Pareil ici on s'intéresse aux champs, on décompose chacun d'entre eux pour parcourir les pattern récursivement *)
  | POr patterns ->
    let vars = List.map (check_pattern_linearity vars) patterns in (* On commence déjà par vérifier récursivement chaque pattern et récupérer les variables associées *)
    let fst_pattern = List.hd vars in (* On prend le premier pattern pour regarder le reste par rapp. à lui *)
    if List.exists (fun branch_vars -> branch_vars <> fst_pattern) vars then (* Si un pattern contient des variables diff. du premier on fait une erreur *)
      HopixTypes.type_error position "Tous les patterns doivent avoir les mêmes variables"
    else
      fst_pattern

(** Type-checking code *)

let check_type_scheme :
      HopixTypes.typing_environment ->
      Position.t ->
      HopixAST.type_scheme ->
      HopixTypes.aty_scheme * HopixTypes.typing_environment
  = fun env pos (ForallTy (ts, ty)) ->
  let type_vars = List.map Position.value ts in
  let new_env = HopixTypes.bind_type_variables pos env type_vars in
  let aty = HopixTypes.internalize_ty new_env ty in
  HopixTypes.Scheme (type_vars, aty), new_env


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
  let _ = check_pattern_linearity [] pat in
    match p with
  | PVariable v ->
    let new_env = HopixTypes.bind_value (Position.value v) (HopixTypes.monomorphic_type_scheme expected) env in
    new_env
    
  | PTypeAnnotation _ | PLiteral _ | PTaggedValue _ | PRecord _ ->
    let (given, new_env) = synth_pattern env pat in
    let _ = check_equal_types pos ~expected ~given in
    new_env
  
  | PWildcard -> env

  | PTuple patterns ->
    let type_destr = HopixTypes.destruct_product_type pos expected in
    let new_env =
      List.fold_left2
        (fun env pattern type_destr ->
           check_pattern env pattern type_destr)
        env patterns type_destr
    in
    new_env

  | POr patterns | PAnd patterns ->
    List.fold_left
      (fun env pattern -> check_pattern env pattern expected)
      env patterns
  
  | _ -> failwith "Students! This is your job!"

and synth_pattern :
      HopixTypes.typing_environment ->
      HopixAST.pattern Position.located ->
      HopixTypes.aty * HopixTypes.typing_environment
  = fun env Position.{ value = p; position = pos; } ->
    let _ = check_pattern_linearity [] (Position.{ value = p; position = pos; }) in
    match p with
  | PTypeAnnotation (p, ty) ->
    let int_ty = HopixTypes.internalize_ty env ty in
    let new_env = check_pattern env p int_ty in
    (int_ty, new_env)

  | PLiteral pl ->
    (synth_literal (Position.value pl), env)

  | PTaggedValue (const, ty, p) ->
      let scheme =
        try
          HopixTypes.lookup_type_scheme_of_constructor pos (Position.value const) env
        with HopixTypes.Unbound (_, Constructor k) ->
          HopixTypes.type_error pos
            ("Unbound " ^ HopixTypes.string_of_binding (Constructor k) ^ ".")
      in
      let instance =
        match ty with
        | None -> HopixTypes.instantiate_type_scheme scheme []
        | Some types_lst ->
          HopixTypes.instantiate_type_scheme scheme (List.map (HopixTypes.internalize_ty env) types_lst) 
        in
        let (aty_lst, aty) = HopixTypes.destruct_function_type_maximally pos instance
      in
      let new_env =
        List.fold_left2
          (fun env pattern expected ->
            check_pattern env pattern expected)
          env p aty_lst
          in
      (aty, new_env)
        
  | PTuple ps ->
    let (taus, gamma_n) =
      List.fold_left
        (fun (taus, gamma) p ->
          let (tau, gamma') = synth_pattern gamma p in
          (taus @ [tau], gamma'))
        ([], env) ps
    in
    (ATyTuple taus, gamma_n)

  | POr patterns | PAnd patterns ->
    let (expected, _) = synth_pattern env (List.hd patterns) in
    let new_env =
      List.fold_left
        (fun env pattern -> check_pattern env pattern expected)
        env patterns
    in (expected, new_env)
    
    | _ -> failwith "Students! This is your job!"

let rec synth_expression :
      HopixTypes.typing_environment ->
      HopixAST.expression Position.located ->
      HopixTypes.aty
  = fun env Position.{ value = e; position = pos; } ->
  match e with
  | Literal l -> synth_literal (Position.value l)
  | Variable (x, tys) -> (
    try
      let scheme = HopixTypes.lookup_type_scheme_of_identifier pos (Position.value x) env in
      match tys with
      | None -> HopixTypes.instantiate_type_scheme scheme []
      | Some ty_args ->
        let arg_types = List.map (HopixTypes.internalize_ty env) ty_args in
        HopixTypes.instantiate_type_scheme scheme arg_types
    with
    | HopixTypes.Unbound (_, _) ->
      let Id s = Position.value x in
      HopixTypes.type_error pos (Printf.sprintf "Unbound identifier `%s'." s)
    )
  | Record (fields, _) ->
    let field_types = List.map (fun (_, expr) -> synth_expression env expr) fields in
    HopixTypes.hprod field_types
  | Field (record_expr, label, _) ->
    let record_ty = synth_expression env record_expr in
    let (_, _, labels) = HopixTypes.lookup_type_constructor_of_label pos (Position.value label) env in
    let (_, field_ty) =
      List.find
        (fun (lbl, _) -> lbl = Position.value label)
        (List.combine labels (HopixTypes.destruct_product_type pos record_ty))
      in field_ty
  | Tuple exprs ->
    let types = List.map (synth_expression env) exprs in
    HopixTypes.hprod types
  | Sequence exprs -> 
    List.iter (fun e -> let _ = synth_expression env e in ()) (List.rev (List.tl exprs));
    synth_expression env (List.hd (List.rev exprs))
  | Define (vdef, e) ->
    let new_env = check_value_definition env vdef in 
    synth_expression new_env e
  | Apply (f, arg) ->
    let f_ty = synth_expression env f in
    let arg_ty = synth_expression env arg in
    let (arg_ty_expected, ret_ty) = HopixTypes.destruct_function_type pos f_ty in
    check_equal_types pos ~expected:arg_ty_expected ~given:arg_ty;
    ret_ty
  | Ref e ->
    HopixTypes.href (synth_expression env e)
  | TypeAnnotation (e, ty) -> 
    let aty = HopixTypes.internalize_ty env ty in
    let aty' = synth_expression env e in
    check_equal_types pos ~expected:aty ~given:aty';
    aty
  | Tagged (c, tys, exprs) -> 
    let scheme = try HopixTypes.lookup_type_scheme_of_constructor pos (Position.value c) env
    with HopixTypes.Unbound (_, Constructor k) ->
      let KId s = k in
        HopixTypes.type_error pos
          (Printf.sprintf "Unbound constructor `%s'." s) in
    let instance = match tys with
      | None -> HopixTypes.instantiate_type_scheme scheme []
      | Some types_lst ->
        HopixTypes.instantiate_type_scheme scheme
          (List.map (HopixTypes.internalize_ty env) types_lst) in
    let (aty_lst, aty) = HopixTypes.destruct_function_type_maximally pos instance in
    List.iter2 (fun expr expected -> check_expression env expr expected) exprs aty_lst;
    aty

  | Read e ->
    let ref_ty = synth_expression env e in
    HopixTypes.destruct_reference_type pos ref_ty
  | Fun (FunctionDefinition (p, e)) ->
    let arg_ty, new_env = synth_pattern env p in
    HopixTypes.ATyArrow (arg_ty, synth_expression new_env e)
  | _ -> failwith "Impossible de synthétiser"


and check_expression :
      HopixTypes.typing_environment ->
      HopixAST.expression Position.located ->
      HopixTypes.aty ->
      unit
  = fun env (Position.{ value = e; position = pos; } as exp) expected ->
    match e with
    | Literal l ->
      let lit_ty = synth_literal (Position.value l) in
      check_equal_types pos ~expected ~given:lit_ty
      | Variable (x, tys) -> (
        try
          let scheme = HopixTypes.lookup_type_scheme_of_identifier pos (Position.value x) env in
          let aty = match tys with
            | None -> HopixTypes.instantiate_type_scheme scheme []
            | Some ty_args ->
              let arg_types = List.map (HopixTypes.internalize_ty env) ty_args in
              HopixTypes.instantiate_type_scheme scheme arg_types
          in
          check_equal_types pos ~expected ~given:aty
        with
        | HopixTypes.Unbound (_, _) ->
          let Id s = Position.value x in
          HopixTypes.type_error pos (Printf.sprintf "Unbound identifier `%s'." s)
      )    
    | Tuple exprs -> 
      let tuple_ty = synth_expression env { Position.value = Tuple exprs; position = pos } in
      check_equal_types pos ~expected ~given:tuple_ty
    | Sequence exprs -> 
      let seq_ty = synth_expression env { Position.value = Sequence exprs; position = pos } in
      check_equal_types pos ~expected ~given:seq_ty
    | IfThenElse (cond, t_branch, f_branch) ->
      check_expression env cond HopixTypes.hbool;
      check_expression env t_branch expected;
      check_expression env f_branch expected
    | Case (e, branches) ->
      let expected_ty = synth_expression env e in
      List.iter (fun ({ Position.value = Branch (p, b); position = pos }) ->
        let pattern_ty, extended_env = synth_pattern env p in
        check_equal_types pos ~expected:expected_ty ~given:pattern_ty;
        check_expression extended_env b expected
      ) branches
    | Apply (f, arg) ->
      let f_ty = synth_expression env f in
      let arg_ty, ret_ty = HopixTypes.destruct_function_type pos f_ty in
      check_expression env arg arg_ty;
      check_equal_types pos ~expected ~given:ret_ty
    | Fun (FunctionDefinition (p, e)) ->
      let arg_ty, extended_env = synth_pattern env p in
      let body_ty = synth_expression extended_env e in
      let func_ty = HopixTypes.ATyArrow (arg_ty, body_ty) in
      check_equal_types pos ~expected ~given:func_ty
    | Define (vdef, e) ->
      let new_env = check_value_definition env vdef in
      check_expression new_env e expected
    | Record (fields, _) ->
      let field_types = List.map (fun (_, e) -> synth_expression env e) fields in
      let record_ty = HopixTypes.hprod field_types in
      check_equal_types pos ~expected ~given:record_ty
    | Field (record_expr, label, _) ->
      let record_ty = synth_expression env record_expr in
      let field_scheme = HopixTypes.lookup_type_scheme_of_label pos (Position.value label) env in
      let field_ty = HopixTypes.instantiate_type_scheme field_scheme [] in
      check_equal_types pos ~expected:field_ty ~given:record_ty
    | Ref e ->
      let expr_ty = synth_expression env e in
      let ref_ty = HopixTypes.href expr_ty in
      check_equal_types pos ~expected ~given:ref_ty
    | Assign (e1, e2) ->
      let e1_ty = synth_expression env e1 in
      let e2_ty = synth_expression env e2 in
      let ref_ty = HopixTypes.destruct_reference_type pos e1_ty in
      check_equal_types pos ~expected:ref_ty ~given:e2_ty;
      check_equal_types pos ~expected ~given:HopixTypes.hunit
    | Tagged _ | TypeAnnotation _ | For _ | While _ | Read _ ->
      let given = synth_expression env exp in
      check_equal_types pos ~expected ~given

and check_value_definition :
      HopixTypes.typing_environment ->
      HopixAST.value_definition ->
      HopixTypes.typing_environment
  = fun env def ->
    match def with
    | SimpleValue (x, Some tys, e) ->
      let aty_scheme, new_env = Position.located_pos (check_type_scheme env) tys in
      let (HopixTypes.Scheme (_, aty)) = aty_scheme in
      check_expression new_env e aty;
      HopixTypes.bind_value (Position.value x) aty_scheme env
    | SimpleValue (x, None, e) ->
      let aty = synth_expression env e in
      let aty_scheme = HopixTypes.generalize_type env aty in
      HopixTypes.bind_value (Position.value x) aty_scheme env
    | RecFunctions functions ->
      (* On vérifie d'abord que les fonctions sont bien typées *)
      let maj_env_with_types (env, types) (f, tys, _) =
        match tys with
        | Some tys ->
          let aty_scheme, _ =
            Position.located_pos (check_type_scheme env) tys
          in
          (HopixTypes.bind_value (Position.value f) aty_scheme env, 
          (Position.value f, aty_scheme) :: types)
        | None ->
          HopixTypes.type_error Position.dummy
          "Toutes les fonctions récursives doivent être annotées."
      in
      let env_ret, func_types = List.fold_left maj_env_with_types (env, []) functions 
    in
      List.iter (fun (f, _, FunctionDefinition (p, e)) ->
        let (HopixTypes.Scheme (types_vars, aty)) = List.assoc (Position.value f) func_types in
        let arg_types, ret_type = HopixTypes.destruct_function_type Position.dummy aty in
        let new_env = HopixTypes.bind_type_variables Position.dummy env_ret types_vars in
        let new_env = check_pattern new_env p arg_types in
        check_expression new_env e ret_type) functions;
      env_ret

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