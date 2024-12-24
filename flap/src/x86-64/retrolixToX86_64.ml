(** This module implements a compiler from Retrolix to X86-64 *)

(** In more details, this module performs the following tasks:
   - turning accesses to local variables and function parameters into stack
     loads and stores ;
   - generating initialization code and reserving space in the .data section for
     global variables ;
   - reserving space in the .data section for literal strings.
 *)

(* TODO tail recursion *)

let error ?(pos = Position.dummy) msg =
  Error.error "compilation" pos msg

(** As in any module that implements {!Compilers.Compiler}, the source
    language and the target language must be specified. *)
module Source = Retrolix
module Target = X86_64
module S = Source.AST
module T = Target.AST

module Str = struct type t = string let compare = Stdlib.compare end
module StrMap = Map.Make(Str)
module StrSet = Set.Make(Str)

(** {2 Low-level helpers} *)

let scratchr = X86_64_Architecture.scratch_register

let scratch = `Reg scratchr
let rsp = `Reg X86_64_Architecture.RSP
let rbp = `Reg X86_64_Architecture.RBP
let rdi = `Reg X86_64_Architecture.RDI

(** [align n b] returns the smallest multiple of [b] larger than [n]. *)
let align n b =
  let m = n mod b in
  if m = 0 then n else n + b - m

(** {2 Label mangling and generation} *)

let hash x = string_of_int (Hashtbl.hash x)

let label_for_string_id id =
  ".S_" ^ string_of_int id

let label_of_retrolix_label (s : string) =
  s

let label_of_function_identifier (S.FId s) =
  label_of_retrolix_label s

let data_label_of_global (S.Id s) =
  label_of_retrolix_label s

let init_label_of_global (xs : S.identifier list) =
  ".I_" ^ hash xs

let label_of_internal_label_id (id : T.label) =
  ".X_" ^ id

let fresh_label : unit -> T.label =
  let r = ref 0 in
  fun () -> incr r; label_of_internal_label_id (string_of_int !r)

let fresh_string_label : unit -> string =
  let r = ref 0 in
  fun () -> let n = !r in incr r; label_for_string_id n

(** {2 Environments} *)

type environment =
  {
    externals : S.FIdSet.t;
    (** All the external functions declared in the retrolix program. *)
    globals : S.IdSet.t;
    (** All the global variables found in the Retrolix program, each with a
        unique integer. *)
    data_lines : T.line list;
    (** All the lines to be added to the .data section of the complete file. *)
  }

let make_environment ~externals ~globals () =
  let open T in

  let data_lines =
    S.IdSet.fold
      (fun ((S.Id id_s) as id) lines ->
        Label (data_label_of_global id)
        :: Instruction (Comment id_s)
        :: Directive (Quad [Lit Mint.zero])
        :: lines
      )
      globals
      []
  in

  let data_lines =
    S.FIdSet.fold
      (fun (S.FId f) lines -> Directive (Extern f) :: lines)
      externals
      data_lines
  in

  {
    externals;
    globals;
    data_lines;
  }

let is_external env (f : S.rvalue) =
  match f with
  | `Immediate (S.LFun f) ->
     S.FIdSet.mem f env.externals
  | _ ->
     false

let is_global env f =
  S.IdSet.mem f env.globals

let register_string s env =
  let open T in
  let l = fresh_string_label () in
  l,
  { env with data_lines = Label l :: Directive (String s) :: env.data_lines; }

(* The following function is here to please Flap's architecture. *)
let initial_environment () =
  make_environment ~externals:S.FIdSet.empty ~globals:S.IdSet.empty ()

let register_globals global_set env =
  let open T in
  let globals, data_lines =
    S.IdSet.fold
      (fun ((S.Id id_s) as id) (globals, lines) ->
        S.IdSet.add id globals,
        Label (data_label_of_global id)
        :: Instruction (Comment id_s)
        :: Directive (Quad [Lit Mint.zero])
        :: lines
      )
      global_set
      (S.IdSet.empty, env.data_lines)
  in
  { env with globals; data_lines; }

(** {2 Abstract instruction selectors and calling conventions} *)

module type InstructionSelector =
  sig
    (** [mov ~dst ~src] generates the x86-64 assembly listing to copy [src] into
        [dst]. *)
    val mov : dst:T.dst -> src:T.src -> T.line list

    (** [add ~dst ~srcl ~srcr] generates the x86-64 assembly listing to store
        [srcl + srcr] into [dst]. *)
    val add : dst:T.dst -> srcl:T.src -> srcr:T.src -> T.line list

    (** [sub ~dst ~srcl ~srcr] generates the x86-64 assembly listing to store
        [srcl - srcr] into [dst]. *)
    val sub : dst:T.dst -> srcl:T.src -> srcr:T.src -> T.line list

    (** [mul ~dst ~srcl ~srcr] generates the x86-64 assembly listing to store
        [srcl * srcr] into [dst]. *)
    val mul : dst:T.dst -> srcl:T.src -> srcr:T.src -> T.line list

    (** [div ~dst ~srcl ~srcr] generates the x86-64 assembly listing to store
        [srcl / srcr] into [dst]. *)
    val div : dst:T.dst -> srcl:T.src -> srcr:T.src -> T.line list

    (** [andl ~dst ~srcl ~srcr] generates the x86-64 assembly listing to store
        [srcl & srcr] into [dst]. *)
    val andl : dst:T.dst -> srcl:T.src -> srcr:T.src -> T.line list

    (** [orl ~dst ~srcl ~srcr] generates the x86-64 assembly listing to store
        [srcl | srcr] into [dst]. *)
    val orl : dst:T.dst -> srcl:T.src -> srcr:T.src -> T.line list

    (** [conditional_jump ~cc ~srcl ~srcr ~ll ~lr] generates the x86-64 assembly
        listing to test whether [srcl, srcr] satisfies the relation described by
        [cc] and jump to [ll] if they do or to [lr] when they do not. *)
    val conditional_jump :
      cc:T.condcode ->
      srcl:T.src -> srcr:T.src ->
      ll:T.label -> lr:T.label ->
      T.line list

    (** [switch ~default ~discriminant ~cases ()] generates the x86-64 assembly
       listing to jump to [cases.(discriminant)], or to the (optional) [default]
       label when discriminant is larger than [Array.length cases].

       The behavior of the program is undefined if [discriminant < 0], or if
       [discriminant >= Array.length cases] and no [default] has been given. *)
    val switch :
      ?default:T.label ->
      discriminant:T.src ->
      cases:T.label array ->
      unit ->
      T.line list
  end

module type FrameManager =
  sig
    (** The abstract data structure holding the information necessary to
        implement the calling convention. *)
    type frame_descriptor

    (** Generate a frame descriptor for the function with parameter [params] and
        locals [locals]. *)
    val frame_descriptor :
      params:S.identifier list ->
      locals:S.identifier list ->
      frame_descriptor

    (** [location_of fd v] computes the address of [v] according to the frame
        descriptor [fd]. Note that [v] might be a local variable, a function
        parameter, or a global variable. *)
    val location_of : frame_descriptor -> S.identifier -> T.address

    (** [function_prologue fd] generates the x86-64 assembly listing to setup
        a stack frame according to the frame descriptor [fd]. *)
    val function_prologue : frame_descriptor -> T.line list

    (** [function_epilogue fd] generates the x86-64 assembly listing to setup a
        stack frame according to the frame descriptor [fd]. *)
    val function_epilogue : frame_descriptor -> T.line list

    (** [call fd ~kind ~f ~args] generates the x86-64 assembly listing to setup
        a call to the function at [f], with arguments [args], with [kind]
        specifying whether this should be a normal or tail call.  *)
    val call :
      frame_descriptor ->
      kind:[ `Normal | `Tail ] ->
      f:T.src ->
      args:T.src list ->
      T.line list
  end

(** {2 Code generator} *)

(** This module implements an x86-64 code generator for Retrolix using the
    provided [InstructionSelector] and [FrameManager].  *)
module Codegen(IS : InstructionSelector)(FM : FrameManager) =
  struct
    let translate_label (S.Label l) =
      label_of_retrolix_label l

    let translate_variable fd v =
      `Addr (FM.location_of fd v)

    let translate_literal lit env =
      match lit with
      | S.LInt i ->
         T.Lit i, env

      | S.LFun f ->
         T.Lab (label_of_function_identifier f), env

      | S.LChar c ->
         T.Lit (Mint.of_int @@ Char.code c), env

      | S.LString s ->
         let l, env = register_string s env in
         T.Lab l, env

    let translate_register (S.RId s) =
      X86_64_Architecture.register_of_string s

    let translate_lvalue fi lv =
      match lv with
      | `Variable v ->
         translate_variable fi v
      | `Register reg ->
         `Reg (translate_register reg)

    let translate_rvalue fi rv env =
      match rv with
      | `Immediate lit ->
         let lit, env = translate_literal lit env in
         `Imm lit, env
      | (`Variable _ | `Register _) as lv ->
         translate_lvalue fi lv, env

    let translate_rvalues fi rvs env =
      List.fold_right
        (fun rv (rvs, env) ->
          let rv, env = translate_rvalue fi rv env in
          rv :: rvs, env)
        rvs
        ([], env)

    let translate_label_to_operand (S.Label l) =
      `Imm (T.Lab l)

    let translate_cond cond =
      match cond with
      | S.GT -> T.G
      | S.LT -> T.L
      | S.GTE -> T.GE
      | S.LTE -> T.LE
      | S.EQ -> T.E

    let translate_instruction fd ins env : T.line list * environment  =
      let open T in
      begin match ins with
      | S.Call (f, args, is_tail) ->
         let kind = if is_tail then `Tail else `Normal in
         let f, env = translate_rvalue fd f env in
         let args, env = translate_rvalues fd args env in
         FM.call fd ~kind ~f ~args,
         env

      | S.Assign (dst, op, args) ->
         let dst = translate_lvalue fd dst in
         let args, env = translate_rvalues fd args env in
         let inss =
           match op, args with
           | S.Add, [ srcl; srcr; ] ->
              IS.add ~dst ~srcl ~srcr
           | S.Sub, [ srcl; srcr; ] ->
              IS.sub ~dst ~srcl ~srcr
           | S.Mul, [ srcl; srcr; ] ->
              IS.mul ~dst ~srcl ~srcr
           | S.Div, [ srcl; srcr; ] ->
              IS.div ~dst ~srcl ~srcr
           | S.And, [ srcl; srcr; ] ->
              IS.andl ~dst ~srcl ~srcr
           | S.Or, [ srcl; srcr; ] ->
              IS.orl ~dst ~srcl ~srcr
           | S.Copy, [ src; ] ->
              IS.mov ~dst ~src
           | _ ->
              error "Unknown operator or bad arity"
         in
         inss, env

      | S.Ret ->
         FM.function_epilogue fd @ insns [T.Ret],
         env

      | S.Jump l ->
         insns
           [
             T.jmpl ~tgt:(translate_label l);
           ],
         env

      | S.ConditionalJump (cond, args, ll, lr) ->
         let cc = translate_cond cond in
         let srcl, srcr, env =
           match args with
           | [ src1; src2; ] ->
              let src1, env = translate_rvalue fd src1 env in
              let src2, env = translate_rvalue fd src2 env in
              src1, src2, env
           | _ ->
              failwith "translate_exp: conditional jump with invalid arity"
         in
         IS.conditional_jump
           ~cc
           ~srcl ~srcr
           ~ll:(translate_label ll) ~lr:(translate_label lr),
         env

      | S.Switch (discriminant, cases, default) ->
         let discriminant, env = translate_rvalue fd discriminant env in
         let cases = Array.map translate_label cases in
         let default = ExtStd.Option.map translate_label default in
         IS.switch ?default ~discriminant ~cases (),
         env

      | S.Comment s ->
         insns
           [
             Comment s;
           ],
         env

      | S.Exit ->
         IS.mov ~src:(liti 0) ~dst:rdi
         @ FM.call fd ~kind:`Normal ~f:(`Imm (Lab "exit")) ~args:[],
         env
      end


    let translate_labelled_instruction fi (body, env) (l, ins) =
      let ins, env = translate_instruction fi ins env in
      List.rev ins @ T.Label (translate_label l) :: body,
      env

    let translate_labelled_instructions fi env inss =
      let inss, env =
        List.fold_left (translate_labelled_instruction fi) ([], env) inss
      in
      List.rev inss, env

    let translate_fun_def ~name ?(desc = "") ~params ~locals gen_body =
      let open T in

      let fd = FM.frame_descriptor ~params ~locals in

      let prologue = FM.function_prologue fd in

      let body, env = gen_body fd in

      Directive (PadToAlign { pow = 3; fill = 0x90; }) :: Label name
      :: (if desc = ""
          then prologue
          else Instruction (Comment desc) :: prologue)
      @ body,
      env

    let translate_block ~name ?(desc = "") ~params (locals, body) env =
      translate_fun_def
        ~name
        ~desc
        ~params
        ~locals
        (fun fi -> translate_labelled_instructions fi env body)

    let translate_definition def (body, env) =
      match def with
      | S.DValues (xs, block) ->
         let ids = ExtPPrint.to_string RetrolixPrettyPrinter.identifiers xs in
         let name = init_label_of_global xs in
         let def, env =
           translate_block
             ~name
             ~desc:("Initializer for " ^ ids ^ ".")
             ~params:[]
             block
             env
         in
         def @ body, env

      | S.DFunction ((S.FId id) as f, params, block) ->
         let def, env =
           translate_block
             ~desc:("Retrolix function " ^ id ^ ".")
             ~name:(label_of_function_identifier f)
             ~params
             block
             env
         in
         def @ body, env

      | S.DExternalFunction (S.FId id) ->
         T.(Directive (Extern id)) :: body,
         env

    let generate_main _ p =
      let open T in

      let body =
        List.rev
          [
            Directive (PadToAlign { pow = 3; fill = 0x90; });
            Label "main";
            Instruction (Comment "Program entry point.");
            Instruction (T.subq ~src:(`Imm (Lit 8L)) ~dst:rsp);
          ]
      in

      (* Call all initialization stubs *)
      let body =
        let call body def =
          match def with
          | S.DValues (ids, _) ->
             let l = init_label_of_global ids in
             Instruction (T.calld ~tgt:(Lab l)) :: body
          | S.DFunction _ | S.DExternalFunction _ ->
             body
        in
        List.fold_left call body p
      in

      let body =
        T.insns
          [
            T.calld ~tgt:(Lab "exit");
            T.movq ~src:(liti 0) ~dst:rdi;
          ]
        @ body
      in

      Directive (Global "main") :: List.rev body

    (** [translate p env] turns a Retrolix program into a X86-64 program. *)
    let translate (p : S.t) (env : environment) : T.t * environment =
      let env = register_globals (S.globals p) env in
      let pt, env = List.fold_right translate_definition p ([], env) in
      let main = generate_main env p in
      let p = T.data_section :: env.data_lines @ T.text_section :: main @ pt in
      T.remove_unused_labels p, env
  end

(** {2 Concrete instructions selectors and calling conventions} *)

module InstructionSelector : InstructionSelector =
  struct
    open T

    let mov ~(dst : dst) ~(src : src) =
      match src, dst with
      | `Addr _, `Addr _ ->
          (* Si la source et la destination sont des adresses, on est obligés de passer
          par le registre temporaire (sinon on a une erreur d'assemblage nous indiquant
          que l'opération n'est pas autorisée) *)          
          [ Instruction (movq ~src ~dst:(`Reg scratchr));
            Instruction (movq ~src:(`Reg scratchr) ~dst); ]
      | _ -> (* Sinon on fait un movq classique *)
          [ Instruction (movq ~src ~dst); ]
    
    let bin ins ~dst ~srcl ~srcr =
      [ Instruction (movq ~src:srcl ~dst:scratch);
        Instruction (ins ~src:srcr ~dst:scratch);
        Instruction (movq ~src:scratch ~dst); ]

    let add ~dst ~srcl ~srcr =
      bin addq ~dst ~srcl ~srcr

    let sub ~dst ~srcl ~srcr =
      bin subq ~dst ~srcl ~srcr

    let mul ~dst ~srcl ~srcr =
      bin imulq ~dst ~srcl ~srcr

    let div ~dst ~srcl ~srcr =
      [ Instruction (movq ~src:srcl ~dst:(`Reg RAX)); (* On met le dividende dans le RAX *)
        Instruction cqto; (* On étend le signe pour que la division signée marche *)
        Instruction (movq ~src:srcr ~dst:scratch); (* On met le diviseur dans le registre temporaire *)
        Instruction (idivq ~src:scratch); (* On divise RDX:RAX par le diviseur *)
        Instruction (movq ~src:(`Reg RAX) ~dst); ] (* Puis on met le résultat dans la destination *)
    
    let andl ~dst ~srcl ~srcr =
      bin andq ~dst ~srcl ~srcr

    let orl ~dst ~srcl ~srcr =
      bin orq ~dst ~srcl ~srcr

    let conditional_jump ~cc ~srcl ~srcr ~ll ~lr =
      [ Instruction (movq ~src:srcl ~dst:scratch); (* On met la source gauche dans le registre temporaire car on peut pas comparer deux adresses *)
        Instruction (cmpq ~src1:srcr ~src2:scratch); (* On compare la source droite avec la source gauche *)
        Instruction (jcc ~cc ~tgt:(Lab ll)); (* Si cc est vraie on va à ll *)
        Instruction (jmpd ~tgt:(Lab lr)); ] (* Sinon on va à lr *)
      
    let switch ?default ~discriminant ~cases () =
      (* On crée le label pour la table de saut et on tente de récupérer le label par défaut *)
      let jmp_table_label = fresh_label () in
      let default_label = match default with
        | Some label -> label
        | None -> failwith "Pas de cas par défaut dans le switch"
      in
    
      (* On crée la table de saut *)
      let case_labels = Array.to_list cases in
      let jmp_table =
        List.map
          (fun label -> Directive (Quad [Lab label]))
          case_labels
      in
    
      [
        (* On regarde si le discriminant est dans les bornes *)
        Instruction (cmpq ~src1:(liti (Array.length cases - 1)) ~src2:discriminant);
        Instruction (jcc ~cc:G ~tgt:(Lab default_label)); (* Si le discriminant est > nb cas on va au cas par défaut *)
        Instruction (cmpq ~src1:(liti 0) ~src2:discriminant);
        Instruction (jcc ~cc:L ~tgt:(Lab default_label)); (* Si le discriminant < 0 on va au cas par défaut *)
    
        (* On met l'adresse de la table de saut dans le registre temporaire *)
        Instruction (leaq ~src:(addr ~offset:(Lab jmp_table_label) ~base:RIP ()) ~dst:scratch);
    
        (* On calcule l'adresse du cas *)
        Instruction (movq ~src:discriminant ~dst:(`Reg RAX));
        Instruction (imulq ~src:(liti 8) ~dst:(`Reg RAX)); (* *8 car les adresses font 8 octets *)
        Instruction (addq ~src:(`Reg RAX) ~dst:scratch);
    
        (* On saute à l'adresse du cas *)
        Instruction (jmpi ~tgt:(`Addr (addr ~base:scratchr ())));
    
        Label jmp_table_label;
      ]
      @ jmp_table
      @ [Instruction (jmpd ~tgt:(Lab default_label))] (* Le cas par défaut si tt échoue *)

  end

module FrameManager(IS : InstructionSelector) : FrameManager =
  struct
    type frame_descriptor =
      {
        param_count : int;
        (** Number of parameters. *)
        locals_space : int;
        (** Amount of space dedicated to local variables in the stack frame. *)
        stack_map : Mint.t S.IdMap.t;
        (** Maps stack-allocated variable names to stack slots expressed as
            frame-pointer relative offsets. *)
      }

    (** [empty_frame fd] returns [true] if and only if the stack frame described
        by [fd] is empty. *)
    let empty_frame fd =
      fd.param_count = 0 && fd.locals_space = 0

    (** [stack_usage_after_prologue fd] returns the size, in bytes, of the stack
        space after the function prologue. *)
    let stack_usage_after_prologue fd =
      Mint.size_in_bytes
      + (if empty_frame fd then 0 else 1) * Mint.size_in_bytes
      + fd.locals_space

    let frame_descriptor ~params ~locals =
      let param_count = List.length params in
      let locals_space = List.length locals * 8 in (* *8 car les variables locales font 8 octets chacune *)
    
      (* On ajoute les paramètres avec des offsets positifs à partir de 16(%rbp) *)
      let params_offsets =
        List.mapi (fun i param -> (param, Mint.of_int ((i + 2) * 8))) params
      in
    
      (* On fait la même avec les variables locales sauf qu'ici c'est des offsets négatifs
        à partir de -8(%rbp) *)
      let locals_offsets =
        List.mapi (fun i local -> (local, Mint.of_int (-(i + 1) * 8))) locals
      in
    
      (* Et ici on fait la map qui associe les paramètres / variables à leurs offsets *)
      let stack_map =
        List.fold_left (fun acc (var, offset) -> S.IdMap.add var offset acc)
          S.IdMap.empty (params_offsets @ locals_offsets)
      in
    
      { param_count; locals_space; stack_map; }

    let location_of fd id =
      let open X86_64_AST in
      match S.IdMap.find_opt id fd.stack_map with
      | Some offset -> (* Si la variable est dans la pile *)
          addr ~offset:(Lit offset) ~base:RBP ()
      | None -> (* Sinon c'est une variable globale *)
          let label = data_label_of_global id in
          addr ~offset:(Lab label) ~base:RIP ()

    let function_prologue fd =
      let open X86_64.AST in
      let open X86_64_Architecture in
    
      (* On a la liste des 6 registres dans lesquels les 6 premiers arguments doivent être mis *)
      let regs = [`Reg RDI; `Reg RSI; `Reg RDX; `Reg RCX; `Reg R8; `Reg R9] in
    
      (* On sauvegarde les arguments dans la pile car sinon on y a pas accès dans les fonctions *)
      let save_arguments =
        List.mapi
          (fun i reg ->
            (* On met les arguments dans la pile à partir de 16(%rbp) *)
            Instruction (movq ~src:reg ~dst:(`Addr (addr ~offset:(Lit (Mint.of_int ((i + 2) * 8))) ~base:RBP ()))))
          (List.filteri (fun i _ -> i < fd.param_count) regs)
      in
      
      [ Instruction (pushr ~reg:RBP);
        Instruction (movq ~src:(`Reg RSP) ~dst:(`Reg RBP));
        Instruction (subq ~src:(`Imm (Lit (Mint.of_int fd.locals_space))) ~dst:(`Reg RSP)); ]
      @ save_arguments
            
    let function_epilogue fd =
      let open X86_64.AST in
      [ Instruction (addq ~src:(`Imm (Lit (Mint.of_int fd.locals_space))) ~dst:(`Reg RSP));
        Instruction (popr ~reg:RBP);
        Instruction Ret; ]

    let call fd ~kind ~f ~args =
      let open X86_64.AST in
      let open X86_64_Architecture in
    
      (* On a la liste des 6 registres dans lesquels les 6 premiers arguments doivent être mis *)
      let regs = [`Reg RDI; `Reg RSI; `Reg RDX; `Reg RCX; `Reg R8; `Reg R9] in

      (* Donc ici on met les 6 premiers arguments dans les registres, le reste dans la pile *)
      let rec setup_arguments regs args =
        match regs, args with
        | reg :: xs_regs, arg :: xs_args -> (* < 6 arguments on met dans le registre*)
            Instruction (movq ~src:arg ~dst:reg) :: setup_arguments xs_regs xs_args
        | [], arg :: xs_args -> (* > 6 arguments on push dans la pile *)
            Instruction (pushq ~src:arg) :: setup_arguments [] xs_args
        | _, [] -> []
      in
    
      let push_args = setup_arguments regs args in

      (* On calcule la taille des arguments de la pile
        (\ *8 car les arguments font 8 octets chacun, et max 0 sinon ça nous donnerait
        un nombre négatif si on a rien sur la pile) *)
      let stack_args_size = max 0 ((List.length args - List.length regs) * 8) in
    
      (* On calcule le désalignement de la pile
        On met la condition "if kind..." car pour les tail call on réutilise le même stack frame *)
      let total_stack_size = stack_args_size + (if kind = `Tail then 0 else fd.locals_space) in
      let offset = if total_stack_size mod 16 = 0 then 0 else 8 in
    
      (* On réaligne si nécessaire *)
      let align_stack =
        if offset > 0 then
          [Instruction (subq ~src:(liti offset) ~dst:rsp)]
        else
          []
      in
    
      (* On fait l'appel de la fonction *)
      let call_instr = Instruction (calldi ~tgt:f) in
    
      (* On nettoie la pile à la fin *)
      let clean_stack =
        if offset > 0 || stack_args_size > 0 then
          [Instruction (addq ~src:(liti (offset + stack_args_size)) ~dst:rsp)]
        else
          []
      in
    
      match kind with
      | `Tail -> (* Le tail call pour les fonctions récursives (optimisation du compilateur en gros) 
                    Ca évite de recréer un nouveau stack frame *)
          push_args @ [Instruction (jmpdi ~tgt:f)] (* Du coup on a pas besoin de nettoyer la pile on fait juste un jump vers la fonction *)
      | `Normal -> align_stack @ push_args @ [call_instr] @ clean_stack

  end

module CG =
  Codegen(InstructionSelector)(FrameManager(InstructionSelector))

let translate = CG.translate
