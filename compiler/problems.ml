(* problems.ml
 * Using the new compiler to generate test-questions
 *
 * Programmer: Mayer Goldberg, 2026
 *)

#use "compiler.ml";;

exception X_this_should_not_happen of string;;

module Canonical = struct

  (* Find the different S-expression: A problem to test the
     understanding of the dot-rules

     utop[120]> Canonical.random_question_from_sexpr_string "(((a b) c) d)";;
     - : string * string list =
     ("(((a . (b)) . ((c . ()) . ())) d)",
     ["(((a b) c . ()) d)"; "(((a . (b)) c) d)"; "(((a b . ()) c) d)";
     "(((a . (b)) . (c)) d)"])

   *)

  let rec strings_of_sexpr = function
    | ScmPair (car, cdr) ->
       let cars = strings_of_sexpr car in
       List.concat
         (List.map
            (fun car_i -> strings_of_sexpr' car_i cdr)
            cars)
    | ScmVector sexprs ->
       raise (X_not_yet_implemented
                "strings_of_sexpr (ScmVector _)")
    | sexpr -> [Printf.sprintf "%a" sprint_sexpr sexpr]
  and strings_of_sexpr' car_string = function
    | ScmPair (cadr, cddr) as cdr ->
       let cdrs = strings_of_sexpr cdr in
       let cadrs = strings_of_sexpr cadr in
       (List.concat
          (List.map
             (fun cadr_i ->
               (strings_of_sexpr'
                  (Printf.sprintf "%s %s" car_string cadr_i)
                  cddr))
             cadrs))
       @ (List.map
            (fun cdr_i ->
              Printf.sprintf "(%s . %s)" car_string cdr_i)
            cdrs)
    | ScmNil -> [Printf.sprintf "(%s)" car_string;
                Printf.sprintf "(%s . ())" car_string]
    | sexpr -> [Printf.sprintf "(%s . %a)" car_string sprint_sexpr sexpr];;

  exception X_foo of string;;

  let sexpr_representations str =
    try 
      strings_of_sexpr
        ((Reader.nt_sexpr str 0).found)
    with PC.X_no_match -> raise (X_foo str);;
  
  let random_array_element a =
    Array.get a (Random.int (Array.length a));;

  exception X_not_enough_forms of string;;

  let pick_from =
    let rec run s n = function
      | 0 -> s
      | k ->
         let r = Random.int n in
         if List.mem r s
         then run s n k
         else run (r :: s) n (k - 1)
    in fun n k -> run [] n k;;

  let mutilate_sexpr str =
    let s = sexpr_representations str in
    let s =
      List.filter
        (fun str -> String.contains str '.')
        s in
    let n = List.length s in
    let a = List.nth s (Random.int n) in
    match (String.split_on_char '.' a) with
    | base :: a_list ->
       let n = List.length a_list in
       let rec run str = function
         | [], _ -> str
         | a :: s, 0 -> run' (str ^ " " ^ a) s
         | a :: s, n -> run (str ^ "." ^ a) (s, n - 1)
       and run' str s = List.fold_left (fun a b -> a ^ "." ^ b) str s in
       let str = run base (a_list, Random.int n) in
       let s = sexpr_representations str in
       let n = List.length s in
       List.nth s (Random.int n)
    | _ -> raise (X_this_should_not_happen
                   "There should be more than one part");;

  let random_question_from_sexpr_string str =
    let v = Array.of_list (sexpr_representations str) in
    let n = Array.length v in
    if n < 10
    then raise (X_not_enough_forms str)
    else match (pick_from n 5) with
         | i :: s ->
            let key, distractors =     
              ((mutilate_sexpr (Array.get v i)), 
               (List.map (fun i -> Array.get v i) s)) in
            (key, distractors)
         | _ -> raise (X_this_should_not_happen
                        "List should have at least one element");;

end;; (* of struct Canonical *)

let partition f =
  let rec add x fx = function
    | [] -> [(fx, [x])]
    | (fy, ys) :: eclass when fx = fy -> (fy, x :: ys) :: eclass
    | eclass :: espace -> eclass :: (add x fx espace)
  in
  fun s -> List.fold_left (fun espace a -> add a (f a) espace) [] s;;

module type VISIBILITY = sig
  type view = {params : string list; env : string list list};;
  type visibility = CanSeeVars of view;;

  type var' = 
    | Var' of string * visibility;;

  type expr' =
    | ScmConst' of sexpr
    | ScmVarGet' of var'
    | ScmIf' of expr' * expr' * expr'
    | ScmSeq' of expr' list
    | ScmOr' of expr' list
    | ScmVarSet' of var' * expr'
    | ScmVarDef' of var' * expr'
    | ScmLambda' of string list * lambda_kind * expr'
    | ScmApplic' of expr' * expr' list;;

  val compute_visibility : string -> expr';;  
end;; (* of module type VISIBILITY *)

module Visibility = struct

  type view = {params : string list; env : string list list};;
  type visibility = CanSeeVars of view;;

  type var' = 
    | Var' of string * visibility;;

  type expr' =
    | ScmConst' of sexpr
    | ScmVarGet' of var'
    | ScmIf' of expr' * expr' * expr'
    | ScmSeq' of expr' list
    | ScmOr' of expr' list
    | ScmVarSet' of var' * expr'
    | ScmVarDef' of var' * expr'
    | ScmLambda' of string list * lambda_kind * expr'
    | ScmApplic' of expr' * expr' list;;

  let can_see =
    let rec run expr params env =
      match expr with
      | ScmConst c -> ScmConst' c
      | ScmVarGet (Var v) -> ScmVarGet' (Var' (v, CanSeeVars {params; env}))
      | ScmIf (test, dit, dif) ->
         ScmIf' (run test params env,
                 run dit params env,
                 run dif params env)
      | ScmSeq exprs ->
         ScmSeq' (List.map (fun expr -> run expr params env) exprs)
      | ScmOr exprs ->
         ScmOr' (List.map (fun expr -> run expr params env) exprs)
      | ScmVarSet (Var v, expr) ->
         ScmVarSet' (Var' (v, CanSeeVars {params; env}), run expr params env)
      | ScmVarDef (Var v, expr) ->
         ScmVarDef' (Var' (v, CanSeeVars {params; env}), run expr params env)
      | ScmLambda (params', Simple, expr) ->
         ScmLambda' (params', Simple, run expr params' (params :: env))
      | ScmLambda (params', Opt opt, expr) ->
         ScmLambda' (params',
                     Opt opt,
                     run expr (params' @ [opt]) (params :: env))
      | ScmApplic (proc, args) ->
         ScmApplic' (run proc params env,
                     List.map (fun arg -> run arg params env) args)
    in
    fun expr -> run expr [] [];;

  let compute_visibility string =
    let expr = Tag_Parser.tag_parse (Reader.nt_sexpr string 0).found in
    can_see expr;;

end;; (* of module Visibility *)

module type LEXICAL_ADDRESSING = sig
  type 'a vars = {free : 'a; param : 'a; bound : 'a};;
  val var_stats :
    string ->
    (string * int vars * (string * (int * int) list)) *
      (string * int vars * (string * (int * int) list));;
end;; (* of module type LEXICAL_ADDRESSING *)

module Lexical_Addressing : LEXICAL_ADDRESSING = struct
  let rec lookup_in_rib name = function
    | [] -> None
    | name' :: rib ->
       if name = name'
       then Some(0)
       else (match (lookup_in_rib name rib) with
             | None -> None
             | Some minor -> Some (minor + 1));;

  let rec lookup_in_env name = function
    | [] -> None
    | rib :: env ->
       (match (lookup_in_rib name rib) with
        | None ->
           (match (lookup_in_env name env) with
            | None -> None
            | Some(major, minor) -> Some(major + 1, minor))
        | Some minor -> Some(0, minor));;

  let tag_lexical_address_for_var_comp name params env = 
    match (lookup_in_rib name params) with
    | None ->
       (match (lookup_in_env name env) with
        | None -> Var' (name, Free)
        | Some(major, minor) -> Var' (name, Bound (major, minor)))
    | Some minor -> Var' (name, Param minor);;

  let tag_lexical_address_for_var_ppl name env = 
    match (lookup_in_env name env) with
    | None -> Var' (name, Free)
    | Some(major, minor) -> Var' (name, Bound (major, minor));;

  let lexical_address_comp =
    let rec run expr params env =
      match expr with
      | ScmConst sexpr -> ScmConst' sexpr
      | ScmVarGet (Var str) ->
         ScmVarGet' (tag_lexical_address_for_var_comp str params env)
      | ScmIf (test, dit, dif) ->
         ScmIf'(run test params env,
                run dit params env,
                run dif params env)
      | ScmSeq exprs ->
         ScmSeq' (List.map (fun expr -> run expr params env) exprs)
      | ScmOr exprs ->
         ScmOr' (List.map (fun expr -> run expr params env) exprs)
      | ScmVarSet(Var v, expr) ->
         ScmVarSet' ((tag_lexical_address_for_var_comp v params env),
                     run expr params env)
      (* this code does not [yet?] support nested define-expressions *)
      | ScmVarDef(Var v, expr) ->
         ScmVarDef' (Var' (v, Free), run expr params env)
      | ScmLambda (params', Simple, expr) ->
         ScmLambda' (params', Simple, run expr params' (params :: env))
      | ScmLambda (params', Opt opt, expr) ->
         let params'' = params' @ [opt] in
         ScmLambda' (params', Opt opt, run expr params'' (params :: env))
      | ScmApplic (proc, args) ->
         ScmApplic' (run proc params env,
                     List.map (fun arg -> run arg params env) args,
                     Non_Tail_Call)
    in
    fun expr ->
    run expr [] [];;

  let lexical_address_ppl =
    let rec run expr env =
      match expr with
      | ScmConst sexpr -> ScmConst' sexpr
      | ScmVarGet (Var str) ->
         ScmVarGet' (tag_lexical_address_for_var_ppl str env)
      | ScmIf (test, dit, dif) ->
         ScmIf'(run test env,
                run dit env,
                run dif env)
      | ScmSeq exprs ->
         ScmSeq' (List.map (fun expr -> run expr env) exprs)
      | ScmOr exprs ->
         ScmOr' (List.map (fun expr -> run expr env) exprs)
      | ScmVarSet(Var v, expr) ->
         ScmVarSet' ((tag_lexical_address_for_var_ppl v env),
                     run expr env)
      (* this code does not [yet?] support nested define-expressions *)
      | ScmVarDef(Var v, expr) ->
         ScmVarDef' (Var' (v, Free), run expr env)
      | ScmLambda (params, Simple, expr) ->
         ScmLambda' (params, Simple, run expr (params :: env))
      | ScmLambda (params, Opt opt, expr) ->
         let params' = params @ [opt] in
         ScmLambda' (params, Opt opt, run expr (params' :: env))
      | ScmApplic (proc, args) ->
         ScmApplic' (run proc env,
                     List.map (fun arg -> run arg env) args,
                     Non_Tail_Call)
    in
    fun expr ->
    run expr [];;

  type 'a vars = {free : 'a; param : 'a; bound : 'a};;
  type var_type = F | P | B;;

  let gather_vars =
    let rec run = function
      | ScmConst' _ -> []
      | ScmVarGet' v -> [v]
      | ScmIf' (test, dit, dif) -> (run test) @ (run dit) @ (run dif)
      | ScmSeq' exprs -> List.concat (List.map run exprs)
      | ScmOr' exprs -> List.concat (List.map run exprs)
      | ScmVarSet' (v, expr) -> v :: (run expr)
      | ScmVarDef' (v, expr) -> v :: (run expr)
      | ScmLambda' (_, _, expr) -> run expr
      | ScmApplic' (proc, args, _) ->
         (run proc) @ (List.concat (List.map run args))
      | ScmBox' v -> [v]
      | ScmBoxGet' v -> [v]
      | ScmBoxSet' (v, expr) -> v :: (run expr)
    in
    fun e -> run e;;

  let partition_by_var_type (Var' (_, addr)) =
    match addr with
    | Free -> F
    | Param _ -> P
    | Bound _ -> B;;

  let partition_by_major = function
    | Var' (_, Bound (major, _)) -> major
    | _ -> raise (X_this_should_not_happen "only bound vars should be here");;

  let rec normalize_var_stats = function
    | [] -> {free = []; param = []; bound = []}
    | eclass :: rest ->
       let {free; param; bound} = normalize_var_stats rest in
       (match eclass with
        | F, s -> {free = s @ free; param; bound}
        | P, s -> {free; param = s @ param; bound}
        | B, s -> {free; param; bound = s @ bound});;

  let var_stats string =
    let expr = Tag_Parser.tag_parse (Reader.nt_sexpr string 0).found in
    let expr_ppl = lexical_address_ppl expr in
    let vars_ppl = gather_vars expr_ppl in
    let expr_comp = lexical_address_comp expr in
    let vars_comp = gather_vars expr_comp in
    let vars_ppl_espace = partition partition_by_var_type vars_ppl in
    let vars_comp_espace = partition partition_by_var_type vars_comp in
    let {free = free_ppl; param = param_ppl; bound = bound_ppl} =
      normalize_var_stats vars_ppl_espace in
    let {free = free_comp; param = param_comp; bound = bound_comp} =
      normalize_var_stats vars_comp_espace in
    let majors_ppl =
      List.map (fun (major, s) -> (major, List.length s))
        (partition partition_by_major bound_ppl) in
    let majors_comp =
      List.map (fun (major, s) -> (major, List.length s))
        (partition partition_by_major bound_comp) in
    (("ppl",
      {free = List.length free_ppl;
       param = List.length param_ppl;
       bound = List.length bound_ppl},
      ("bounds by major", majors_ppl)),
     ("comp",
      {free = List.length free_comp;
       param = List.length param_comp;
       bound = List.length bound_comp},
      ("bounds by major", majors_comp)));;

end;; (* end of module Lexical_Addressing *)

module type BOXING = sig
  type boxing =
    | NoBoxing
    | WithBoxesFor of string list;;

  type expr'' =
    | ScmConst'' of sexpr
    | ScmVarGet'' of var'
    | ScmIf'' of expr'' * expr'' * expr''
    | ScmSeq'' of expr'' list
    | ScmOr'' of expr'' list
    | ScmVarSet'' of var' * expr''
    | ScmVarDef'' of var' * expr''
    | ScmBox'' of var'
    | ScmBoxGet'' of var'
    | ScmBoxSet'' of var' * expr''
    | ScmLambda'' of string list * lambda_kind * expr'' * boxing
    | ScmApplic'' of expr'' * expr'' list * app_kind;;

  val box_scheme_string : string -> expr''

  val count_boxed_variables_scheme_string : string -> int
end;;

module Boxing : BOXING = struct
  type boxing =
    | NoBoxing
    | WithBoxesFor of string list;;

  type expr'' =
    | ScmConst'' of sexpr
    | ScmVarGet'' of var'
    | ScmIf'' of expr'' * expr'' * expr''
    | ScmSeq'' of expr'' list
    | ScmOr'' of expr'' list
    | ScmVarSet'' of var' * expr''
    | ScmVarDef'' of var' * expr''
    | ScmBox'' of var'
    | ScmBoxGet'' of var'
    | ScmBoxSet'' of var' * expr''
    | ScmLambda'' of string list * lambda_kind * expr'' * boxing
    | ScmApplic'' of expr'' * expr'' list * app_kind;;

  let cross as' bs' =
    List.concat (List.map (fun ai ->
                     List.map (fun bj -> (ai, bj)) bs')
                   as');;

  let copy_list = List.map (fun si -> si);;

  let combine_pairs =
    List.fold_left
      (fun (rs1, ws1) (rs2, ws2) -> (rs1 @ rs2, ws1 @ ws2))
      ([], []);;

  let find_reads_and_writes =
    let rec run name expr params env =
      match expr with
      | ScmConst' _ -> ([], [])
      | ScmVarGet' (Var' (_, Free)) -> ([], [])
      | ScmVarGet' (Var' (name', _) as v) ->
         if name = name'
         then ([(v, env)], [])
         else ([], [])
      | ScmBox' _ -> ([], [])
      | ScmBoxGet' _ -> ([], [])
      | ScmBoxSet' (_, expr) -> run name expr params env
      | ScmIf' (test, dit, dif) ->
         let (rs1, ws1) = (run name test params env) in
         let (rs2, ws2) = (run name dit params env) in
         let (rs3, ws3) = (run name dif params env) in
         (rs1 @ rs2 @ rs3, ws1 @ ws2 @ ws3)
      | ScmSeq' exprs ->
         combine_pairs
           (List.map
              (fun expr -> run name expr params env)
              exprs)
      | ScmVarSet' (Var' (_, Free), expr) -> run name expr params env
      | ScmVarSet' ((Var' (name', _) as v), expr) ->
         let (rs1, ws1) =
           if name = name'
           then ([], [(v, env)])
           else ([], []) in
         let (rs2, ws2) = run name expr params env in
         (rs1 @ rs2, ws1 @ ws2)
      | ScmVarDef' (_, expr) -> run name expr params env
      | ScmOr' exprs ->
         combine_pairs
           (List.map
              (fun expr -> run name expr params env)
              exprs)
      | ScmLambda' (params', Simple, expr) ->
         if (List.mem name params')
         then ([], [])
         else run name expr params' ((copy_list params) :: env)
      | ScmLambda' (params', Opt opt, expr) ->
         let params' = params' @ [opt] in
         if (List.mem name params')
         then ([], [])
         else run name expr params' ((copy_list params) :: env)
      | ScmApplic' (proc, args, app_kind) ->
         let (rs1, ws1) = run name proc params env in
         let (rs2, ws2) = 
           combine_pairs
             (List.map
                (fun arg -> run name arg params env)
                args) in
         (rs1 @ rs2, ws1 @ ws2)
    in
    fun name expr params ->
    run name expr params [];;

  let should_box_var name expr params =
    let (reads, writes) = find_reads_and_writes name expr params in
    let rsXws = cross reads writes in
    let rec run = function
      | [] -> false
      | ((Var' (n1, Param _), _),
         (Var' (n2, Param _), _)) :: rest ->
         run rest
      | ((Var' (n1, Param _), _),
         (Var' (n2, Bound _), _)) :: rest -> true
      | ((Var' (n1, Bound _), _),
         (Var' (n2, Param _), _)) :: rest -> true
      | ((Var' (n1, Bound _), env1),
         (Var' (n2, Bound _), env2)) :: rest ->
         (not ((find_var_rib name env1) == (find_var_rib name env2)))
         || (run rest)
      | _ :: rest -> run rest
    and find_var_rib name = function
      | [] -> raise (X_this_should_not_happen "var must occur in env")
      | rib :: env ->
         if (List.mem name rib)
         then (rib : string list)
         else find_var_rib name env
    in run rsXws;;  

  let find_boxing_tag expr params =
    match (List.filter
             (fun param -> should_box_var param expr params)
             params) with
    | [] -> NoBoxing
    | vars -> WithBoxesFor vars;;

  let tag_boxables =
    let rec run = function
      | ScmConst' c -> ScmConst'' c
      | ScmVarGet' v -> ScmVarGet'' v
      | ScmBox' v -> ScmBox'' v
      | ScmBoxGet' v -> ScmBoxGet'' v
      | ScmBoxSet' (v, expr) -> ScmBoxSet'' (v, run expr)
      | ScmIf' (test, dit, dif) -> ScmIf'' (run test, run dit, run dif)
      | ScmSeq' exprs -> ScmSeq'' (List.map run exprs)
      | ScmVarSet' (v, expr) -> ScmVarSet'' (v, run expr)
      | ScmVarDef' (v, expr) -> ScmVarDef'' (v, run expr)
      | ScmOr' exprs -> ScmOr'' (List.map run exprs)
      | ScmLambda' (params, Simple, expr') ->
         let boxing_tag = find_boxing_tag expr' params in
         ScmLambda'' (params, Simple, run expr', boxing_tag)
      | ScmLambda' (params, Opt opt, expr') ->
         let params' = params @ [opt] in
         let boxing_tag = find_boxing_tag expr' params' in
         ScmLambda'' (params, Opt opt, run expr', boxing_tag)
      | ScmApplic' (proc, args, app_kind) ->
         ScmApplic'' (run proc, List.map run args, app_kind)
    in fun expr -> run expr;;

  let box_scheme_string str =
    let expr = Tag_Parser.tag_parse (Reader.nt_sexpr str 0).found in
    let expr =
      expr
      |> Semantic_Analysis.annotate_lexical_address
      |> Semantic_Analysis.annotate_tail_calls
      |> tag_boxables in
    expr;;

  let count_boxed_variables_scheme_string =
    let rec run = function
      | ScmConst'' _ -> 0
      | ScmVarGet'' _ -> 0
      | ScmIf'' (test, dit, dif) ->
         (run test) + (run dit) + (run dif)
      | ScmSeq'' exprs'' ->
         List.fold_left (fun n expr'' -> n + (run expr'')) 0 exprs''
      | ScmOr'' exprs'' ->
         List.fold_left (fun n expr'' -> n + (run expr'')) 0 exprs''
      | ScmVarSet'' (v, expr'') -> 0
      | ScmVarDef'' (v, expr'') -> 0
      | ScmBox'' _ -> 0
      | ScmBoxGet'' _ -> 0
      | ScmBoxSet'' _ -> 0
      | ScmLambda'' (_, _, _, NoBoxing) -> 0
      | ScmLambda'' (_, _, _, WithBoxesFor s) -> List.length s
      | ScmApplic'' (expr'', exprs'', _) ->
         (run expr'')
         + (List.fold_left (fun n expr'' -> n + (run expr'')) 0 exprs'')
    in fun str -> run (box_scheme_string str);;  

end;; (* of module Boxing *)

module type COUNTING = sig
  type number_types = { integers : int; fractions : int; reals : int; }
  type sexpr_types = {
      voids : int;
      nils : int;
      booleans : int;
      chars : int;
      strings : int;
      symbols : int;
      pairs : int;
      vectors : int;
      numbers : int;
      kinds_of_numbers : number_types;
    }
  type var_types = { frees : int; bounds : int; params : int; }
  type lambda_types = {
      simple_lambdas : int;
      variadic_lambdas : int;
      optional_lambdas : int;
    }
  type applic_types = { tail_calls : int; non_tail_calls : int; }
  type expr'_types = {
      consts : int;
      kinds_of_consts : sexpr_types;
      var_gets : int;
      var_sets : int;
      var_defs : int;
      kinds_of_vars : var_types;
      boxed : int;
      ifs : int;
      ors : int;
      seqs : int;
      lambdas : int;
      kinds_of_lambdas : lambda_types;
      applics : int;
      kinds_of_applics : applic_types;
    }
  val count_sexpr : sexpr -> sexpr_types
  val count_sexpr_string : string -> sexpr_types
  val count_expr' : expr' -> expr'_types
  val count_expr'_string : string -> expr'_types
  val count_exprs' : expr' list -> expr'_types
  val count_exprs'_string : string -> expr'_types
end;;


module Counting : COUNTING = struct
  type counting_board = (string * int) list;;

  let rec assoc key = function
    | [] -> None
    | (key', value) :: alist when key = key' -> Some (value, alist)
    | a :: alist ->
       (match (assoc key alist) with
        | None -> None
        | Some (value, alist) -> Some (value, a :: alist));;

  let combine =
    let rec run = function
      | [], cb2 -> cb2
      | ((key, value) as a) :: cb1, cb2 ->
         (match (assoc key cb2) with
          | None -> run (cb1, a :: cb2)
          | Some (value', cb2) ->
             run (cb1, (key, value + value') :: cb2))
    in fun cb1 cb2 -> run (cb1, cb2);;

  let count_in_counting_board key cb =
    match (assoc key cb) with
    | None -> 0
    | Some (n, _) -> n;;

  type number_types = { integers : int; fractions : int; reals : int };;

  type sexpr_types = {
      voids : int; nils : int; booleans : int; chars : int;
      strings : int; symbols : int; pairs : int; vectors : int;
      numbers : int; kinds_of_numbers : number_types
    };;

  type var_types = { frees : int; bounds : int; params : int };;

  type lambda_types = {
      simple_lambdas : int;
      variadic_lambdas : int;
      optional_lambdas : int
    };;

  type applic_types = { tail_calls : int; non_tail_calls : int };;

  type expr'_types = {
      consts : int; kinds_of_consts : sexpr_types;
      var_gets : int; var_sets : int; var_defs : int;
      kinds_of_vars : var_types; boxed : int;
      ifs : int; ors : int; seqs : int;
      lambdas : int; kinds_of_lambdas : lambda_types;
      applics : int; kinds_of_applics : applic_types
    };;

  let tally_sexprs =
    let rec run = function
      | ScmVoid -> [("void", 1)]
      | ScmNil -> [("nil", 1)]
      | ScmBoolean _ -> [("boolean", 1)]
      | ScmChar _ -> [("char", 1)]
      | ScmString _ -> [("string", 1)]
      | ScmSymbol _ -> [("symbol", 1)]
      | ScmNumber (ScmInteger _) -> [("number", 1); ("integer", 1)]
      | ScmNumber (ScmFraction _) -> [("number", 1); ("fraction", 1)]
      | ScmNumber (ScmReal _) -> [("number", 1); ("real", 1)]
      | ScmPair (car, cdr) ->
         let car_count = run car in
         let cdr_count = run cdr in
         combine [("pair", 1)]
           (combine car_count cdr_count)
      | ScmVector consts ->
         combine [("vector", 1)]
           (List.fold_left
              (fun cb c -> combine (run c) cb)
              []
              consts)
    in run;;

  let report_sexprs cb = 
    {voids = count_in_counting_board "void" cb;
     nils = count_in_counting_board "nil" cb;
     booleans = count_in_counting_board "boolean" cb;
     chars = count_in_counting_board "char" cb;
     symbols = count_in_counting_board "symbol" cb;
     strings = count_in_counting_board "string" cb;
     numbers = count_in_counting_board "number" cb;
     kinds_of_numbers = {
         integers = count_in_counting_board "integer" cb;
         fractions = count_in_counting_board "fraction" cb;
         reals = count_in_counting_board "real" cb
       };
     pairs = count_in_counting_board "pair" cb;
     vectors = count_in_counting_board "vectors" cb
    };;

  let count_sexpr sexpr = report_sexprs (tally_sexprs sexpr);;
  
  let count_sexpr_string str =
    count_sexpr (Reader.nt_sexpr str 0).found;;

  let tally_expr' =
    let rec run = function
      | ScmConst' c -> combine [("const", 1)] (tally_sexprs c)
      | ScmVarGet' (Var' (_, Free)) -> [("get", 1); ("free", 1)]
      | ScmVarGet' (Var' (_, Param _)) -> [("get", 1); ("param", 1)]
      | ScmVarGet' (Var' (_, Bound _)) -> [("get", 1); ("bound", 1)]
      | ScmVarSet' (Var' (_, Free), expr') ->
         combine [("set", 1); ("free", 1)] (run expr')
      | ScmVarSet' (Var' (_, Param _), expr') ->
         combine [("set", 1); ("param", 1)] (run expr')
      | ScmVarSet' (Var' (_, Bound _), expr') ->
         combine [("set", 1); ("bound", 1)] (run expr')
      | ScmVarDef' (Var' (_, Free), expr') ->
         combine [("def", 1); ("free", 1)] (run expr')
      | ScmVarDef' (Var' (_, Param _), expr') ->
         combine [("def", 1); ("param", 1)] (run expr')
      | ScmVarDef' (Var' (_, Bound _), expr') ->
         combine [("def", 1); ("bound", 1)] (run expr')
      | ScmIf' (test, dit, dif) ->
         combine [("if", 1)]
           (combine (run test)
              (combine (run dit)
                 (run dif)))
      | ScmSeq' exprs' ->
         combine [("seq", 1)]
           (List.fold_left
              (fun cb expr' -> combine cb (run expr'))
              []
              exprs')
      | ScmOr' exprs' -> 
         combine [("or", 1)]
           (List.fold_left
              (fun cb expr' -> combine cb (run expr'))
              []
              exprs')
      | ScmBox' _ -> [("box", 1); ("get", 1)]
      | ScmBoxGet' (Var' (_, Param _)) -> [("get", 1); ("param", 1)]
      | ScmBoxGet' (Var' (_, Bound _)) -> [("get", 1); ("bound", 1)]
      | ScmBoxGet' (Var' (v, _)) ->
         raise (X_this_should_not_happen
                  (Printf.sprintf
                     "The variable %s should either be param or bound" v))
      | ScmBoxSet' (_, expr') -> combine [("set", 1)] (run expr')
      | ScmLambda' (_, Simple, expr') ->
         combine [("lambda", 1); ("simple", 1)] (run expr')
      | ScmLambda' ([], Opt _, expr') ->
         combine [("lambda", 1); ("var", 1)] (run expr')
      | ScmLambda' (_, Opt _, expr') ->
         combine [("lambda", 1); ("opt", 1)] (run expr')
      | ScmApplic' (proc, args, Non_Tail_Call) ->
         combine [("applic", 1); ("non-tc-applic", 1)]
           (combine
              (run proc)
              (List.fold_left
                 (fun cb arg -> combine cb (run arg))
                 []
                 args))
      | ScmApplic' (proc, args, Tail_Call) -> 
         combine [("applic", 1); ("tc-applic", 1)]
           (combine
              (run proc)
              (List.fold_left
                 (fun cb arg -> combine cb (run arg))
                 []
                 args))
    in run;;

  let report_expr' cb = 
    { consts = count_in_counting_board "const" cb;
      kinds_of_consts = report_sexprs cb;
      var_gets = count_in_counting_board "get" cb;
      var_sets = count_in_counting_board "set" cb;
      var_defs = count_in_counting_board "def" cb;
      kinds_of_vars = {
          frees = count_in_counting_board "free" cb;
          bounds = count_in_counting_board "bound" cb;
          params = count_in_counting_board "param" cb;
        };
      boxed = count_in_counting_board "box" cb;
      ifs = count_in_counting_board "if" cb;
      ors = count_in_counting_board "or" cb;
      seqs = count_in_counting_board "seq" cb;
      lambdas = count_in_counting_board "lambda" cb;
      kinds_of_lambdas = {
          simple_lambdas = count_in_counting_board "simple" cb;
          variadic_lambdas = count_in_counting_board "var" cb;
          optional_lambdas = count_in_counting_board "opt" cb;
        };
      applics = count_in_counting_board "applic" cb;
      kinds_of_applics = {
          tail_calls = count_in_counting_board "tc-applic" cb;
          non_tail_calls  = count_in_counting_board "non-tc-applic" cb;
        };
    };;

  let count_expr' expr' = report_expr' (tally_expr' expr');;

  let count_expr'_string str =
    count_expr'
      (Semantic_Analysis.semantics
         (Tag_Parser.tag_parse
            (Reader.nt_sexpr str 0).found));;

  let count_exprs' exprs' =
    report_expr'
      (List.fold_left
         (fun cb expr' -> combine cb (tally_expr' expr'))
         []
         exprs');;

  let count_exprs'_string str =
    count_exprs'
      (List.map
         (fun sexpr ->
           Semantic_Analysis.semantics
             (Tag_Parser.tag_parse sexpr))
         (PC.star Reader.nt_sexpr str 0).found);;
  
end;; (* of module Counting *)

module Consts_and_Free_Vars = struct

  let collect_constants =
    let rec run = function
      | ScmVarGet' (Var' (v, Free)) -> [ScmString v]
      | ScmVarGet' _ | ScmBox' _ | ScmBoxGet' _ -> []
      | ScmConst' sexpr -> [sexpr]
      | ScmIf' (test, dit, dif) ->
         (run test) @ (run dit) @ (run dif)
      | ScmSeq' exprs' -> runs exprs'
      | ScmOr' exprs' -> runs exprs'
      | ScmVarDef' (Var' (v, Free), expr') 
        | ScmVarSet' (Var' (v, Free), expr') ->
         (ScmString v) :: (run expr')
      | ScmVarSet' (_, expr') 
        | ScmVarDef' (_, expr') 
        | ScmBoxSet' (_, expr') 
        | ScmLambda' (_, _, expr') -> run expr'
      | ScmApplic' (expr', exprs', _) -> (run expr') @ (runs exprs')
    and runs exprs' =
      List.fold_left (fun consts expr' -> consts @ (run expr')) [] exprs'
    in
    fun exprs' -> runs exprs';;

  let add_sub_constants =
    let rec run sexpr = match sexpr with
      | ScmVoid | ScmNil | ScmBoolean _ -> []
      | ScmChar _ | ScmString _ | ScmNumber _ -> [sexpr]
      | ScmSymbol sym -> [ScmString sym; ScmSymbol sym]
      | ScmPair (car, cdr) -> (run car) @ (run cdr) @ [sexpr]
      | ScmVector sexprs -> (runs sexprs) @ [sexpr]
    and runs sexprs =
      List.fold_left (fun full sexpr -> full @ (run sexpr)) [] sexprs
    in fun exprs' ->
       [ScmVoid; ScmNil; ScmBoolean false; ScmBoolean true; ScmChar '\000']
       @ (runs exprs');;

  type initialized_data =
    | RTTI of string
    | Byte of int
    | ASCII of string
    | Quad of int
    | QuadFloat of float
    | ConstPtr of int;;

  let search_constant_address =
    let rec run sexpr = function
      | [] -> assert false
      | (sexpr', loc, _repr) :: sexprs when sexpr = sexpr' -> loc
      | _ :: sexprs -> run sexpr sexprs
    in run;;

  let word_size = 8;;

  let const_repr sexpr table = match sexpr with
    | ScmVoid -> ([RTTI "T_void"], 1)
    | ScmNil -> ([RTTI "T_nil"], 1)
    | ScmBoolean false ->
       ([RTTI "T_boolean_false"], 1)
    | ScmBoolean true ->
       ([RTTI "T_boolean_true"], 1)
    | ScmChar ch ->
       ([RTTI "T_char"; Byte (int_of_char ch)], 2)
    | ScmString str ->
       let count = String.length str in
       ([RTTI "T_string"; Quad count; ASCII str],
        1 + word_size + count)
    | ScmSymbol sym ->
       let addr = search_constant_address (ScmString sym) table in
       ([RTTI "T_interned_symbol"; ConstPtr addr], 1 + word_size)
    | ScmNumber (ScmInteger n) ->
       ([RTTI "T_integer"; Quad n], 1 + word_size)
    | ScmNumber (ScmFraction (numerator, denominator)) ->
       ([RTTI "T_fraction"; Quad numerator; Quad denominator],
        1 + 2 * word_size)
    | ScmNumber (ScmReal x) ->
       ([RTTI "T_real"; QuadFloat x], 1 + word_size)
    | ScmVector s ->
       let addrs =
         List.map
           (fun si -> ConstPtr (search_constant_address si table)) s in
       let count = List.length s in
       ((RTTI "T_vector") :: (Quad count) :: addrs,
        1 + (count + 1) * word_size)
    | ScmPair (car, cdr) ->
       let (addr_car, addr_cdr) =
         (search_constant_address car table,
          search_constant_address cdr table) in
       ([RTTI "T_pair"; ConstPtr addr_car; ConstPtr addr_cdr],
        1 + 2 * word_size);;

  let make_constants_table =
    let rec run table loc = function
      | [] -> table
      | sexpr :: sexprs ->
         let (repr, len) = const_repr sexpr table in
         run (table @ [(sexpr, loc, repr)]) (loc + len) sexprs
    in
    fun exprs' ->
    run [] 0
      (remove_duplicates
         (add_sub_constants
            (remove_duplicates
               (collect_constants exprs'))));;    

  let collect_free_vars =
    let rec run = function
      | ScmConst' _ -> []
      | ScmVarGet' (Var' (v, Free)) -> [v]
      | ScmVarGet' _ -> []
      | ScmIf' (test, dit, dif) -> (run test) @ (run dit) @ (run dif)
      | ScmSeq' exprs' -> runs exprs'
      | ScmOr' exprs' -> runs exprs'
      | ScmVarSet' (Var' (v, Free), expr') -> v :: (run expr')
      | ScmVarSet' (_, expr') -> run expr'
      | ScmVarDef' (Var' (v, Free), expr') -> v :: (run expr')
      | ScmVarDef' (_, expr') -> run expr'
      | ScmBox' _ -> []
      | ScmBoxGet' _ -> []
      | ScmBoxSet' (_, expr') -> run expr'
      | ScmLambda' (_, _, expr') -> run expr'
      | ScmApplic' (expr', exprs', _) -> (run expr') @ (runs exprs')
    and runs exprs' =
      List.fold_left
        (fun vars expr' -> vars @ (run expr'))
        []
        exprs'
    in fun exprs' -> remove_duplicates (runs exprs');;  

let const_table s = make_constants_table (List.map sem s);;

let const_table_size s = List.length (const_table s);;

let free_vars s = collect_free_vars (List.map sem s);;

let free_vars_size s = List.length (free_vars s);;

end;; (* of module Consts_and_Free_Vars *)
