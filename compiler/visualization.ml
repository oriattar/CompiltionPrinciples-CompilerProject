(* visualization.ml
 * Using the new compiler to generate visualizations of code
 *
 * Programmer: Mayer Goldberg, 2023
 *)

#cd "/home/gmayer/work/lang/ocaml/compiler";;
#use "compiler.ml";;

let iota =
  let rec run i n =
    if i = n
    then []
    else i :: (run (i + 1) n)
  in fun n -> run 0 n;;

let make_make_label prefix =
  let index = ref 0 in
  fun () ->
  (index := !index + 1;
   Printf.sprintf "L_%s_%d" prefix !index);;

let dot_file_of_arrows_and_nodes arrows nodes output_file =
  let arrows = remove_duplicates arrows
  and nodes = remove_duplicates nodes in
  let graph = String.concat "\n" (nodes @ arrows) in
  let graph = 
    "digraph G {\n"
    ^ "\tnode [shape = record, fontsize = 10, fontname = Helvetica];\n"
    ^ "\trankset = equally;\n"
    ^ "\tratio = auto;\n"
    ^ graph
    ^ "\n}\n" in
  string_to_file output_file graph;;

module type VISUALIZE_SEXPR = sig
  val search_constant : 'a -> ('a * 'b * 'c) list -> 'c option
  val insert_sexpr_min :
    (sexpr * string * string) list ->
    sexpr -> string * (sexpr * string * string) list
  val insert_sexpr_max :
    (sexpr * string * string) list ->
    sexpr -> string * (sexpr * string * string) list
  val dot_of_sexpr_min :
    (sexpr * string * string) list ->
    sexpr -> string list * string * (sexpr * string * string) list
  val dot_of_sexpr_max :
    (sexpr * string * string) list ->
    sexpr -> string list * string * (sexpr * string * string) list
  val dot_file_of_sexpr_min : string -> string -> unit
  val dot_file_of_sexpr_max : string -> string -> unit
end;;

let sanitize_symbol str =
  String.concat ""
    (List.map
       (function
        | '<' -> "\\<"
        | '>' -> "\\>"
        | ch -> string_of_list [ch])
       (list_of_string str));;

module Visualize_Sexpr : VISUALIZE_SEXPR = struct
  let make_void_label = make_make_label "void";;
  let make_nil_label = make_make_label "nil";;
  let make_false_label = make_make_label "boolean_false";;
  let make_true_label = make_make_label "boolean_true";;
  let make_char_label = make_make_label "char";;
  let make_string_label = make_make_label "string";;
  let make_symbol_label = make_make_label "symbol";;
  let make_number_label = make_make_label "number";;
  let make_vector_label = make_make_label "vector";;
  let make_pair_label = make_make_label "pair";;

  let string_of_char = function
    | ' ' -> "space"
    | '\n' -> "newline"
    | '\r' -> "return"
    | '\t' -> "tab"
    | '\\' -> "backslash"
    | '\"' -> "dquote"
    | '\000' -> "nul"
    | '\007' -> "bell"
    | '\008' -> "backspace"
    | '\012' -> "page"
    | ch when ch < ' ' -> Printf.sprintf "0x%02x" (int_of_char ch)
    | ch -> Printf.sprintf "'%c'" ch;;

  let sanitize_string str =
    String.concat ""
      (List.map
         (function
          | '\\' -> "\\\\"
          | '\"' -> "\\\""
          | '\n' -> "\\n"
          | '\t' -> "\\t"
          | '\r' -> "\\r"
          | '\012' -> "\\f"
          | ch when ch < ' ' -> Printf.sprintf "\\x%02x;" (int_of_char ch)
          | ch -> string_of_list [ch])
         (list_of_string str));;

  let const_repr sexpr =
    let str_sexpr = Printf.sprintf "%a" sprint_sexpr sexpr in
    match sexpr with
    | ScmVoid ->
       let label = make_void_label () in
       (sexpr,
        Printf.sprintf
          "\t%s [label = \"Void\"];"
          label, label)
    | ScmNil ->
       let label = make_nil_label () in
       (sexpr, Printf.sprintf "\t%s [label = \"Nil\"];" label, label)
    | ScmBoolean _ ->
       let label = make_false_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Boolean|{%s}}\"];" label str_sexpr,
        label)
    | ScmChar _ ->
       let label = make_char_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Char|{%s}}\"];"
          label str_sexpr,
        label)
    | ScmString _ ->
       let label = make_string_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{String|{%s}}\"];"
          label str_sexpr,
        label)
    | ScmSymbol sym ->
       let label = make_symbol_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Symbol|{%s}}\"];"
          label (sanitize_symbol sym),
        label)
    | ScmNumber (ScmInteger _) ->
       let label = make_number_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Integer|{%s}}\"];" label str_sexpr,
        label)
    | ScmNumber (ScmFraction _) ->
       let label = make_number_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Fraction|{%s}}\"];"
          label str_sexpr,
        label)
    | ScmNumber (ScmReal _) ->
       let label = make_number_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Real|{%s}}\"];" label str_sexpr,
        label)
    | ScmVector s ->
       let label = make_vector_label () in
       let size = List.length s in
       let cells = iota size in
       let cells = List.map
                     (fun i -> Printf.sprintf "<%d>%d" i i)
                     cells in
       let cells = split_to_sublists 5 cells in
       let cells =
         String.concat "|"
           (List.map
              (fun line_j -> Printf.sprintf "{%s}" (String.concat "|" line_j))
              cells) in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Vector|%s}\"];" label cells,
        label)
    | ScmPair (car, cdr) ->
       let label = make_pair_label () in
       (sexpr,
        Printf.sprintf "\t%s [label = \"{Pair|{<car>car|<cdr>cdr}}\"];" label,
        label);;

  let rec search_constant sexpr = function
    | [] -> None
    | (sexpr', _repr, label) :: _ when sexpr = sexpr' -> Some label
    | _ :: dict -> search_constant sexpr dict;;

  let insert_sexpr_min dict sexpr =
    match (search_constant sexpr dict) with 
    | None ->
       let ((_, _, label) as record) = const_repr sexpr in
       (label, record :: dict)
    | Some label -> (label, dict);;

  let insert_sexpr_max dict sexpr =
    let ((_, _, label) as record) = const_repr sexpr in
    (label, record :: dict);;

  let make_dot_of_sexpr insert =
    let rec run dict sexpr = match sexpr with 
      | ScmVoid | ScmNil | ScmBoolean _ | ScmChar _ 
        | ScmString _ | ScmSymbol _ | ScmNumber _ ->
         let (label, dict) = insert dict sexpr in
         ([], label, dict)
      | ScmPair (car, cdr) ->
         let (car_edges, car_label, dict) = run dict car in
         let (cdr_edges, cdr_label, dict) = run dict cdr in
         let (pair_label, dict) = insert dict sexpr in
         (car_edges @ cdr_edges @
            [Printf.sprintf "%s:car -> %s [arrowtail=dot];"
               pair_label car_label;
             Printf.sprintf "%s:cdr -> %s [arrowtail=dot];"
               pair_label cdr_label],
          pair_label,
          dict)
      | ScmVector sexprs ->
         let (edges, nodes, dict) = 
           List.fold_left
             (fun (edges, nodes, dict) sexpr ->
               let (edges', node, dict) = run dict sexpr in
               (edges @ edges', nodes @ [node], dict))
             ([], [], dict)
             sexprs in
         let (node, dict) = insert dict sexpr in
         let edges' =
           List.map2
             (fun j node_j ->
               Printf.sprintf
                 "%s:%d -> %s [arrowtail=dot];"
                 node j node_j)
             (iota (List.length sexprs))
             nodes in
         (edges @ edges', node, dict)
    in run;;

  let dot_of_sexpr_min = make_dot_of_sexpr insert_sexpr_min;;
  let dot_of_sexpr_max = make_dot_of_sexpr insert_sexpr_max;;

  let make_dot_file_of_sexpr dot_of_sexpr str output_file =
    let (arrows, node, dict) = dot_of_sexpr [] (Reader.nt_sexpr str 0).found in
    let nodes = List.map (fun (_sexpr, node, label) -> node) dict in
    dot_file_of_arrows_and_nodes arrows nodes output_file;;

  let dot_file_of_sexpr_min = make_dot_file_of_sexpr dot_of_sexpr_min;;
  let dot_file_of_sexpr_max = make_dot_file_of_sexpr dot_of_sexpr_max;;

end;; (* of struct Visualize_Sexpr *)

module type VISUALIZE_EXPR = sig
  val dot_file_of_expr : string -> string -> unit
end;;

module Visualize_Expr : VISUALIZE_EXPR = struct
  let rec collect_constants = 
    let rec run = function
      | ScmConst sexpr -> [sexpr]
      | ScmVarGet _ -> []
      | ScmIf (test, dit, dif) -> (run test) @ (run dit) @ (run dif)
      | ScmSeq exprs 
        | ScmOr exprs -> List.concat (List.map run exprs)
      | ScmVarSet (_, expr) -> run expr
      | ScmVarDef (_, expr) -> run expr
      | ScmLambda (_, _, expr) -> run expr
      | ScmApplic (proc, args) ->
         (run proc) @ (List.concat (List.map run args))
    in
    fun expr -> run expr;;

  let make_const_label = make_make_label "ScmConst";;
  let make_var_get_label = make_make_label "ScmVarGet";;
  let make_if_label = make_make_label "ScmIf";;
  let make_var_set_label = make_make_label "ScmVarSet";;
  let make_var_def_label = make_make_label "ScmVarDef";;
  let make_lambda_label = make_make_label "ScmLambda";;
  let make_applic_label = make_make_label "ScmApplic";;
  let make_seq_label = make_make_label "ScmSeq";;

  let dot_file_of_expr =
    let rec run dict = function
      | ScmConst sexpr ->
         let label = make_const_label () in
         let node =
           match (Visualize_Sexpr.search_constant sexpr dict) with
           | Some label -> label
           | None -> assert false in
         let node' = Printf.sprintf "%s [label = \"ScmConst\"];" label in
         let arrow' = Printf.sprintf "%s -> %s [arrowtail=dot];" label node in
         ([arrow'], label, [node'])
      | ScmVarGet (Var name) ->
         let label = make_var_get_label () in
         let node =
           Printf.sprintf
             "%s [label = \"{ScmVarGet|%s}\"]"
             label (sanitize_symbol name) in
         ([], label, [node])
      | ScmIf (test, dit, dif) ->
         let label = make_if_label () in
         let (test_arrows, test_label, test_nodes) = run dict test in
         let (dit_arrows, dit_label, dit_nodes) = run dict dit in
         let (dif_arrows, dif_label, dif_nodes) = run dict dif in
         let node =
           Printf.sprintf
             "%s [label = \"{ScmIf|{<test>test|<then>then|<else>else}}\"];"
             label in
         let arrows =
           [Printf.sprintf "%s:test -> %s [arrowtail=dot];" label test_label;
            Printf.sprintf "%s:then -> %s [arrowtail=dot]" label dit_label;
            Printf.sprintf "%s:else -> %s [arrowtail=dot]" label dif_label] in
         let arrows = test_arrows @ dit_arrows @ dif_arrows @ arrows in
         let nodes = test_nodes @ dit_nodes @ dif_nodes @ [node] in
         (arrows, label, nodes)
      | ScmSeq exprs ->
         let label = make_seq_label () in
         let count = List.length exprs in
         let ns = iota count in
         let cells = List.map
                       (fun j -> Printf.sprintf "<%d>E%d" j j)
                       ns in
         let cells = split_to_sublists 5 cells in
         let cells =
           String.concat "|"
             (List.map
                (fun line_j -> Printf.sprintf "{%s}" (String.concat "|" line_j))
                cells) in
         let node =
           Printf.sprintf
             "\t%s [label = \"{ScmSeq|%s}\"];"
             label cells in
         let (exprs_arrows, exprs_labels, exprs_nodes) =
           List.fold_left
             (fun (arrows, labels, nodes) expr ->
               let (expr_arrows, expr_label, expr_nodes) = run dict expr in
               (expr_arrows @ arrows,
                labels @ [expr_label],
                expr_nodes @ nodes))
             ([], [], [])
             exprs in
         let arrows =
           List.map2
             (fun j arg_j ->
               Printf.sprintf
                 "\t%s:%d -> %s [arrowtail=dot];"
                 label j arg_j)
             ns
             exprs_labels in
         (exprs_arrows @ arrows, label, node :: exprs_nodes)
      | ScmOr exprs ->
         let label = make_seq_label () in
         let count = List.length exprs in
         let ns = iota count in
         let cells = List.map
                       (fun j -> Printf.sprintf "<%d>E%d" j j)
                       ns in
         let cells = split_to_sublists 5 cells in
         let cells =
           String.concat "|"
             (List.map
                (fun line_j -> Printf.sprintf "{%s}" (String.concat "|" line_j))
                cells) in
         let node =
           Printf.sprintf
             "\t%s [label = \"{ScmOr|%s}\"];"
             label cells in
         let (exprs_arrows, exprs_labels, exprs_nodes) =
           List.fold_left
             (fun (arrows, labels, nodes) expr ->
               let (expr_arrows, expr_label, expr_nodes) = run dict expr in
               (expr_arrows @ arrows,
                labels @ [expr_label],
                expr_nodes @ nodes))
             ([], [], [])
             exprs in
         let arrows =
           List.map2
             (fun j arg_j ->
               Printf.sprintf
                 "\t%s:%d -> %s [arrowtail=dot];"
                 label j arg_j)
             ns
             exprs_labels in
         (exprs_arrows @ arrows, label, node :: exprs_nodes)
      | ScmVarSet (Var name, expr) ->
         let label = make_var_set_label () in
         let (expr_arrows, expr_label, expr_nodes) = run dict expr in
         let node =
           Printf.sprintf
             "%s [label = \"{ScmVarSet|{%s|<expr> expr}}\"];"
             label (sanitize_symbol name) in
         let arrow =
           Printf.sprintf "%s:expr -> %s [arrowtail=dot];" label expr_label in
         (arrow :: expr_arrows, label, node :: expr_nodes)
      | ScmVarDef (Var name, expr) ->
         let label = make_var_def_label () in
         let (expr_arrows, expr_label, expr_nodes) = run dict expr in
         let node =
           Printf.sprintf
             "%s [label = \"{ScmVarDef|{%s|<expr> expr}}\"];"
             label (sanitize_symbol name) in
         let arrow =
           Printf.sprintf "%s:expr -> %s [arrowtail=dot];" label expr_label in
         (arrow :: expr_arrows, label, node :: expr_nodes)
      | ScmLambda (params, lambda_kind, body) ->
         let label = make_lambda_label () in
         let kind = match lambda_kind with
           | Simple -> "Simple"
           | Opt v -> Printf.sprintf "Opt|%s" (sanitize_symbol v) in
         let params_str =
           String.concat "|"
             (List.map sanitize_symbol params) in
         let node = match params with
           | [] -> Printf.sprintf
                    "\t%s [label = \"{ScmLambda|{%s}|<body>Body}\"];"
                    label kind
           | _ -> Printf.sprintf
                   "\t%s [label = \"{ScmLambda|{%s|%s}|<body>Body}\"];"
                   label params_str kind in
         let (body_arrows, body_label, body_nodes) = run dict body in
         let arrow =
           Printf.sprintf
             "\t%s:body -> %s [arrowtail=dot];" label body_label in
         (arrow :: body_arrows, label, node :: body_nodes)
      | ScmApplic (proc, args) ->
         let label = make_applic_label () in
         let count = List.length args in
         let ns = iota count in
         let cells = "<proc>Proc" ::
                       List.map
                         (fun j -> Printf.sprintf "<%d>A%d" j j)
                         ns in
         let cells = split_to_sublists 6 cells in
         let cells =
           String.concat "|"
             (List.map
                (fun line_j -> Printf.sprintf "{%s}" (String.concat "|" line_j))
                cells) in
         let node =
           Printf.sprintf
             "\t%s [label = \"{ScmApplic|%s}\"];"
             label cells in
         let (proc_arrows, proc_label, proc_nodes) = run dict proc in
         let (args_arrows, args_labels, args_nodes) =
           List.fold_left
             (fun (arrows, labels, nodes) arg ->
               let (arg_arrows, arg_label, arg_nodes) = run dict arg in
               (arrows @ arg_arrows, labels @ [arg_label], nodes@ arg_nodes))
             ([], [], [])
             args in
         let arrows =
           (Printf.sprintf
              "\t%s:proc -> %s [arrowtail=dot];" label proc_label) ::
             (List.map2
                (fun j arg_j ->
                  Printf.sprintf
                    "\t%s:%d -> %s [arrowtail=dot];"
                    label j arg_j)
                ns
                args_labels) in
         (proc_arrows @ args_arrows @ arrows,
          label,
          node :: (proc_nodes @ args_nodes))
    in fun str output_file ->
       let exprs =
         List.map
           Tag_Parser.tag_parse
           (PC.plus Reader.nt_sexpr str 0).found in
       let constants =
         remove_duplicates
           (List.fold_left
              (fun consts expr -> consts @ (collect_constants expr))
              []
              exprs) in
       let (arrows, dict) =
         List.fold_left
           (fun (arrows, dict) c ->
             let (arrows', _, dict) =
               Visualize_Sexpr.dot_of_sexpr_min dict c in
             (arrows @ arrows', dict))
           ([], [])
           constants in
       let (arrows', nodes') =
         List.fold_left
           (fun (arrows, nodes) expr ->
             let (arrows', label', nodes') = run dict expr in
             (arrows @ arrows', nodes @ nodes'))
           ([], [])
           exprs in
       let nodes = List.map (fun (_, node, _) -> node) dict in
       dot_file_of_arrows_and_nodes
         (remove_duplicates (arrows @ arrows'))
         (remove_duplicates (nodes @ nodes'))
         output_file;;

end;; (* of module Visualize_Expr *)

let dot_of_expr' =
  let rec run = function
    | ScmConst' sexpr ->
       raise (X_not_yet_implemented "dot of const'")
    | ScmVarGet' (Var' (name, Free)) ->
       raise (X_not_yet_implemented "dot of var' free")
    | ScmVarGet' (Var' (name, Param minor)) ->
       raise (X_not_yet_implemented "dot of var' param")
    | ScmVarGet' (Var' (name, Bound (major, minor))) ->
       raise (X_not_yet_implemented "dot of var' bound")
    | ScmIf' (test, dit, dif) ->
       raise (X_not_yet_implemented "dot of if'")
    | ScmSeq' exprs' ->
       raise (X_not_yet_implemented "dot of seq'")
    | ScmOr' exprs' ->
       raise (X_not_yet_implemented "dot of or'")
    | ScmVarSet' (Var' (name, Free), expr') ->
       raise (X_not_yet_implemented "dot of var' free set")
    | ScmVarSet' (Var' (name, Param minor), expr') ->
       raise (X_not_yet_implemented "dot of var' param set")
    | ScmVarSet' (Var' (name, Bound (major, minor)), expr') ->
       raise (X_not_yet_implemented "dot of var' bound set")
    | ScmVarDef' (Var' (name, Free), expr') ->
       raise (X_not_yet_implemented "dot of var' free def")
    | ScmVarDef' (Var' (name, Param minor), expr') ->
       raise (X_not_yet_implemented "dot of var' param def")
    | ScmVarDef' (Var' (name, Bound (major, minor)), expr') ->
       raise (X_not_yet_implemented "dot of var' bound def")
    | ScmBox' (Var' (name, Param minor)) ->
       raise (X_not_yet_implemented "dot of var' param box")
    | ScmBox' _ -> raise (X_not_yet_implemented "dot of var' any box")
    | ScmBoxGet' (Var' (name, Param minor)) ->
       raise (X_not_yet_implemented "dot of boxget' param")
    | ScmBoxGet' (Var' (name, Bound (major, minor))) ->
       raise (X_not_yet_implemented "dot of boxget' bound")
    | ScmBoxGet' _ -> raise (X_not_yet_implemented "dot of boxget' any")
    | ScmBoxSet' (Var' (name, Param minor), body) ->
       raise (X_not_yet_implemented "dot of boxset' param")
    | ScmBoxSet' (Var' (name, Bound (major, minor)), body) ->
       raise (X_not_yet_implemented "dot of boxset' bound")
    | ScmBoxSet' _ -> raise (X_not_yet_implemented "dot of boxset' any")
    | ScmLambda' (params, Simple, body) ->
       raise (X_not_yet_implemented "dot of lam' simple")
    | ScmLambda' (params, Opt opt, body) ->
       raise (X_not_yet_implemented "dot of lam' opt")
    | ScmApplic' (proc, args, Non_Tail_Call) ->
       raise (X_not_yet_implemented "dot of app' non-tail-call")
    | ScmApplic' (proc, args, Tail_Call) ->
       raise (X_not_yet_implemented "dot of app' tail-call")
  in fun expr' -> raise (X_not_yet_implemented "dot of expr' body");;

(* *)

let show_all str =
  (Visualize_Sexpr.dot_file_of_sexpr_max str
     "/home/gmayer/work/lang/ocaml/compiler/visualization/test-sexpr-max.dot";
   Visualize_Sexpr.dot_file_of_sexpr_min str
     "/home/gmayer/work/lang/ocaml/compiler/visualization/test-sexpr-min.dot"; 
   Visualize_Expr.dot_file_of_expr str
     "/home/gmayer/work/lang/ocaml/compiler/visualization/test-expr.dot";
   let _ = Sys.command "cd /home/gmayer/work/lang/ocaml/new-compiler/visualization; make test-sexpr-max.pdf test-sexpr-min.pdf test-expr.pdf; okular test-sexpr-max.pdf; okular test-sexpr-min.pdf; okular test-expr.pdf" in
   ());;
