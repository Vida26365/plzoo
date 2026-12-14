module Line = Zoo.Main(struct
  let name = "lin"

  type command = Syntax.toplevel_cmd

  (** The type context of globally defined values. *)
  type context = Type_checker.context

  (** The runtime environment of globally defined values. *)
  type runtime = Interpret.environment

  type environment = context * runtime


  let options = []

  let initial_environment = (Type_checker.empty, Interpret.Environment.empty)

  let file_parser = Some (fun _ lexbuf -> Parser.file Lexer.token lexbuf @ [Syntax.Quit])

  let toplevel_parser = Some (fun _ -> Parser.toplevel Lexer.token)

    let check_redefinition ~loc ctx x =
    match Type_checker.Context.find_opt x ctx with
    | Some ty -> if Type_checker.is_linear ty then
      Type_checker.linear_error ~loc "linear variable %s is redefined before it is used" x
    | _ -> ()


(* What to do in exec: *)
(* - type check *)
(* - evaluate *)
(* - return the updated environment *)
  let exec (ctx, env) = function
    | Syntax.Expr e ->
        let ty, ctx' = Type_checker.infer ctx e in
        let ty = Type_checker.substitute ty in
        let value = Interpret.interp env e in
        Zoo.print_info "%s : %s@." (Interpret.str_of_value value) (Type_checker.string_of_ltype ty) ;
        (ctx', env)

    | Syntax.Def (x, ({Zoo.loc; _} as e)) ->
        let ty, ctx' = Type_checker.infer ctx e in
        let ty = Type_checker.substitute ty in
        let v = Interpret.interp env e in
        check_redefinition ~loc ctx' x ;
        Zoo.print_info "%s : %s@." x (Type_checker.string_of_ltype ty) ;
        (Type_checker.define ctx' x ty, Interpret.define x v env)

    | Syntax.DefRec (f, a, b, ({Zoo.loc; _} as e)) ->
    (* add !(A -o B) in context and check if the function is of type !(A -o B) *)
        check_redefinition ~loc ctx f ;
        let ty, ctx1 = Type_checker.check_rec ~loc ctx f a b e in
        let ty = Type_checker.substitute ty in
        let value = Interpret.VBang (Interpret.interp env e) in
        let v = Interpret.make_rec ~loc f value in
        Zoo.print_info "%s : %s@." f (Type_checker.string_of_ltype ty) ;
        (Type_checker.define ctx1 f ty, Interpret.define f v env)

    | Syntax.Skip -> (ctx, env)

    | Syntax.Quit -> 
        Type_checker.check_all_used ctx;
        (ctx, env)


end) ;;


Line.main ()