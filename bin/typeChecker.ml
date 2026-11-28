module Op = Operator
module Utt = UntypedTree
module Tt = TypedTree
module OV = OakValues
module OT = OakTypes
module TI = TypeInfer
module Context = struct
  include Map.Make(String)
  let pp pp_value fmt env =
    Format.fprintf fmt "Context:{@[<hov>";
    iter (fun key value ->
      Format.fprintf fmt "@ %s = %a;" key pp_value value)
      env;
    Format.fprintf fmt "@] }"
    
  let show ctxt =
    Format.asprintf "%a" (pp OT.pp) ctxt
end

type t = 
  | Check of OT.t * Tt.t
  [@@deriving show]
  
type context =
  OakTypes.t Context.t

exception TypeMismatch of string

let operator_types =
  [
    (Op.PlusInt, ["int"]);
    (Op.MinusInt, ["int"]);
    (Op.MultInt, ["int"]);
    (Op.DivInt, ["int"]);
    (Op.PlusFloat, ["float"]);
    (Op.MinusFloat, ["float"]);
    (Op.MultFloat, ["float"]);
    (Op.DivFloat, ["float"]);

    (Op.And, ["bool"]);
    (Op.Or, ["bool"]);

    (Op.Eq, ["int"; "float"; "bool"; "char"; "string"]);
    (Op.Neq, ["int"; "float"; "bool"; "char"; "string"]);
    (Op.Great, ["int"; "float"; "char"; "string"]);
    (Op.Geq, ["int"; "float"; "char"; "string"]);
    (Op.Less, ["int"; "float"; "char"; "string"]);
    (Op.Leq, ["int"; "float"; "char"; "string"]);
  ]

let generate_type_mismatch op =
  let poss_types = List.assoc op operator_types in
  let errmsg = 
    Format.asprintf "%a operator's operands both should have type: %s"
      Op.pp op 
      (String.concat " or " poss_types)
  in
  TypeMismatch errmsg

let mark_one typ ltype constraints =
  if typ = ltype then constraints else TI.Equality (ltype, typ) :: constraints
  
let mark_two typ ltype rtype constraints =
  let temp_con = if typ = ltype then constraints else TI.Equality (ltype, typ) :: constraints in
  if typ = rtype then constraints
  else TI.Equality (rtype, typ) :: temp_con

(* Traverses the tree to check type correctness *)
let rec type_check =
  fun utt context constraints -> let open Utt in
  match utt with
  | Literal v ->
    OV.(match v with
    | Int n -> (Check (OT.Int, Tt.Literal v), constraints)
    | Float n -> (Check (OT.Float, Tt.Literal v), constraints)
    | Bool n -> (Check (OT.Bool, Tt.Literal v), constraints)
    | Char n -> (Check (OT.Char, Tt.Literal v), constraints)
    | String n -> (Check (OT.String, Tt.Literal v), constraints)
    | Closure (_,_,_) -> assert false)
  | Identifier i ->
    let type_found = match Context.find_opt i context with
      | Some x -> x
      | None -> failwith @@ "Unbounded variable: " ^ i ^ " in " ^ Context.show context
    in  
    (Check (type_found, Tt.Identifier i), constraints)
  | BinOp (l,op,r) ->
    let (Check (ltype, ltree), lc) = type_check l context constraints in
    let (Check (rtype, rtree), rc) = type_check r context lc in
    begin match op with
    | Op.And | Op.Or ->
      let res = Check (OT.Bool, Tt.BinOpBool (ltree, op, rtree)) in
      (match ltype, rtype with 
        | OT.Bool, OT.Bool ->
          (res, rc)
        | OT.Var _ as typ, OT.Bool | OT.Bool, (OT.Var _ as typ) ->
          (res, mark_one OT.Bool typ rc)
        | OT.Var _, OT.Var _ ->
          (res, mark_two OT.Bool ltype rtype rc)
        | _, _-> 
          raise @@ generate_type_mismatch op)
    | Op.PlusInt | Op.MinusInt | Op.MultInt | Op.DivInt ->
      let res = Check (OT.Int, Tt.BinOpInt (ltree, op, rtree)) in
      (match ltype, rtype with
        | OT.Int, OT.Int -> (res, rc)
        | OT.Var _ as typ, OT.Int | OT.Int, (OT.Var _ as typ) ->
          (res, mark_one OT.Int typ rc)
        | OT.Var _ as ltyp, (OT.Var _ as rtyp) ->
          (res, mark_two OT.Int ltyp rtyp rc)
        | _, _->
          raise @@ generate_type_mismatch op)
    | Op.PlusFloat | Op.MinusFloat | Op.MultFloat | Op.DivFloat ->
      let res = Check (OT.Float, Tt.BinOpFloat (ltree, op, rtree)) in
      (match ltype, rtype with
        | OT.Float, OT.Float -> (res, rc)
        | OT.Var _ as typ, OT.Float | OT.Float, (OT.Var _ as typ) ->
          (res, mark_one OT.Float typ rc)
        | OT.Var _ as ltyp, (OT.Var _ as rtyp) ->
          (res, mark_two OT.Float ltyp rtyp rc)
        | _, _-> 
          raise @@ generate_type_mismatch op)
    | Op.Eq | Op.Neq ->
      let res = Check (OT.Bool, Tt.BinOpBool (ltree, op, rtree)) in
      (match ltype, rtype with
        | OT.Int, OT.Int
        | OT.Float, OT.Float
        | OT.Bool, OT.Bool
        | OT.Char, OT.Char
        | OT.String, OT.String ->
          (res, rc)
        | OT.Var _ as typ, target_typ | target_typ, (OT.Var _ as typ) ->
          (res, mark_one target_typ typ rc)
        | _, _ ->
          raise @@ generate_type_mismatch op)
    | Op.Great | Op.Geq | Op.Less | Op.Leq ->
      let res = Check (OT.Bool, Tt.BinOpBool (ltree, op, rtree)) in
      (match ltype, rtype with
        | OT.Int, OT.Int
        | OT.Float, OT.Float
        | OT.Char, OT.Char
        | OT.String, OT.String ->
          (res, rc)
        | OT.Var _ as typ, target_typ | target_typ, (OT.Var _ as typ) ->
          (res, mark_one target_typ typ rc)
        | _, _ ->
          raise @@ generate_type_mismatch op)
    end
  | VarDecl (name, typ_note, init_val, scope) ->
    let name_string = 
      match name with | Utt.Identifier s -> s | _ -> failwith "Expected Identifier" 
    in
    let (Check (init_type, init_tree), ic) = type_check init_val context constraints in
    let type_note = match typ_note with | Some x -> x | None -> OT.gen_var () in
    let new_constraint = match init_type, type_note with
    | OT.Var _, _ -> mark_one type_note init_type ic
    | OT.Arrow _, OT.Var _ | OT.Scheme _, OT.Var _ -> mark_one init_type type_note ic
    | _, OT.Var _ -> mark_one init_type type_note ic
    | OT.Arrow (ls, ld), OT.Arrow (rs, rd) -> 
      mark_one rd ld (mark_one rs ls ic)
    | OT.Arrow _, OT.Scheme _ -> assert false (* Impossible for now..*)
    | OT.Scheme _, OT.Arrow _ -> assert false (* Impossible for now..*)
    | OT.Scheme _, OT.Scheme _ -> assert false (* Impossible for now..*)
    | _, _ -> if init_type <> type_note then failwith 
      ("Given value different from annotated type: " 
      ^ OT.show init_type ^ " / "
      ^ OT.show type_note ^ " / "
      ^ Tt.show init_tree)
      else ic
    in
    let new_context =
      Context.add name_string type_note context
    in
    let (Check (scope_type, scope_tree), sc) = type_check scope new_context new_constraint in
    (Check (scope_type, Tt.VarDeclCheck (name_string, init_tree, scope_tree)), sc)

  | RecFunc (name, (arg, arg_typ), dest_typ, body, scope) ->
    let (name_str, arg_name) =
      match name, arg with
      | Identifier i, Identifier a -> (i,a)
      | _ -> failwith "Expected Identifier in rec fun"
    in
    let arg_type = match arg_typ with | Some x -> x | None -> OT.gen_var () in
    let dest_type = match dest_typ with | Some x -> x | None -> OT.gen_var () in
    (* How should let poly work with recursive functions? *)
    let func_type = OT.Arrow (arg_type, dest_type) in
    let scope_context =
      Context.add name_str func_type context
    in
    let body_context =
      Context.add arg_name arg_type scope_context
    in
    let (Check (body_type, body_tree), bc) =
      type_check body body_context constraints
    in
    let (Check (scope_type, scope_tree), sc) =
      type_check scope scope_context bc
    in
    let res = Check (scope_type, Tt.RecFuncCheck (name_str, arg_name, body_tree, scope_tree)) in
    begin match body_type, dest_type with
    | Var _, Var _ -> (res, mark_one dest_type body_type sc)
    | Var _, _ -> (res, mark_one dest_type body_type sc)
    | _, Var _ -> (res, mark_one body_type dest_type sc)
    | _, _ -> 
      if body_type <> dest_type then raise @@ 
        TypeMismatch ("rec fun's type annotation doesn't match the actual type." ^ "\n"^ "Body: " ^ OT.show body_type ^ "\nDest: " ^ OT.show dest_type)
      else (res, sc)
    end
  | AnonFunc (arg, body) ->
    let (arg_name, arg_typ) =
      match fst arg with
      | Identifier i -> (i, snd arg)
      | _ -> failwith "Expected Identifier in anon fun"
    in
    let arg_type = match arg_typ with | Some x -> x | None -> OT.gen_var () in
    let new_context =
      Context.add arg_name arg_type context
    in
    let (Check (body_type, body_tree), bc) =
      type_check body new_context constraints
    in
    let func_type =
      match arg_type with
      | Var n -> OT.Scheme (n, OT.Arrow (arg_type, body_type))
      | _ -> OT.Arrow (arg_type, body_type)
    in
    (Check (func_type, Tt.AnonFuncCheck (arg_name, body_tree)), bc)
  | App (f, param) ->
    let (Check (func_type, func_tree), fc) =
      type_check f context constraints
    in
    let (Check (param_type, param_tree), pc) =
      type_check param context fc
    in
    let (constraint_arg, res_type) =
      match func_type with
      | Var _ as typ -> 
        let dest_type = OT.gen_var () in
        (mark_one (OT.Arrow (param_type, dest_type)) typ pc, dest_type)
      | OT.Arrow (src, dst) ->
        (mark_one src param_type pc, dst)
      | OT.Scheme (n, OT.Arrow (src, dst)) ->
        (pc, dst)
      | _ -> raise (TypeMismatch "Function type mismatch")
    in
    (Check (res_type, Tt.AppCheck (func_tree, param_tree)), constraint_arg)
  | If (cond, tb, fb) ->
    let (Check (cond_type, cond_tree), cc) =
      type_check cond context constraints
    in
    let constr_cond = 
      match cond_type with
      | Var _ as typ -> mark_one OT.Bool typ cc
      | OT.Bool -> cc
      | _ -> raise @@ TypeMismatch "If should have boolean typed condition"
    in
    let (Check (tb_type, tb_tree), tc) =
      type_check tb context constr_cond
    in
    let (Check (fb_type, fb_tree), fc) =
      type_check fb context tc
    in

    if tb_type = fb_type then (Check (tb_type, IfCheck (cond_tree, tb_tree, fb_tree)), fc)
    else 
      let branch_constraint = match tb_type, fb_type with
        | Var _ as unknown, target_typ | target_typ, (Var _ as unknown) -> mark_one target_typ unknown fc 
        | _, _ -> raise @@ TypeMismatch "If's both branch should have same types"
      in
      (Check (tb_type, IfCheck (cond_tree, tb_tree, fb_tree)), branch_constraint)
  | Print exp ->
    let (Check (_, exp_tree), ec) = type_check exp context constraints in
    (Check (OT.Int, PrintCheck (exp_tree)), ec)