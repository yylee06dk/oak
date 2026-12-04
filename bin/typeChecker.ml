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

let get_free_typ typ =
  let rec helper target_typ bdd free = 
    match target_typ with
    | OT.Var n -> List.find_opt (fun x -> x = n) bdd |> (function Some x -> free | None -> n :: free)
    | OT.Arrow (s,d) -> 
      let searched_dest = helper d bdd free in
      List.fold_left (fun acc elm -> 
        List.find_opt (fun x -> x = elm) searched_dest 
        |> (function Some x -> acc | None -> elm :: acc)) searched_dest @@ helper s bdd []
    | OT.Scheme (n, atyp) ->
      helper atyp (n :: bdd) free
    | _ -> free
  in
  helper typ [] [] 
  
let nondup_append l1 l2 =
  (List.filter 
    (fun elm -> match List.find_opt (fun x -> x = elm) l2 with
      | Some _ -> false | None -> true) 
    l1) @ l2
  
let get_free_ctxt context =
  Context.fold (fun key value list -> 
    let free_list = get_free_typ value in
    nondup_append free_list list
  ) context []

let fresh_scheme typ =
  let rec helper target_typ change_list =
    match target_typ with
    | OT.Scheme (old_num, atyp) ->
      let new_num = (function OT.Var n -> n | _ -> assert false) @@ OT.gen_var () in
      let new_cl = (old_num, new_num) :: change_list in

      OT.Scheme (new_num, helper atyp new_cl)
    | OT.Var n -> 
      begin match List.assoc_opt n change_list with
      | Some x -> OT.Var x
      | None -> target_typ
      end
    | OT.Arrow (s,d) ->
      OT.Arrow (helper s change_list, helper d change_list)
    | _ -> target_typ
  in
  helper typ []
  
let resolve_scheme typ =
  let rec helper typ list = 
    match typ with
    | OT.Scheme (n, atyp) ->
      let new_num = match OT.gen_var () with | OT.Var n -> n | _ -> assert false in
      helper atyp @@ (n, new_num) :: list
    | OT.Var n ->
      List.assoc_opt n list
      |> (function Some x -> OT.Var x | None -> typ)
    | OT.Arrow (s,d) ->
      OT.Arrow (helper s list, helper d list)
    | _ -> typ
  in
  helper typ []


let rec resolve_context ctxt list =
  Context.map (fun typ -> TI.resolve typ list) ctxt
  
let rec checkeq_constraints lt rt list =
  let open OT in
  match lt, rt with
  | Var n, Var m -> if n = m then (true, list) else (true, mark_one lt rt list)
  | Var _, _ -> (true, mark_one rt lt list)
  | _, Var _ -> (true, mark_one lt rt list)
  | Scheme _, _ | _, Scheme _ ->
    checkeq_constraints
      (resolve_scheme lt) (resolve_scheme rt) list
  | Arrow (ls, ld), Arrow (rs, rd) ->
    let (source_eq, sc) = checkeq_constraints ls rs list in
    let (dest_eq, dc) = checkeq_constraints ld rd sc in
    (source_eq && dest_eq, dc)
  | _, _ -> if lt = rt then (true, list) else (false, list)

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
    Context.iter (fun k v -> print_string k; print_string ": "; print_endline @@ OT.show v) context;
    let type_found = match Context.find_opt i context with
      | Some x ->
        resolve_scheme x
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
    let (Check (init_typ, init_tree), ic) = type_check init_val context constraints in
    let temp_uc = TI.unify_list ic in
    let resolved_type = TI.resolve init_typ temp_uc in
    let resolved_ctxt = resolve_context context temp_uc in
    let (init_type, nc) = match typ_note with
    | Some type_note -> (* Based on belief that type annotations cannot be a polytype *)
      let (eq, ec) = checkeq_constraints type_note resolved_type temp_uc in
      if eq then (type_note, ec) (*Currently seems that shoving in type_note instead of init_type "might" be critical *)
      else raise @@ TypeMismatch "Type annotation and init value type mimsatch"
    | None -> 
      let free_typ_list = get_free_typ resolved_type in
      let free_ctxt_list = get_free_ctxt resolved_ctxt in
      let generalize_list = List.filter (fun elm -> match List.find_opt (fun x -> x = elm) free_ctxt_list with
        | Some x -> false | None -> true) free_typ_list
      in
      (List.fold_left (fun typ num -> OT.Scheme (num, typ)) resolved_type generalize_list, temp_uc)
    in
    let new_context =
      Context.add name_string init_type context
    in
    let (Check (scope_type, scope_tree), sc) = type_check scope new_context nc in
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
    let func_type = OT.Arrow (arg_type, body_type) in
    (Check (func_type, Tt.AnonFuncCheck (arg_name, body_tree)), bc)
  | App (f, param) ->
    let (Check (func_type, func_tree), fc) =
      type_check f context constraints
    in
    let (Check (param_type, param_tree), pc) =
      type_check param context fc
    in
    let rec get_dest_type ftyp ptyp acc =
      match ftyp with
      | OT.Var _ -> 
        let dtyp = OT.gen_var () in
        (mark_one (OT.Arrow (ptyp, dtyp)) ftyp acc, dtyp)
      | OT.Arrow (src, dst) ->
        (mark_one src ptyp acc, dst)
      | OT.Scheme (n, atyp) ->
        let resolve_typ = resolve_scheme ftyp in (* Instantiation! *)
        get_dest_type resolve_typ ptyp acc
      | _ -> raise (TypeMismatch "Function type mismatch")
    in
    let (new_constraint, res_type) = get_dest_type func_type param_type pc in
    (Check (res_type, Tt.AppCheck (func_tree, param_tree)), new_constraint)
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

    let (eq, ec) = checkeq_constraints tb_type fb_type fc in
    if eq then (Check (tb_type, IfCheck (cond_tree, tb_tree, fb_tree)), ec)
    else raise @@ TypeMismatch "If's both branch should have same types"

  | Print exp ->
    let (Check (_, exp_tree), ec) = type_check exp context constraints in
    (Check (OT.Int, PrintCheck (exp_tree)), ec)