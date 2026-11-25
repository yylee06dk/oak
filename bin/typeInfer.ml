module OT = OakTypes

type t =
  | Equality of OT.t * OT.t
  [@@deriving show]
  
exception InferError of string

let rec find_opt_srceq target list =
  List.find_opt (fun cur ->
    let Equality (src, dst) = cur in
    src = target) list
 
let rec occurs lt rt =
  match lt, rt with
  | OT.Var _, OT.Arrow (src, dest) -> 
    (occurs lt src) || (occurs lt dest)
  | OT.Var _, OT.Int | OT.Var _, OT.Float | OT.Var _, OT.Bool
  | OT.Var _, OT.Char | OT.Var _, OT.String ->
    false
  | OT.Var n, OT.Var m -> if n = m then true else false
  | _, _ -> failwith "Wrong usage of [occurs] function"


let rec resolve typ list =
  let single_step_resolve typ list = 
    match find_opt_srceq typ list with
    | Some (Equality (src, dst)) -> dst
    | None -> typ
  in
  let new_typ = 
    match typ with
    | OT.Var _ -> single_step_resolve typ list
    | OT.Arrow (s, d) -> 
      OT.Arrow (resolve s list, resolve d list)
    | _ -> typ
  in
  if typ = new_typ then new_typ else resolve new_typ list


(* The output list becomes a better refined version of constraints 
   So, this function takes a constraint, and reports if it's ill
   and adds the constraint to the given list if needed *)
let rec unify con list =
  let Equality (ltyp, rtyp) = con in
  let lt = resolve ltyp list
  and rt = resolve rtyp list in
  match lt, rt with
  | OT.Var _, _ -> 
    if occurs lt rt then raise @@ InferError "Occur Error: recursive use of type"
    else 
      begin match lt with 
      | OT.Var _ -> Equality (lt, rt) :: list
      | _ -> assert false
      end
  | _, (OT.Var _) -> unify (Equality (rt, lt)) list
  | OT.Arrow (lsrc, ldst), OT.Arrow (rsrc, rdst) ->
    let temp_list = if lsrc <> rsrc then unify (Equality (lsrc, rsrc)) list else list in
    if ldst <> rdst then unify (Equality (ldst, rdst)) temp_list
    else temp_list
  | OT.Arrow _, _ -> raise @@ InferError "Arrow type marked equal to primitive type"
  | lt, rt -> if lt = rt then list else raise @@ InferError "Two different primitive types marked as equal"
  
let type_infer constraint_list target_type =
  print_string "DEBUGGGG: { ";
  List.iter (fun elm -> print_string (show elm); print_char ' ') constraint_list; print_endline "}";
  let refined_list = List.fold_left (fun dict con -> 
    print_newline ();
    print_string "debug_unify_step: ";
    print_string "Cur constraint: "; print_endline (show con);
    print_string "Cur List: { ";
    List.iter (fun elm -> print_string (show elm); print_char ' ') dict; print_endline "}";
    print_newline ();

    unify con dict (* upgraded dictionary *)
    ) [] constraint_list
  in
  print_endline "Debug: Refined Constraints:";
  print_string "{ ";
  List.iter (fun elm -> print_string (show elm); print_char ' ') refined_list;
  print_endline "}";
  
  print_endline (OT.show target_type);
  resolve target_type refined_list
