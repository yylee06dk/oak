module OT = OakTypes

type t =
  | Equality of OT.t * OT.t
  [@@deriving show]
  
exception InferError of string

let print_constraints name constraints_list =
  print_string name; print_endline " Constraints: {";
  List.iter (fun constraint_ ->
    Printf.printf "  %s\n" (show constraint_)) constraints_list;
  print_endline "}"

let rec find_opt_srceq target list =
  List.find_opt (fun cur ->
    let Equality (src, dst) = cur in
    src = target) list
 
let rec occurs lt rt =
  match lt, rt with
  | OT.Var n, OT.Scheme (m, atyp) -> 
    occurs lt atyp
  | OT.Var _, OT.Arrow (src, dest) -> 
    (occurs lt src) || (occurs lt dest)
  | OT.Var _, OT.Int | OT.Var _, OT.Float | OT.Var _, OT.Bool
  | OT.Var _, OT.Char | OT.Var _, OT.String ->
    false
  | OT.Var n, OT.Var m -> if n = m then true else false
  | _, _ -> failwith "Wrong usage of [occurs] function"


let rec resolve typ list =
  match typ with
  | OT.Var _ ->
    begin match find_opt_srceq typ list with
    | Some (Equality (s,d)) -> resolve d list
    | None -> typ
    end
  | OT.Arrow (s,d) ->
    OT.Arrow (resolve s list, resolve d list)
  | OT.Scheme (n, atyp) ->
    begin match find_opt_srceq (OT.Var n) list with
    | Some _ -> assert false
    | None -> OT.Scheme (n, resolve atyp list)
    end
  | _ -> typ


(* The output list becomes a better refined version of constraints 
   So, this function takes a constraint, and reports if it's ill
   and adds the constraint to the given list if needed *)
let rec unify con list =
  let Equality (ltyp, rtyp) = con in
  let lt = resolve ltyp list
  and rt = resolve rtyp list in
  if lt = rt then list else
  match lt, rt with
  | OT.Var _, _ -> 
    if occurs lt rt then raise @@ InferError ("Occur Error: recursive use of type" ^ " / " ^ OT.show lt ^ " / " ^ OT.show rt)
    else if lt <> rt then Equality (lt, rt) :: list else list
  | _, (OT.Var _) -> unify (Equality (rt, lt)) list
  | OT.Arrow (lsrc, ldst), OT.Arrow (rsrc, rdst) ->
    let temp_list = if lsrc <> rsrc then unify (Equality (lsrc, rsrc)) list else list in
    if ldst <> rdst then unify (Equality (ldst, rdst)) temp_list
    else temp_list
  | OT.Arrow _, _ -> raise @@ InferError "Arrow type marked equal to primitive type"
  | OT.Scheme _, _ | _, OT.Scheme _ -> list
  | lt, rt -> if lt = rt then list else raise @@ 
    InferError ("Two different primitive types marked as equal" ^ " / " ^ OT.show lt ^ " / " ^ OT.show rt)
    
let unify_list constraint_list =
  List.fold_left (fun dict con ->
    Format.printf "@[<v 2>dict: {";
    List.iter (fun (Equality (src, dst)) ->
      Format.printf "@,@[<hov 2>%a ->@ %a@]" OT.pp src OT.pp dst)
      dict;
    Format.printf "@;<0 -2>}@]@.";
    let Equality (left, right) = con in
    Format.printf "@[<hov 2>con: %a =@ %a@]@." OT.pp left OT.pp right;
    unify con dict
    |> fun x -> print_constraints "mid " x ; x
    ) [] (List.rev constraint_list)
  
let type_infer constraint_list target_type =
  print_constraints "HI" constraint_list;
  let refined_list = unify_list constraint_list in
  print_endline "refined_list: "; print_constraints "infer" refined_list;
  resolve target_type refined_list
