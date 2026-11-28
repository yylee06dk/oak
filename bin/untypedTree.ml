module Op = Operator
module OV = OakValues
module OT = OakTypes

type t =
  | Literal of OV.t
  | Identifier of string
  | BinOp of t * Op.t * t
  | VarDecl of t * OT.t option * t * t
  | RecFunc of t * (t * OT.t option) * OT.t option * t * t
  | AnonFunc of (t * OT.t option) * t
  | App of t * t
  | If of t * t * t
  | Print of t

let rec pp fmt tree =
  match tree with
  | Literal v -> Format.fprintf fmt "%a" OV.pp v
  | Identifier s -> Format.fprintf fmt "%s" s
  | BinOp (l, op, r) -> 
    Format.fprintf fmt "@[<hov 2>Bin(%a@ %a@ %a)@]"
      pp l Op.pp op pp r
  | VarDecl (name, typ, init, scope) ->
    begin match typ with
    | Some typ ->
      Format.fprintf fmt "@[<hov 2>Var(%a: %a =@ %a@ in@ %a)@]"
        pp name OT.pp typ pp init pp scope
    | None ->
      Format.fprintf fmt "@[<hov 2>Var(%a: Omit =@ %a@ in@ %a)@]"
        pp name pp init pp scope
    end
  | RecFunc (name, (arg, arg_typ), dest_typ, body, scope) ->
    begin match arg_typ, dest_typ with
    | Some x, Some y -> 
      Format.fprintf fmt "@[<hov 2>RecFun(%a@ (%a:%a):%a@ =@ %a in@ %a)@]"
        pp name pp arg OT.pp x OT.pp y pp body pp scope
    | None, Some y ->
      Format.fprintf fmt "@[<hov 2>RecFun(%a@ (%a:Omit):%a@ =@ %a in@ %a)@]"
        pp name pp arg OT.pp y pp body pp scope
    | Some x, None ->
      Format.fprintf fmt "@[<hov 2>RecFun(%a@ (%a:%a):Omit =@ %a in@ %a)@]"
        pp name pp arg OT.pp x pp body pp scope
    | None, None ->
      Format.fprintf fmt "@[<hov 2>RecFun(%a@ (%a:Omit):Omit =@ %a in@ %a)@]"
        pp name pp arg pp body pp scope
    end
  | AnonFunc ((arg, arg_typ), body) ->
    begin match arg_typ with
    | Some typ ->
      Format.fprintf fmt "@[<hov 2>Fun(%a: %a -> %a)@]"
        pp arg OT.pp typ pp body
    | None ->
      Format.fprintf fmt "@[<hov 2>Fun(%a: Omit -> %a)@]"
        pp arg pp body
    end
  | App (func, param) ->
    Format.fprintf fmt "@[<hov 2>App(%a@ %a)@]"
      pp func pp param
  | If (cond, tb, fb) ->
    Format.fprintf fmt "@[<hov 2>If(%a)@ then (%a)@ else (%a)@]"
      pp cond pp tb pp fb
  | Print expr ->
    Format.fprintf fmt "@[<hov 2>Print(%a)@]" pp expr
  
let show tree =
  Format.asprintf "%a" pp tree
