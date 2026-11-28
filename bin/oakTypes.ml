type t =
  | Var of int
  | Int
  | Float
  | Bool
  | Char
  | String
  | Arrow of t * t
  | Scheme of int * t

let rec pp fmt typ =
  (match typ with
  | Var n -> Format.fprintf fmt "(Var %d)" n
  | Int -> Format.fprintf fmt "Int"
  | Float -> Format.fprintf fmt "Float"
  | Bool -> Format.fprintf fmt "Bool"
  | Char -> Format.fprintf fmt "Char"
  | String -> Format.fprintf fmt "String"
  | Arrow (src, dest) ->
    Format.fprintf fmt "@[<hov>";
    Format.fprintf fmt "(%a -> %a)"
      pp src pp dest;
    Format.fprintf fmt "@]"
  | Scheme (n, typ) -> Format.fprintf fmt "forall.(%d) %a" n pp typ)
      
let show typ =
  Format.asprintf "%a" pp typ
  
(* Must be fixed when working in concurrent context *)
let x = ref 0

let gen () =
  x := !x + 1;
  !x
  
let gen_var () =
  let num = gen () in
  Var num