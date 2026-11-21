(*
  Arithmetic, logical, and comparison operators.
  Lives in a separate module since operators are used all around the code
*)
type t = 
  | PlusInt
  | PlusFloat
  | MinusInt
  | MinusFloat
  | MultInt
  | MultFloat
  | DivInt
  | DivFloat
  | And
  | Or
  | Eq
  | Neq
  | Great
  | Geq
  | Less
  | Leq
  [@@deriving show { with_path = false }] 
  
exception UnknownOperator of string
