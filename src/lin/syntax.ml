

(** The type of variable names. *)
type name = string

(** Types *)
type ltype = 
  | LInt
  | LBool
  | LArr of ltype (** Array type [arr t] *)
  | LLolli of ltype * ltype (** linear function [s ⊸ t] *)
  | LAnd of ltype * ltype (** tensor (multiplicative conjunction) [s ⊗ t] *)
  | LWith of ltype * ltype (** with (additive conjunction) [s & t] *)
  | LPlus of ltype * ltype (** plus (additive disjunction) [s ⊕ t] *)
  | LBang of ltype (** bang type [!t] *)
  | A of int

type expr = expr' Zoo.located
and expr' =
  | Var of name           (** variable *)
  | Int of int            (** integer constant *)
  | Bool of bool          (** boolean constant *)

  | Times of expr * expr  (** product [e1 * e2] *)
  | Divide of expr * expr (** quotient [e1 / e2] *)
  | Mod of expr * expr    (** remainder [e1 % e2] *)
  | Plus of expr * expr   (** sum [e1 + e2] *)
  | Minus of expr * expr  (** difference [e1 - e2] *)
  | Equal of expr * expr
  | Less of expr * expr
  
  | If of expr * expr * expr (** conditional [if e1 then e2 else e3] *)
  
  | Demote of expr
  | Promote of expr

  | Pair of expr * expr   (** pair e1⊗e2  [(e1, e2)]*)
  | Split of expr * name * name * expr  (** Applies e1 and e2 to f, where e = (e_1, e2). [split e to e1 e2 in f(e1, e2)]*)

  | Fun of name * ltype * expr (** linear function [lambda x : t in e] *)
  | Apply of expr * expr  (** linear aplication [e1 e2]*)
  | Let of name * expr * expr

  | Inl of expr
  | Inr of expr
  | Match of expr * name * expr * name * expr

  | Bundle of expr * expr
  | Fst of expr
  | Snd of expr

  | Annot of expr * ltype (** type ascription [(e : t)] *)

  | Array of expr list (** array [e1, e2, e3, ... , en]*)
  | Make (** make array [ e, e, e, ... , e]*)
  | Init
  | Length (** length of array [length e]*)
  | Lookup (** lookup in array [e1[e2]]*)
  | Modify (** modify array [modify : !(Int -o (A -o A) -o A Array -o A Array)] *)
  | Update
  | Get (** [get : !(Int -o (A -o B ⊗ A) -o A Array -o B ⊗ A Array)] *) 

  | Kill of name * expr


type toplevel_cmd = 
  | Expr of expr
  | Def of name * expr
  | DefRec of name * ltype * ltype * expr
  | Skip
  | Quit