/-
Abstract syntax tree for the Flowshot Code Mode JavaScript subset.

The subset is a pure, single-threaded slice of JavaScript supporting
object/array literals, closures, destructuring, loops, `try/catch/finally`,
template literals, optional chaining, spread, `await`, and the `codemode`
host namespace. Unsupported constructs (classes, generators, `this`, regex
literals, tagged templates, labels, bitwise/shift operators) are rejected
by the lexer or parser with line/column diagnostics.
-/

namespace Flowshot.CodeMode

/-! ## Operators -/

/-- Declaration keyword of a variable declaration. -/
inductive DeclKind where
  | cns
  | lts
  | vr
  deriving Repr, DecidableEq, Inhabited

/-- Unary operators. -/
inductive UnaryOp where
  | not
  | neg
  | pos
  | typeOf
  | void
  deriving Repr, DecidableEq, Inhabited

/-- Binary operators. -/
inductive BinOp where
  | add
  | sub
  | mul
  | div
  | mod
  | pow
  | lt
  | le
  | gt
  | ge
  | eq
  | ne
  | seq
  | sne
  | inOp
  | instOf
  deriving Repr, DecidableEq, Inhabited

/-- Short-circuit logical operators (`&&`, `||`, `??`). -/
inductive LogicalOp where
  | and
  | or
  | coal
  deriving Repr, DecidableEq, Inhabited

/-- Assignment operators. -/
inductive AssignOp where
  | asn
  | addA
  | subA
  | mulA
  | divA
  | modA
  | coalA
  | orA
  | andA
  deriving Repr, DecidableEq, Inhabited

/-- Prefix and postfix increment/decrement operators. -/
inductive UpdateOp where
  | preInc
  | preDec
  | postInc
  | postDec
  deriving Repr, DecidableEq, Inhabited

/-! ## Expressions, patterns, and statements -/

mutual
  /-- A property key in an object literal or object pattern. -/
  inductive ObjKey where
    | named (s : String)
    | computed (e : JsExpr)
    deriving Repr

  /-- An entry of an object literal: `key: value` or `...value` spread. -/
  inductive ObjProp where
    | kv (key : ObjKey) (value : JsExpr)
    | spread (value : JsExpr)
    deriving Repr

  /-- An element of an array literal: expression, `...spread`, or elided hole. -/
  inductive ArrayElem where
    | elem (e : JsExpr)
    | spread (e : JsExpr)
    | hole
    deriving Repr

  /-- An argument in a call or `new` expression: normal or `...spread`. -/
  inductive CallArg where
    | arg (e : JsExpr)
    | spread (e : JsExpr)
    deriving Repr

  /-- A binding pattern: identifier, object pattern, or array pattern. -/
  inductive Pat where
    | pident (name : String)
    | pobj (props : Array PatProp) (rest : Option Pat)
    | parr (elems : Array PatElem) (rest : Option Pat)
    deriving Repr

  /-- One property of an object pattern: `{ a, b: alias, c = 1, ...rest }`. -/
  structure PatProp where
    key : ObjKey
    pat : Pat
    default : Option JsExpr
    deriving Repr

  /-- One slot of an array pattern: `[x, , y = 1, ...rest]`. -/
  structure PatElem where
    pat : Option Pat
    default : Option JsExpr
    deriving Repr

  /-- A function: declaration, function expression, or arrow function. -/
  structure JsFn where
    name : Option String
    params : Array Param
    rest : Option Pat
    body : Array Stmt
    isAsync : Bool
    deriving Repr

  /-- A function parameter: a pattern with an optional default value. -/
  structure Param where
    pat : Pat
    default : Option JsExpr
    deriving Repr

  /-- Template literal part: literal text or a `${...}` hole. -/
  inductive TemplatePart where
    | lit (s : String)
    | hole (e : JsExpr)
    deriving Repr

  /-- Expressions. -/
  inductive JsExpr where
    | litNull
    | litUndef
    | litBool (b : Bool)
    | litNum (val : Float) (raw : String)
    | litStr (s : String)
    | template (parts : Array TemplatePart)
    | ident (name : String)
    | array (elems : Array ArrayElem)
    | object (props : Array ObjProp)
    | fn (fn : JsFn)
    | member (obj : JsExpr) (prop : String) (optional : Bool)
    | index (obj : JsExpr) (idx : JsExpr) (optional : Bool)
    | call (callee : JsExpr) (args : Array CallArg) (optional : Bool)
    | newE (callee : JsExpr) (args : Array CallArg)
    | unary (op : UnaryOp) (arg : JsExpr)
    | binary (op : BinOp) (lhs rhs : JsExpr)
    | logical (op : LogicalOp) (lhs rhs : JsExpr)
    | cond (test cons alt : JsExpr)
    | assign (op : AssignOp) (target value : JsExpr)
    | update (op : UpdateOp) (target : JsExpr)
    | seq (exprs : Array JsExpr)
    | awaitE (arg : JsExpr)
    deriving Repr

  /-- A declarator of a `const`/`let`/`var` declaration. -/
  structure Declarator where
    pat : Pat
    init : Option JsExpr
    deriving Repr

  /-- Initializer of a classic `for` statement. -/
  inductive ForInit where
    | decl (kind : DeclKind) (decls : Array Declarator)
    | expr (e : JsExpr)
    | noneI
    deriving Repr

  /-- Binding of a `catch` clause (supports optional catch binding). -/
  inductive CatchBind where
    | noneB
    | pat (p : Pat)
    deriving Repr

  /-- Loop-variable position of `for..of` / `for..in` heads. -/
  inductive LoopTarget where
    | decl (kind : DeclKind) (pat : Pat)
    | expr (e : JsExpr)
    deriving Repr

  /-- One `case` or `default` arm of a `switch` statement. -/
  inductive SwitchCase where
    | case (test : JsExpr) (body : Array Stmt)
    | default (body : Array Stmt)
    deriving Repr

  /-- Statements. -/
  inductive Stmt where
    | expr (e : JsExpr)
    | decl (kind : DeclKind) (decls : Array Declarator)
    | block (body : Array Stmt)
    | ifS (cond : JsExpr) (thenB : Stmt) (elseB : Option Stmt)
    | whileS (cond : JsExpr) (body : Stmt)
    | doWhile (body : Stmt) (cond : JsExpr)
    | forS (init : ForInit) (cond : Option JsExpr) (update : Option JsExpr) (body : Stmt)
    | forOf (target : LoopTarget) (iter : JsExpr) (body : Stmt)
    | forIn (target : LoopTarget) (obj : JsExpr) (body : Stmt)
    | switchS (disc : JsExpr) (cases : Array SwitchCase)
    | brk
    | cont
    | ret (e : Option JsExpr)
    | throwS (e : JsExpr)
    | tryS (body : Array Stmt) (catchBind : CatchBind) (catchBody : Option (Array Stmt))
        (finallyBody : Option (Array Stmt))
    | fnDecl (fn : JsFn)
    | emptyS
    deriving Repr
end

instance : Inhabited JsExpr := ⟨.litUndef⟩
instance : Inhabited Stmt := ⟨.emptyS⟩
instance : Inhabited Pat := ⟨.pident ""⟩
instance : Inhabited ObjKey := ⟨.named ""⟩
instance : Inhabited ObjProp := ⟨.kv (.named "") .litUndef⟩
instance : Inhabited ArrayElem := ⟨.hole⟩
instance : Inhabited CallArg := ⟨.arg .litUndef⟩
instance : Inhabited PatProp := ⟨{ key := .named "", pat := .pident "", default := none }⟩
instance : Inhabited PatElem := ⟨{ pat := none, default := none }⟩
instance : Inhabited Param := ⟨{ pat := .pident "", default := none }⟩
instance : Inhabited JsFn := ⟨{ name := none, params := #[], rest := none, body := #[], isAsync := false }⟩
instance : Inhabited TemplatePart := ⟨.lit ""⟩
instance : Inhabited Declarator := ⟨{ pat := .pident "", init := none }⟩
instance : Inhabited ForInit := ⟨.noneI⟩
instance : Inhabited CatchBind := ⟨.noneB⟩
instance : Inhabited LoopTarget := ⟨.expr .litUndef⟩
instance : Inhabited SwitchCase := ⟨.default #[]⟩

end Flowshot.CodeMode
