use std::sync::Arc;

use formality_core::{id, term};

use crate::grammar::{
    AdtId, Binder, FieldName, Lt, Parameter, RefKind, ScalarId, TraitId, Ty, ValueId, WhereClause,
};

mod parse_expr;

id!(LabelId, regex = "'[a-zA-Z_][a-zA-Z0-9_]*");

#[term($id :)]
pub struct Label {
    pub id: LabelId,
}

#[term($?label { $*stmts })]
pub struct Block {
    pub label: Option<Label>,
    pub stmts: Vec<Stmt>,
}

impl Block {
    // Used as the default else branch.
    pub fn empty() -> Self {
        Self {
            label: None,
            stmts: vec![],
        }
    }
}

/// `42_u32`
///
/// A scalar literal.
#[term($value _ $ty)]
#[customize(parse, debug)]
pub struct Literal {
    pub value: IntegerValue,
    pub ty: ScalarId,
}

#[term]
pub enum IntegerValue {
    #[grammar($v0)]
    Signed(i128),
    #[grammar($v0)]
    Unsigned(u128),
}

/// An optional initializer expression, parsed as `= $expr`.
#[term(= $expr)]
pub struct Init {
    pub expr: Expr,
}

/// The `else` branch of an `if` statement, parsed as `else $block`.
/// When absent, defaults to an empty block.
#[term(else $block)]
pub struct ElseBlock {
    pub block: Block,
}

impl Default for ElseBlock {
    fn default() -> Self {
        Self {
            block: Block::empty(),
        }
    }
}

/// The trait bound tested by a branch specialization.
#[term]
pub enum IfImplsBound {
    #[grammar($v0 : $v1 $<?v2>)]
    Trait(Ty, TraitId, Vec<Parameter>),
    #[grammar(for $v0)]
    ForAll(Arc<Binder<IfImplsBound>>),
}

impl IfImplsBound {
    pub fn where_clause(&self) -> WhereClause {
        match self {
            Self::Trait(ty, id, args) => {
                WhereClause::IsImplemented(ty.clone(), id.clone(), args.clone())
            }
            Self::ForAll(binder) => WhereClause::ForAll(Arc::new(binder.map(|b| b.where_clause()))),
        }
    }
}

/// A statement within a block.
#[term]
pub enum Stmt {
    /// `let id: ty = expr;` or `let 'a: id: ty = expr;` or `let id: ty;`
    ///
    /// Bind a variable, optionally with an initializer.
    /// If no label is given, the variable is bound in the innermost
    /// enclosing block. If a label is given, the variable is bound
    /// in the named block and dropped when that block exits.
    /// If no initializer is given, the variable is uninitialized
    /// and must be assigned before use.
    #[grammar(let $?label $id : $ty $?init ;)]
    Let {
        label: Option<Label>,
        id: ValueId,
        ty: Ty,
        init: Option<Init>,
    },

    #[grammar(if impls $condition $then_block $?else_block)]
    IfImpls {
        condition: IfImplsBound,
        then_block: Block,
        else_block: ElseBlock,
    },

    /// `if condition { then }` or `if condition { then } else { else }`
    ///
    /// Conditional statement. The else branch is optional; when absent it behaves like an empty block
    #[grammar(if $condition $then_block $?else_block)]
    If {
        condition: Expr,
        then_block: Block,
        else_block: ElseBlock,
    },

    /// `expr;`
    ///
    /// Evaluate an expression as a statement (discards the result).
    #[grammar($expr ;)]
    Expr { expr: Expr },

    /// `label: loop { body }` or `loop { body }`
    ///
    /// A loop. The optional label can be targeted by break/continue.
    #[grammar($?label loop $body)]
    Loop { label: Option<Label>, body: Block },

    /// `break label;`
    ///
    /// Break out of the labeled block or loop.
    #[grammar(break $label ;)]
    Break { label: LabelId },

    /// `continue label;`
    ///
    /// Jump to the top of the labeled loop.
    #[grammar(continue $label ;)]
    Continue { label: LabelId },

    /// `return expr;`
    ///
    /// Return from the current function.
    #[grammar(return $expr ;)]
    Return { expr: Expr },

    /// `{ stmts }`
    ///
    /// A nested block. Creates a new scope; locals declared
    /// inside are dropped when the block exits.
    #[cast]
    Block(Block),

    /// `exists<'a, 'b> { stmts }`
    ///
    /// Introduce existential variables (e.g., lifetime inference variables)
    /// over a block of statements.
    #[grammar(exists $binder)]
    Exists { binder: Binder<Block> },

    /// `println!(expr);`
    ///
    /// Print a value to stdout (for testing).
    #[grammar(println ! ( $expr ) ;)]
    Print { expr: Expr },
}

#[term]
pub enum Expr {
    /// Group a value expression without changing its meaning.
    /// Parenthesized places are handled by `PlaceExpr::Parens`.
    #[grammar(($v0))]
    #[reject(Expr::Place(_))]
    Parens(Arc<Expr>),

    /// `place = expr`
    ///
    /// Assign a value to a place expression. Evaluates to `()`.
    /// The left-hand side must be a place expression (variable, deref, field).
    #[grammar($place = $expr)]
    #[precedence(0, right)]
    Assign { place: PlaceExpr, expr: Arc<Expr> },

    /// `place op= rhs`
    ///
    /// Compound assignment. Evaluates to `()`.
    #[grammar($place $op = $rhs)]
    #[precedence(0, right)]
    AssignOp {
        place: PlaceExpr,
        op: BinOpKind,
        rhs: Arc<Expr>,
    },

    /// `call callee<tys>(args)`
    ///
    /// Call a function. The callee is a named function reference.
    /// Returns the call's result as a value.
    #[grammar($callee ($,args))]
    // Restrict the callee without restricting precedence inside the arguments.
    #[reject(Expr::Assign { .. }, _)]
    #[reject(Expr::AssignOp { .. }, _)]
    #[reject(Expr::BitOr { .. }, _)]
    #[reject(Expr::BitXor { .. }, _)]
    #[reject(Expr::BitAnd { .. }, _)]
    #[reject(Expr::BinOp { .. }, _)]
    #[reject(Expr::Compare { .. }, _)]
    #[reject(Expr::Mul { .. }, _)]
    #[reject(Expr::Div { .. }, _)]
    #[reject(Expr::Rem { .. }, _)]
    Call { callee: Arc<Expr>, args: Vec<Expr> },

    #[cast]
    Literal(Literal),

    /// `true`
    #[grammar(true)]
    True,

    /// `false`
    #[grammar(false)]
    False,

    /// `&'lt expr` or `&'lt mut expr`
    ///
    /// Create a reference. The operand must be a place expression.
    #[grammar(& $lt $?kind $place)]
    Ref {
        kind: RefKind,
        lt: Lt,
        place: PlaceExpr,
    },

    /// A place expression used as a value.
    #[cast]
    Place(PlaceExpr),

    #[grammar($id::<$,args>)]
    Turbofish { id: ValueId, args: Vec<Parameter> },

    /// `$adt_id { exprs }`
    ///
    /// Construct an aggregate (struct) value.
    #[grammar($adt_id $?turbofish { $,field_exprs })]
    Struct {
        field_exprs: Vec<FieldExpr>,
        adt_id: AdtId,
        turbofish: Turbofish,
    },

    /// `lhs | rhs`
    ///
    /// Bitwise OR of two integers. Binds more loosely than XOR,
    /// so `a | b ^ c` means `a | (b ^ c)`.
    #[grammar($lhs | $rhs)]
    #[precedence(2)]
    BitOr { lhs: Arc<Expr>, rhs: Arc<Expr> },

    /// `lhs ^ rhs`
    ///
    /// Bitwise XOR of two integers. Binds more loosely than the
    /// arithmetic operators, so `a ^ b + c` means `a ^ (b + c)`.
    #[grammar($lhs ^ $rhs)]
    #[precedence(3)]
    BitXor { lhs: Arc<Expr>, rhs: Arc<Expr> },

    /// `lhs & rhs`
    ///
    /// Bitwise AND of two integers. Binds more tightly than XOR but more
    /// loosely than the arithmetic operators, so `a ^ b & c + d` means
    /// `a ^ (b & (c + d))`.
    #[grammar($lhs & $rhs)]
    #[precedence(4)]
    BitAnd { lhs: Arc<Expr>, rhs: Arc<Expr> },

    #[grammar($lhs $op $rhs)]
    #[precedence(5)]
    #[reject(_, BinOpKind::Mul, _)]
    #[reject(_, BinOpKind::Div, _)]
    #[reject(_, BinOpKind::Rem, _)]
    #[reject(_, BinOpKind::BitOr, _)]
    #[reject(_, BinOpKind::BitXor, _)]
    #[reject(_, BinOpKind::BitAnd, _)]
    BinOp {
        lhs: Arc<Expr>,
        op: BinOpKind,
        rhs: Arc<Expr>,
    },

    // Arithmetic and bitwise operations come before comparisons. Comparisons cannot be chained.
    #[grammar($lhs $op $rhs)]
    #[precedence(1, none)]
    Compare {
        lhs: Arc<Expr>,
        op: CompareOp,
        rhs: Arc<Expr>,
    },

    // Multiplication comes before addition.
    #[grammar($lhs * $rhs)]
    #[precedence(6)]
    Mul { lhs: Arc<Expr>, rhs: Arc<Expr> },

    // Division comes before addition and subtraction.
    #[grammar($lhs / $rhs)]
    #[precedence(6)]
    Div { lhs: Arc<Expr>, rhs: Arc<Expr> },

    // Remainder has the same precedence as multiplication.
    #[grammar($lhs % $rhs)]
    #[precedence(6)]
    Rem { lhs: Arc<Expr>, rhs: Arc<Expr> },
}

// ANCHOR: PlaceExpr
#[term]
pub enum PlaceExpr {
    /// `x`
    ///
    /// A variable reference. Whether this is a place (lvalue) or
    /// value (rvalue) depends on context: place on the left of `=`
    /// or as operand of `&`, value everywhere else.
    #[cast]
    Var(ValueId),

    /// `* expr`
    ///
    /// Dereference. Like `Var`, place vs value depends on context.
    #[grammar(* $prefix)]
    Deref { prefix: Arc<PlaceExpr> },

    /// `( expr )`
    ///
    /// Parenthesized expression, needed so users can write `(*x).field`.
    #[grammar(($v0))]
    Parens(Arc<PlaceExpr>),

    /// `expr . field`
    ///
    /// Field projection. Like `Var`, place vs value depends on context.
    #[grammar($prefix . $field_name)]
    #[reject(PlaceExpr::Deref { .. }, _)]
    Field {
        prefix: Arc<PlaceExpr>,
        field_name: FieldName,
    },
}
// ANCHOR_END: PlaceExpr

impl PlaceExpr {
    pub fn is_prefix_of(&self, other: &PlaceExpr) -> bool {
        other.all_prefixes().contains(&self)
    }

    pub fn all_prefixes(&self) -> Vec<&PlaceExpr> {
        let mut result = vec![self];
        let mut current = self;
        while let Some(prefix) = current.prefix() {
            result.push(prefix);
            current = prefix;
        }
        result
    }

    pub fn prefix(&self) -> Option<&PlaceExpr> {
        match self {
            PlaceExpr::Var(_) => None,
            PlaceExpr::Deref { prefix } => Some(prefix),
            PlaceExpr::Field {
                prefix,
                field_name: _,
            } => Some(prefix),
            PlaceExpr::Parens(place_expr) => Some(place_expr),
        }
    }
}

/// A named reference to a function or associated function.
#[term($name: $value)]
pub struct FieldExpr {
    pub name: FieldName,
    pub value: Expr,
}

#[term(::$<parameters>)]
#[derive(Default)]
pub struct Turbofish {
    pub parameters: Vec<Parameter>,
}

/// A named reference to a function or associated function.
#[term]
pub enum FnName {
    #[grammar($v0)]
    FreeId(ValueId),

    #[grammar(<$ty as $trait_id>::$id)]
    QualifiedId {
        ty: Ty,
        trait_id: TraitId,
        id: ValueId,
    },
}

#[term]
pub enum BinOpKind {
    #[grammar(+)]
    Add,
    #[grammar(-)]
    Sub,
    #[grammar(*)]
    Mul,
    #[grammar(/)]
    Div,
    #[grammar(%)]
    Rem,
    #[grammar(|)]
    BitOr,
    #[grammar(^)]
    BitXor,
    #[grammar(&)]
    BitAnd,
}

impl BinOpKind {
    pub fn as_str(&self) -> &'static str {
        match self {
            BinOpKind::Add => "+",
            BinOpKind::Sub => "-",
            BinOpKind::Mul => "*",
            BinOpKind::Div => "/",
            BinOpKind::Rem => "%",
            BinOpKind::BitOr => "|",
            BinOpKind::BitXor => "^",
            BinOpKind::BitAnd => "&",
        }
    }
}

#[term]
pub enum CompareOp {
    #[grammar(<)]
    Lt,
    #[grammar(>)]
    Gt,
}

impl CompareOp {
    pub fn as_str(&self) -> &'static str {
        match self {
            Self::Lt => "<",
            Self::Gt => ">",
        }
    }
}
