use super::*;
use crate::IdentName;
use num::BigInt;

pub type Node = Annot<NodeKind>;

#[derive(Debug, Clone, PartialEq)]
pub enum NodeKind {
    SelfValue,
    Nil,
    /// The start of a branch of a conditional `Coverage` counts the
    /// branches of (`parser::branch_bases`): no value, no code but the
    /// `Cover` of the branch's counter. The lowerer puts it only while
    /// branch coverage is set up.
    CoverBranch(crate::parser::BranchKey, u8),
    Integer(i64),
    Bignum(BigInt),
    Float(f64),
    Imaginary(NReal),
    /// Boxed: a `BigInt` pair is 64 bytes, which every `NodeKind` would
    /// otherwise be padded up to. `(numerator, denominator)`.
    Rational(Box<(BigInt, BigInt)>),
    /// Boxed for the same reason as [`NodeKind::Rational`].
    RImaginary(Box<(BigInt, BigInt)>),
    Bool(bool),
    String(String),
    Bytes(Vec<u8>),
    /// String literal whose encoding is *forced* to a specific value
    /// regardless of the source file's `# encoding:` directive.
    ///
    /// CRuby upgrades a non-UTF-8 source's string literal to UTF-8
    /// when it contains a `\u` escape (the bytes the escape produces
    /// are valid UTF-8, so the literal is no longer representable in
    /// the source encoding). Prism surfaces this via the
    /// `PM_STRING_FLAGS_FORCED_UTF8_ENCODING` flag on `StringNode`.
    /// The lowerer emits this variant only when prism flags the
    /// literal — the common case stays on `String` / `Bytes`.
    ///
    /// `(content_bytes, encoding_name)` — encoding name is one of
    /// `"UTF-8"` or `"ASCII-8BIT"`, lowercased aliases also accepted
    /// by the consumer.
    EncodedString(Vec<u8>, &'static str),
    InterpolatedString(Vec<Node>),
    Command(Box<Node>),
    /// A symbol literal's name as the source spelled it: UTF-8 text, or
    /// the raw bytes of a non-UTF-8 source (`:\x87]` in Windows-31J),
    /// which bytecodegen interns under the source encoding.
    Symbol(IdentName),
    Range {
        start: Box<Option<Node>>,
        end: Box<Option<Node>>,
        exclude_end: bool,
        is_const: bool,
    }, // start, end, exclude_end
    Array(Vec<Node>, bool),             // Vec<ELEM>, is_constant_expr
    Hash(Vec<(Node, Node)>, Vec<(usize, Node)>), // Vec<KEY, VALUE>, Vec<(# preceding pairs, SPLAT)>
    RegExp(Vec<Node>, String, bool),    // Vec<STRING>, option, is_constant_expr

    LocalVar(usize, String),
    Ident(String),
    /// `__ENCODING__` — the pseudo-variable evaluating to the `Encoding`
    /// object for the source file's encoding.
    ///
    /// Its two siblings, `__FILE__` and `__LINE__`, are folded to a
    /// `String` / `Integer` literal at parse time. `__ENCODING__` cannot
    /// be: an `Encoding` is a heap object with identity
    /// (`__ENCODING__.equal?(Encoding::UTF_8)`), so bytecodegen loads it
    /// as the constant `::Encoding::<NAME>` instead. It therefore needs a
    /// node of its own rather than riding on `Ident`, which every other
    /// consumer reads as a bare-identifier method call (vcall).
    SourceEncoding,
    InstanceVar(String),
    GlobalVar(String),
    /// `$1`, `$2`, ... (prism's `NumberedReferenceReadNode`). `None` is a
    /// reference too large for any capture group, which always reads `nil`.
    NthRef(Option<u32>),
    /// `$&`, `` $` ``, `$'`, `$+` (prism's `BackReferenceReadNode`): the
    /// character after the `$`.
    BackRef(char),
    ClassVar(String),
    /// Boxed: see [`ConstInfo`]. Inline it and every one of the hundred
    /// `NodeKind`s grows to its width.
    Const(Box<ConstInfo>),
    //Scope(Box<Node>, String),
    BinOp(BinOp, Box<Node>, Box<Node>),
    UnOp(UnOp, Box<Node>),
    Index {
        base: Box<Node>,
        index: Vec<Node>,
    },
    Splat(Box<Node>),
    AssignOp(BinOp, Box<Node>, Box<Node>),
    MulAssign(Vec<Node>, Vec<Node>), // mlhs, mrhs
    /// A nested destructuring target group appearing inside an `mlhs`
    /// (`(b, c)` in `(a, (b, c)) = ...`). Holds this group's own target
    /// list, each element itself an assign target (possibly `Splat`,
    /// `DiscardLhs`, or a further `MulAssignNested`). Only valid as an
    /// LHS element; never a standalone expression.
    MulAssignNested(Vec<Node>),

    CompStmt(Vec<Node>),
    If {
        cond: Box<Node>,
        then_: Box<Node>,
        else_: Box<Node>,
    },
    For {
        param: Vec<(usize, String)>,
        iter: Box<Node>,
        body: Box<BlockInfo>,
    },
    While {
        cond: Box<Node>,
        body: Box<Node>,
        cond_op: bool, // true: While, false: Until
        postfix: bool, // true: do .. while *cond*  false: while *cond* do .. end
    },
    Case {
        cond: Option<Box<Node>>,
        when_: Vec<CaseBranch>,
        else_: Box<Node>,
    },
    Begin {
        body: Box<Node>,
        rescue: Vec<RescueEntry>, // (ex_class_list, ex_param)
        else_: Option<Box<Node>>,
        ensure: Option<Box<Node>>,
    },
    Lambda(Box<BlockInfo>),
    Break(Box<Node>),
    Next(Box<Node>),
    Redo,
    Retry,
    Return(Box<Node>),
    Yield(Box<ArgList>),
    /// `def name(params) body end`, with the parameters and body left as
    /// prism's own node — see [`DeferredDef`].
    MethodDef(String, Box<DeferredDef>),
    /// `def recv.name(params) body end`.
    SingletonMethodDef(Box<Node>, String, Box<DeferredDef>),
    ClassDef {
        base: Option<Box<Node>>,
        name: String,
        superclass: Option<Box<Node>>,
        info: Box<BlockInfo>,
        is_module: bool,
    },
    SingletonClassDef {
        singleton: Box<Node>,
        info: Box<BlockInfo>,
    },
    MethodCall {
        receiver: Box<Node>,
        method: String,
        arglist: Box<ArgList>,
        safe_nav: bool,
    },
    FuncCall {
        method: String,
        arglist: Box<ArgList>,
        safe_nav: bool,
    },

    Defined(Box<Node>),
    Super(Option<Box<ArgList>>),
    /// `alias new old` for methods: each operand is a `Symbol` or a
    /// dynamic symbol expression.
    AliasMethod(Box<Node>, Box<Node>), // (new_method, old_method)
    /// `alias $new $old` (prism's `AliasGlobalVariableNode`): both names
    /// as spelled, sigil included (`"$new"`, `"$1"`).
    AliasGlobalVar(String, String), // (new_gvar, old_gvar)
    /// `undef a, b, ...` (prism's `UndefNode`): the names in source order,
    /// each a `Symbol` or a dynamic symbol expression.
    UndefMethod(Vec<Node>),
    DiscardLhs,
}

/// The payload of [`NodeKind::Const`], boxed.
///
/// A Rust enum is as wide as its widest arm, so an inline four-field
/// payload here would be charged to every `NodeKind` — including the
/// hundred that carry nothing. This was the arm that set the width.
#[derive(Debug, Clone, PartialEq)]
pub struct ConstInfo {
    pub toplevel: bool,
    pub parent: Option<Box<Node>>,
    pub prefix: Vec<String>,
    pub name: String,
}

impl std::default::Default for NodeKind {
    fn default() -> Self {
        Self::Nil
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct BlockInfo {
    pub params: Vec<FormalParam>,
    pub body: Box<Node>,
    pub lvar: LvarCollector,
    pub loc: Loc,
    /// `true` when this block came from a lambda literal (`-> { ... }` /
    /// `lambda { ... }`-style), `false` for an ordinary brace/`do` block,
    /// method body, or class body. Both a lambda literal and a brace block
    /// lower to `NodeKind::Lambda(BlockInfo)`, so this is the only signal
    /// that distinguishes `foo(&-> {...})` (must stay a lambda) from
    /// `foo {...}` when a block argument is compiled.
    pub is_lambda: bool,
    /// `true` for a `def` that takes `*rest, **kwrest[, &blk]` and does
    /// nothing with them but pass them on, all three together, to other
    /// calls: `def f(*a, **k, &b) = g(*a, **k, &b)`. Such a method is
    /// compiled as `def f(...) = g(...)` is (`ParamsInfo::delegator`), its
    /// passing calls as forwarding ones (`ArgList::forwarding`). Decided
    /// by the lowerer (`prism_backend::delegator`).
    pub delegator: bool,
}

impl BlockInfo {
    pub(crate) fn new(params: Vec<FormalParam>, body: Node, lvar: LvarCollector, loc: Loc) -> Self {
        BlockInfo {
            params,
            body: Box::new(body),
            lvar,
            loc,
            is_lambda: false,
            delegator: false,
        }
    }
}

pub type FormalParam = Annot<ParamKind>;

/// One element of a destructuring block/lambda parameter (`|(a, *b, (c, d))|`).
/// A whole destructure target is a `Vec<DestructEntry>` with at most one
/// `Rest` entry; entries before it are the "pre" targets, after it the
/// "post" targets.
#[derive(Debug, Clone, PartialEq)]
pub enum DestructEntry {
    /// A named leaf target (`a`).
    Param(String, Loc),
    /// A splat target — `*a` (named) or `*` (anonymous).
    Rest(Option<String>, Loc),
    /// A nested destructure — `(c, d)` inside a larger target.
    Nested(Vec<DestructEntry>, Loc),
}

#[derive(Debug, Clone, PartialEq)]
pub enum ParamKind {
    Param(String),
    /// The implicit Ruby 3.4 `it` parameter (`proc { it }` /
    /// `-> { it }`). Binds a single required local named `it` exactly
    /// like `Param("it")`, but is flagged so `#parameters` reports it
    /// anonymously (`[[:opt]]` / `[[:req]]`), matching CRuby — an
    /// *explicit* `|it|` keeps its name.
    ItParam,
    Post(Option<String>),
    Optional(String, Box<Node>), // name, default expr
    Rest(Option<String>),
    /// Trailing-comma rest (`|a,|`): a Prism `ImplicitRestNode`.
    /// Acts like an anonymous rest only when the body is invoked
    /// block-style (proc/yield) — extras are absorbed and a single
    /// Array argument auto-splats. In method-style (`define_method`)
    /// it disappears: arity counts the required params alone, and
    /// passing extras raises `ArgumentError`. Carries no local slot.
    ImplicitRest,
    Keyword(String, Option<Box<Node>>), // name, default expr
    KWRest(Option<String>),
    Block(Option<String>),
    Forwarding,
    Destruct(Vec<DestructEntry>),
    /// A destructuring parameter appearing *after* a rest (`*c, (*d, e)`).
    /// Same shape as `Destruct` but occupies a post slot (counts toward
    /// `post_num`, not `required_num`).
    PostDestruct(Vec<DestructEntry>),
}

impl std::default::Default for ParamKind {
    fn default() -> Self {
        Self::Forwarding
    }
}

#[derive(Debug, Clone, PartialEq, Default)]
pub struct ArgList {
    /// positional args
    pub args: Vec<Node>,
    /// keyword args
    pub kw_args: Vec<(String, Node)>,
    /// double splat args (**{})
    pub hash_splat: Vec<Node>,
    /// Where each `hash_splat` entry sat among the `kw_args` in the
    /// source: `hash_splat_after[i]` is the number of `kw_args` pairs
    /// written before `hash_splat[i]`, so `f(a: 1, **h, b: 2)` records
    /// `[1]`. Neither list alone says how the two interleaved, and the
    /// interleaving decides which value wins when a key appears on both
    /// sides — `f(**defaults, key: override)` (#1407).
    pub hash_splat_after: Vec<usize>,
    /// block
    pub block: Option<Box<Node>>,
    /// args forwarding
    pub forwarding: bool,
    /// anonymous block forwarding (&)
    pub delegate_block: bool,
    /// With `forwarding`: the call passes the method's `*rest` and
    /// `**kwrest` on but not its block — `g(*a, **k)` in a delegator
    /// (`BlockInfo::delegator`), where `g(...)` would pass all three.
    pub forward_no_block: bool,
    /// has splat argument
    pub splat: bool,
    /// zsuper (`super` without an argument list) that carries a literal
    /// block (`super { ... }`). The enclosing method's arguments must
    /// still be forwarded implicitly — only the block is overridden.
    /// Distinguishes it from `super() { ... }`, which passes *no*
    /// arguments and otherwise produces an identical ArgList.
    pub zsuper: bool,
}

impl ArgList {
    /*pub fn default() -> Self {
        ArgList {
            args: vec![],
            kw_args: vec![],
            hash_splat: vec![],
            block: None,
            forwarding: false,
            splat: false,
        }
    }*/

    pub fn from_args(args: Vec<Node>) -> Self {
        ArgList {
            args,
            kw_args: vec![],
            hash_splat: vec![],
            hash_splat_after: vec![],
            block: None,
            forwarding: false,
            delegate_block: false,
            forward_no_block: false,
            splat: false,
            zsuper: false,
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct CaseBranch {
    pub when: Vec<Node>,
    pub body: Box<Node>,
}

#[derive(Clone, Copy, PartialEq)]
pub enum CmpKind {
    Eq = 0,
    Ne = 1,
    Lt = 2,
    Le = 3,
    Gt = 4,
    Ge = 5,
    TEq = 6,
    //Cmp = 7,
}

impl std::fmt::Debug for CmpKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Eq => write!(f, "=="),
            Self::Ne => write!(f, "!="),
            Self::Lt => write!(f, "<"),
            Self::Le => write!(f, "<="),
            Self::Gt => write!(f, ">"),
            Self::Ge => write!(f, ">="),
            Self::TEq => write!(f, "==="),
            //Self::Cmp => write!(f, "<=>"),
        }
    }
}

impl CmpKind {
    pub fn from(i: u8) -> Self {
        match i {
            0 => Self::Eq,
            1 => Self::Ne,
            2 => Self::Lt,
            3 => Self::Le,
            4 => Self::Gt,
            5 => Self::Ge,
            6 => Self::TEq,
            //7 => Self::Cmp,
            _ => unimplemented!(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Exp,
    Shr,
    Shl,
    BitAnd,
    BitOr,
    BitXor,
    Compare,
    Cmp(CmpKind),
    LAnd,
    LOr,
    Match,
    Unmatch,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum UnOp {
    BitNot,
    Not,
    Pos,
    Neg,
}

impl Node {
    pub fn is_empty(&self) -> bool {
        match &self.kind {
            NodeKind::CompStmt(nodes) => nodes.len() == 0,
            _ => false,
        }
    }

    pub(crate) fn is_const_expr(&self) -> bool {
        matches!(
            &self.kind,
            NodeKind::Bool(_)
                | NodeKind::Integer(_)
                | NodeKind::Bignum(_)
                | NodeKind::Float(_)
                | NodeKind::Nil
                | NodeKind::Symbol(_)
                | NodeKind::String(_)
                | NodeKind::Bytes(_)
        )
    }

    pub fn new_nil(loc: Loc) -> Self {
        Node::new(NodeKind::Nil, loc)
    }

    pub(crate) fn new_integer(num: i64, loc: Loc) -> Self {
        Node::new(NodeKind::Integer(num), loc)
    }

    pub(crate) fn new_bool(b: bool, loc: Loc) -> Self {
        Node::new(NodeKind::Bool(b), loc)
    }

    pub(crate) fn new_array(nodes: Vec<Node>, loc: Loc) -> Self {
        let loc = match nodes.last() {
            Some(node) => loc.merge(node.loc()),
            None => loc,
        };
        let is_const = nodes.iter().all(|n| n.is_const_expr());
        Node::new(NodeKind::Array(nodes, is_const), loc)
    }

    pub(crate) fn new_comp_stmt(mut nodes: Vec<Node>, mut loc: Loc) -> Self {
        if nodes.len() == 1 {
            return nodes.remove(0);
        }
        if let Some(node) = nodes.first() {
            loc = node.loc();
        };
        if let Some(node) = nodes.last() {
            loc = loc.merge(node.loc());
        };
        Node::new(NodeKind::CompStmt(nodes), loc)
    }

    pub fn new_binop(op: BinOp, lhs: Node, rhs: Node) -> Self {
        let loc = (lhs.loc()).merge(rhs.loc());
        let kind = NodeKind::BinOp(op, Box::new(lhs), Box::new(rhs));
        Node::new(kind, loc)
    }

    pub(crate) fn new_unop(op: UnOp, lhs: Node, loc: Loc) -> Self {
        let loc = loc.merge(lhs.loc());
        let kind = NodeKind::UnOp(op, Box::new(lhs));
        Node::new(kind, loc)
    }

    pub(crate) fn new_array_member(array: Node, index: Vec<Node>, loc: Loc) -> Self {
        let kind = NodeKind::Index {
            base: Box::new(array),
            index,
        };
        Node::new(kind, loc)
    }

    pub(crate) fn new_splat(array: Node, loc: Loc) -> Self {
        let loc = loc.merge(array.loc());
        Node::new(NodeKind::Splat(Box::new(array)), loc)
    }

    pub(crate) fn new_lvar(name: String, outer: usize, loc: Loc) -> Self {
        Node::new(NodeKind::LocalVar(outer, name), loc)
    }

    pub(crate) fn new_identifier(name: String, loc: Loc) -> Self {
        Node::new(NodeKind::Ident(name), loc)
    }

    pub(crate) fn new_symbol(symbol: String, loc: Loc) -> Self {
        Node::new(NodeKind::Symbol(IdentName::Utf8(symbol)), loc)
    }

    pub(crate) fn new_symbol_name(symbol: IdentName, loc: Loc) -> Self {
        Node::new(NodeKind::Symbol(symbol), loc)
    }

    pub(crate) fn new_global_var(name: String, loc: Loc) -> Self {
        Node::new(NodeKind::GlobalVar(name), loc)
    }

    pub(crate) fn new_const(
        name: String,
        toplevel: bool,
        parent: Option<Box<Node>>,
        prefix: Vec<String>,
        loc: Loc,
    ) -> Self {
        Node::new(
            NodeKind::Const(Box::new(ConstInfo {
                toplevel,
                parent,
                prefix,
                name,
            })),
            loc,
        )
    }

    /*pub(crate) fn new_scope(parent: Node, name: String, loc: Loc) -> Self {
        Node::new(NodeKind::Scope(Box::new(parent), name), loc)
    }*/

    pub(crate) fn new_mul_assign(mlhs: Vec<Node>, mrhs: Vec<Node>) -> Self {
        let splat_flag = mrhs.iter().any(|n| n.is_splat());
        let mrhs = if splat_flag || mlhs.len() == 1 && mrhs.len() != 1 {
            let loc = mrhs[0].loc();
            vec![Node::new_array(mrhs, loc)]
        } else {
            mrhs
        };
        let loc = mlhs[0].loc().merge(mrhs.last().unwrap().loc());
        Node::new(NodeKind::MulAssign(mlhs, mrhs), loc)
    }

    // `new_method_decl` / `new_singleton_method_decl` used to live here.
    // The lowerer builds both variants itself — a `def` carries a
    // `DefBody`, which is a deferred handle on prism's node unless the
    // parse asked for the eager form — so neither had a caller.

    pub(crate) fn new_mcall(
        receiver: Node,
        method: String,
        arglist: ArgList,
        safe_nav: bool,
        loc: Loc,
    ) -> Self {
        Node::new(
            NodeKind::MethodCall {
                receiver: Box::new(receiver),
                method,
                arglist: Box::new(arglist),
                safe_nav,
            },
            loc,
        )
    }

    pub(crate) fn new_mcall_noarg(
        receiver: Node,
        method: String,
        safe_nav: bool,
        loc: Loc,
    ) -> Self {
        let arglist = ArgList::default();
        Node::new(
            NodeKind::MethodCall {
                receiver: Box::new(receiver),
                method,
                arglist: Box::new(arglist),
                safe_nav,
            },
            loc,
        )
    }

    pub(crate) fn new_fcall(method: String, arglist: ArgList, safe_nav: bool, loc: Loc) -> Self {
        Node::new(
            NodeKind::FuncCall {
                method,
                arglist: Box::new(arglist),
                safe_nav,
            },
            loc,
        )
    }

    pub(crate) fn new_fcall_noarg(method: String, safe_nav: bool, loc: Loc) -> Self {
        let arglist = ArgList::default();
        Node::new(
            NodeKind::FuncCall {
                method,
                arglist: Box::new(arglist),
                safe_nav,
            },
            loc,
        )
    }

    pub(crate) fn new_if(cond: Node, then_: Node, else_: Node, loc: Loc) -> Self {
        let loc = loc.merge(then_.loc()).merge(else_.loc());
        Node::new(
            NodeKind::If {
                cond: Box::new(cond),
                then_: Box::new(then_),
                else_: Box::new(else_),
            },
            loc,
        )
    }

    pub(crate) fn new_while(cond: Node, body: Node, cond_op: bool, loc: Loc) -> Self {
        let loc = loc.merge(body.loc());
        Node::new(
            NodeKind::While {
                cond: Box::new(cond),
                body: Box::new(body),
                cond_op,
                postfix: false,
            },
            loc,
        )
    }

    pub fn is_splat(&self) -> bool {
        matches!(self.kind, NodeKind::Splat(_))
    }
}
