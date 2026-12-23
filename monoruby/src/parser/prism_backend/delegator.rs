//! Which `def`s are *delegators*: methods that take `*rest, **kwrest`
//! (and perhaps `&blk`) only to pass them on.
//!
//! ```ruby
//! def find(*args, **opts, &blk) = @target.find(*args, **opts, &blk)
//! def call(*, **) = new(*, **).call
//! ```
//!
//! means what `def find(...) = @target.find(...)` means, with two
//! differences nothing in such a body can see: the parameters have names,
//! and the block is passed on only where the call says so. A `...` method
//! is what the VM and the JIT know how to run without building the rest
//! `Array` and the keyword `Hash` (`doc/arg_forwarding_jit.md`), so a `def`
//! of this shape is compiled as one: `BlockInfo::delegator` on the
//! definition, `ArgList::forwarding` on each of its passing calls.
//!
//! The shape, all of which [`sites`] checks on prism's tree:
//!
//! - the parameters are required ones, then `*rest`, then `**kwrest`, then
//!   perhaps `&blk`: no optional, post or keyword parameter (anonymous
//!   `*`, `**` and `&` count like named ones);
//! - the body mentions the three only as the trailing `*rest`, the one
//!   `**kwrest` and the `&blk` of a method call or a `super(..)` that has
//!   no other keyword, the first two always together;
//! - the body has no block or lambda literal, no `for`, no `super` without
//!   arguments and no class or module body.
//!
//! The last rule is what keeps the parameters' slots out of sight: with no
//! closure over the frame, the only way to one of them by name is a
//! `Binding` or a string `eval`, and those put real objects in the slots
//! first (`runtime::materialize_lazy_forwarding`).

use ruby_prism::{self as prism, Visit};

///
/// The passing calls of the delegator *node*, as the extents of their
/// `CallNode` / `SuperNode` ([`site`]), or `None` when *node* is not one.
///
pub(super) fn sites(node: &prism::DefNode<'_>) -> Option<Vec<Site>> {
    let params = node.parameters()?;
    if params.optionals().iter().next().is_some()
        || params.posts().iter().next().is_some()
        || params.keywords().iter().next().is_some()
    {
        return None;
    }
    let rest = params.rest()?.as_rest_parameter_node()?;
    let kwrest = params.keyword_rest()?.as_keyword_rest_parameter_node()?;
    let block = match params.block() {
        None => None,
        // `&nil` (Ruby 4.1) is some other node.
        Some(b) => Some(b.as_block_parameter_node()?),
    };
    let name = |id: Option<prism::ConstantId<'_>>| id.map(|id| id.as_slice().to_vec());
    let mut scan = Scan {
        rest: name(rest.name()),
        kwrest: name(kwrest.name()),
        block: block.map(|b| name(b.name())),
        ok: true,
        sites: vec![],
    };
    scan.visit(&node.body()?);
    (scan.ok && !scan.sites.is_empty()).then_some(scan.sites)
}

/// A call by its extent in the source. The start alone does not name it:
/// `new(*a, **k).call` is two calls that start together.
pub(super) type Site = (u32, u32);

pub(super) fn site(loc: &prism::Location<'_>) -> Site {
    (loc.start(), loc.end())
}

struct Scan {
    /// The name of each parameter, `None` for an anonymous one.
    rest: Option<Vec<u8>>,
    kwrest: Option<Vec<u8>>,
    /// `None`: the method has no block parameter.
    block: Option<Option<Vec<u8>>>,
    ok: bool,
    sites: Vec<Site>,
}

impl Scan {
    fn is_param(&self, name: &[u8]) -> bool {
        self.rest.as_deref() == Some(name)
            || self.kwrest.as_deref() == Some(name)
            || matches!(&self.block, Some(Some(b)) if b == name)
    }

    fn mention(&mut self, name: prism::ConstantId<'_>) {
        if self.is_param(name.as_slice()) {
            self.ok = false;
        }
    }

    /// Is *operand* (of a `*`, a `**` or a `&`) the parameter *param*:
    /// nothing for an anonymous one, a read of its name otherwise?
    fn reads(operand: Option<prism::Node<'_>>, param: &Option<Vec<u8>>) -> bool {
        match (operand, param) {
            (None, None) => true,
            (Some(node), Some(name)) => node
                .as_local_variable_read_node()
                .is_some_and(|n| n.depth() == 0 && n.name().as_slice() == name),
            _ => false,
        }
    }

    ///
    /// The arguments of a passing call: `.., *rest, **kwrest`, with
    /// `&blk` or no block at all. Answers the leading arguments (which
    /// are still to be scanned) and whether the block is passed.
    ///
    fn passing<'pr>(
        &self,
        arguments: Option<prism::ArgumentsNode<'pr>>,
        block: Option<prism::Node<'pr>>,
    ) -> Option<Vec<prism::Node<'pr>>> {
        let mut args: Vec<prism::Node<'pr>> = arguments?.arguments().iter().collect();
        let keywords = args.pop()?.as_keyword_hash_node()?;
        let mut elements = keywords.elements().iter();
        let splat = elements.next()?.as_assoc_splat_node()?;
        if elements.next().is_some() || !Self::reads(splat.value(), &self.kwrest) {
            return None;
        }
        let splat = args.pop()?.as_splat_node()?;
        if !Self::reads(splat.expression(), &self.rest) {
            return None;
        }
        match (block, &self.block) {
            (None, _) => {}
            (Some(b), Some(param)) => {
                if !Self::reads(b.as_block_argument_node()?.expression(), param) {
                    return None;
                }
            }
            (Some(_), None) => return None,
        }
        Some(args)
    }
}

impl<'pr> Visit<'pr> for Scan {
    fn visit_call_node(&mut self, node: &prism::CallNode<'pr>) {
        // `recv[*a, **k]` and `recv.x = ..` are not lowered as calls.
        let plain = node.name().as_slice() != b"[]" && !node.is_attribute_write();
        match self.passing(node.arguments(), node.block()) {
            Some(leading) if plain => {
                self.sites.push(site(&node.location()));
                if let Some(recv) = node.receiver() {
                    self.visit(&recv);
                }
                for arg in &leading {
                    self.visit(arg);
                }
            }
            _ => prism::visit_call_node(self, node),
        }
    }

    fn visit_super_node(&mut self, node: &prism::SuperNode<'pr>) {
        match self.passing(node.arguments(), node.block()) {
            Some(leading) => {
                self.sites.push(site(&node.location()));
                for arg in &leading {
                    self.visit(arg);
                }
            }
            None => prism::visit_super_node(self, node),
        }
    }

    fn visit_local_variable_read_node(&mut self, node: &prism::LocalVariableReadNode<'pr>) {
        self.mention(node.name());
    }

    fn visit_local_variable_write_node(&mut self, node: &prism::LocalVariableWriteNode<'pr>) {
        self.mention(node.name());
        prism::visit_local_variable_write_node(self, node);
    }

    fn visit_local_variable_operator_write_node(
        &mut self,
        node: &prism::LocalVariableOperatorWriteNode<'pr>,
    ) {
        self.mention(node.name());
        prism::visit_local_variable_operator_write_node(self, node);
    }

    fn visit_local_variable_and_write_node(
        &mut self,
        node: &prism::LocalVariableAndWriteNode<'pr>,
    ) {
        self.mention(node.name());
        prism::visit_local_variable_and_write_node(self, node);
    }

    fn visit_local_variable_or_write_node(
        &mut self,
        node: &prism::LocalVariableOrWriteNode<'pr>,
    ) {
        self.mention(node.name());
        prism::visit_local_variable_or_write_node(self, node);
    }

    fn visit_local_variable_target_node(&mut self, node: &prism::LocalVariableTargetNode<'pr>) {
        self.mention(node.name());
    }

    // An anonymous parameter anywhere but in a passing call.
    fn visit_splat_node(&mut self, node: &prism::SplatNode<'pr>) {
        if node.expression().is_none() {
            self.ok = false;
        }
        prism::visit_splat_node(self, node);
    }

    fn visit_assoc_splat_node(&mut self, node: &prism::AssocSplatNode<'pr>) {
        if node.value().is_none() {
            self.ok = false;
        }
        prism::visit_assoc_splat_node(self, node);
    }

    fn visit_block_argument_node(&mut self, node: &prism::BlockArgumentNode<'pr>) {
        if node.expression().is_none() {
            self.ok = false;
        }
        prism::visit_block_argument_node(self, node);
    }

    // `super`: every parameter, read where no call says so.
    fn visit_forwarding_super_node(&mut self, _: &prism::ForwardingSuperNode<'pr>) {
        self.ok = false;
    }

    // Closures over the frame.
    fn visit_block_node(&mut self, _: &prism::BlockNode<'pr>) {
        self.ok = false;
    }

    fn visit_lambda_node(&mut self, _: &prism::LambdaNode<'pr>) {
        self.ok = false;
    }

    fn visit_post_execution_node(&mut self, _: &prism::PostExecutionNode<'pr>) {
        self.ok = false;
    }

    // Compiled as a block given to `each`, which may keep it.
    fn visit_for_node(&mut self, _: &prism::ForNode<'pr>) {
        self.ok = false;
    }

    // A scope of its own, which cannot name this method's locals: only
    // the receiver of `def recv.name` is evaluated here.
    fn visit_def_node(&mut self, node: &prism::DefNode<'pr>) {
        if let Some(recv) = node.receiver() {
            self.visit(&recv);
        }
    }

    // Their headers are evaluated here and their bodies are not; too rare
    // in a delegator to tell the two apart.
    fn visit_class_node(&mut self, _: &prism::ClassNode<'pr>) {
        self.ok = false;
    }

    fn visit_module_node(&mut self, _: &prism::ModuleNode<'pr>) {
        self.ok = false;
    }

    fn visit_singleton_class_node(&mut self, _: &prism::SingletonClassNode<'pr>) {
        self.ok = false;
    }
}
