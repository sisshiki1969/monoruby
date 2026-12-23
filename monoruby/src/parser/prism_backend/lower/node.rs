//!
//! The dispatch over every prism node kind.
//!
//! An arm that is more than a call or a literal is a function of its own
//! in `node_arms.rs`; that file says why. Keep it so when adding one.
//!

use super::*;

impl<'pr> Lowerer<'pr> {
    pub(super) fn lower_node(&mut self, node: &prism::Node<'pr>) -> Result<Node, MonorubyErr> {
        // One activation per nesting level of the source, and no Ruby
        // frame in between: `SystemStackError` rather than the guard
        // page, as on CRuby (#2743).
        crate::machine_stack::check()?;
        let loc = location_to_loc(&node.location());
        Ok(match node {
            prism::Node::NilNode { .. } => Node {
                kind: NodeKind::Nil,
                loc,
            },
            prism::Node::TrueNode { .. } => Node {
                kind: NodeKind::Bool(true),
                loc,
            },
            prism::Node::FalseNode { .. } => Node {
                kind: NodeKind::Bool(false),
                loc,
            },
            prism::Node::SelfNode { .. } => Node {
                kind: NodeKind::SelfValue,
                loc,
            },
            prism::Node::IntegerNode { .. } => self.lower_integer(&node.as_integer_node().unwrap()),
            prism::Node::FloatNode { .. } => self.lower_float(&node.as_float_node().unwrap()),
            prism::Node::StringNode { .. } => self.lower_string(&node.as_string_node().unwrap()),
            prism::Node::SymbolNode { .. } => self.lower_symbol(&node.as_symbol_node().unwrap()),
            prism::Node::StatementsNode { .. } => self.lower_statements_node(node, loc)?,
            prism::Node::CallNode { .. } => self.lower_call(&node.as_call_node().unwrap(), loc)?,
            prism::Node::LocalVariableReadNode { .. } => {
                self.lower_local_var_read(&node.as_local_variable_read_node().unwrap())?
            }
            prism::Node::ItLocalVariableReadNode { .. } => {
                self.lower_it_local_variable_read_node(node)?
            }
            prism::Node::LocalVariableWriteNode { .. } => {
                self.lower_local_var_write(&node.as_local_variable_write_node().unwrap())?
            }
            prism::Node::IfNode { .. } => self.lower_if(&node.as_if_node().unwrap())?,
            prism::Node::UnlessNode { .. } => self.lower_unless(&node.as_unless_node().unwrap())?,
            prism::Node::WhileNode { .. } => self.lower_while(&node.as_while_node().unwrap())?,
            prism::Node::UntilNode { .. } => self.lower_until(&node.as_until_node().unwrap())?,
            prism::Node::ArrayNode { .. } => self.lower_array(&node.as_array_node().unwrap())?,
            prism::Node::HashNode { .. } => self.lower_hash(&node.as_hash_node().unwrap())?,
            prism::Node::RangeNode { .. } => self.lower_range(&node.as_range_node().unwrap())?,
            prism::Node::FlipFlopNode { .. } => {
                self.lower_flip_flop(&node.as_flip_flop_node().unwrap())?
            }
            prism::Node::ParenthesesNode { .. } => self.lower_parentheses_node(node, loc)?,
            prism::Node::SplatNode { .. } => self.lower_splat_node(node, loc)?,
            prism::Node::DefNode { .. } => self.lower_def(&node.as_def_node().unwrap())?,
            prism::Node::ClassNode { .. } => self.lower_class(&node.as_class_node().unwrap())?,
            prism::Node::ModuleNode { .. } => self.lower_module(&node.as_module_node().unwrap())?,
            prism::Node::SingletonClassNode { .. } => self.lower_singleton_class_node(node, loc)?,
            prism::Node::ConstantReadNode { .. } => {
                self.lower_constant_read(&node.as_constant_read_node().unwrap())?
            }
            prism::Node::ConstantPathNode { .. } => {
                self.lower_constant_path(&node.as_constant_path_node().unwrap())?
            }
            prism::Node::ConstantWriteNode { .. } => {
                self.lower_constant_write(&node.as_constant_write_node().unwrap())?
            }
            prism::Node::ReturnNode { .. } => self.lower_return(&node.as_return_node().unwrap())?,
            prism::Node::InterpolatedStringNode { .. } => {
                self.lower_interpolated_string(&node.as_interpolated_string_node().unwrap())?
            }
            prism::Node::XStringNode { .. } => self.lower_x_string_node(node, loc)?,
            prism::Node::InterpolatedXStringNode { .. } => {
                self.lower_interpolated_x_string_node(node, loc)?
            }
            prism::Node::RationalNode { .. } => self.lower_rational_node(node, loc)?,
            prism::Node::ImaginaryNode { .. } => self.lower_imaginary_node(node, loc)?,
            prism::Node::InterpolatedSymbolNode { .. } => {
                self.lower_interpolated_symbol_node(node, loc)?
            }
            prism::Node::RegularExpressionNode { .. } => {
                self.lower_regex(&node.as_regular_expression_node().unwrap())?
            }
            prism::Node::InterpolatedRegularExpressionNode { .. } => self
                .lower_interpolated_regex(
                    &node.as_interpolated_regular_expression_node().unwrap(),
                )?,
            prism::Node::MatchLastLineNode { .. } => self.lower_match_last_line_node(node, loc)?,
            prism::Node::InterpolatedMatchLastLineNode { .. } => {
                self.lower_interpolated_match_last_line_node(node, loc)?
            }
            prism::Node::MatchWriteNode { .. } => self.lower_match_write_node(node, loc)?,
            prism::Node::BeginNode { .. } => self.lower_begin(&node.as_begin_node().unwrap())?,
            // `BEGIN { ... }`: hoisted to the top of the code unit by
            // `lower_program`, so by the time this arm runs the node is
            // already in first position and its body (which shares the
            // toplevel scope) can be lowered inline. `END { ... }`
            // registers its body as a once-only at_exit handler (see
            // `lower_post_execution`).
            prism::Node::PreExecutionNode { .. } => self.lower_pre_execution_node(node, loc)?,
            prism::Node::PostExecutionNode { .. } => self.lower_post_execution_node(node, loc)?,
            prism::Node::MultiWriteNode { .. } => {
                self.lower_multi_write(&node.as_multi_write_node().unwrap())?
            }
            prism::Node::LocalVariableOperatorWriteNode { .. } => {
                self.lower_local_variable_operator_write_node(node, loc)?
            }
            prism::Node::LocalVariableOrWriteNode { .. } => {
                self.lower_local_variable_or_write_node(node, loc)?
            }
            prism::Node::LocalVariableAndWriteNode { .. } => {
                self.lower_local_variable_and_write_node(node, loc)?
            }
            prism::Node::InstanceVariableOperatorWriteNode { .. } => {
                self.lower_instance_variable_operator_write_node(node, loc)?
            }
            prism::Node::InstanceVariableOrWriteNode { .. } => {
                self.lower_instance_variable_or_write_node(node, loc)?
            }
            prism::Node::InstanceVariableAndWriteNode { .. } => {
                self.lower_instance_variable_and_write_node(node, loc)?
            }
            prism::Node::GlobalVariableOperatorWriteNode { .. } => {
                self.lower_global_variable_operator_write_node(node, loc)?
            }
            prism::Node::GlobalVariableOrWriteNode { .. } => {
                self.lower_global_variable_or_write_node(node, loc)?
            }
            prism::Node::GlobalVariableAndWriteNode { .. } => {
                self.lower_global_variable_and_write_node(node, loc)?
            }
            prism::Node::ClassVariableOperatorWriteNode { .. } => {
                self.lower_class_variable_operator_write_node(node, loc)?
            }
            prism::Node::ClassVariableOrWriteNode { .. } => {
                self.lower_class_variable_or_write_node(node, loc)?
            }
            prism::Node::ClassVariableAndWriteNode { .. } => {
                self.lower_class_variable_and_write_node(node, loc)?
            }
            prism::Node::ConstantOperatorWriteNode { .. } => {
                self.lower_constant_operator_write_node(node, loc)?
            }
            prism::Node::ConstantOrWriteNode { .. } => {
                self.lower_constant_or_write_node(node, loc)?
            }
            prism::Node::LambdaNode { .. } => self.lower_lambda(&node.as_lambda_node().unwrap())?,
            prism::Node::ConstantAndWriteNode { .. } => {
                self.lower_constant_and_write_node(node, loc)?
            }
            prism::Node::IndexOperatorWriteNode { .. } => {
                self.lower_index_operator_write_node(node, loc)?
            }
            prism::Node::IndexOrWriteNode { .. } => self.lower_index_or_write_node(node, loc)?,
            prism::Node::IndexAndWriteNode { .. } => self.lower_index_and_write_node(node, loc)?,
            prism::Node::CallOperatorWriteNode { .. } => {
                self.lower_call_operator_write_node(node, loc)?
            }
            prism::Node::CallOrWriteNode { .. } => self.lower_call_or_write_node(node, loc)?,
            prism::Node::CallAndWriteNode { .. } => self.lower_call_and_write_node(node, loc)?,
            prism::Node::ConstantPathWriteNode { .. } => {
                self.lower_constant_path_write_node(node, loc)?
            }
            prism::Node::ConstantPathOperatorWriteNode { .. } => {
                self.lower_constant_path_operator_write_node(node, loc)?
            }
            prism::Node::ConstantPathOrWriteNode { .. } => {
                self.lower_constant_path_or_write_node(node, loc)?
            }
            prism::Node::ConstantPathAndWriteNode { .. } => {
                self.lower_constant_path_and_write_node(node, loc)?
            }
            prism::Node::SuperNode { .. } => self.lower_super_node(node, loc)?,
            prism::Node::ForwardingSuperNode { .. } => {
                self.lower_forwarding_super_node(node, loc)?
            }
            prism::Node::YieldNode { .. } => self.lower_yield_node(node, loc)?,
            prism::Node::ForNode { .. } => self.lower_for_node(node, loc)?,
            prism::Node::BreakNode { .. } => self.lower_break_node(node, loc)?,
            prism::Node::NextNode { .. } => self.lower_next_node(node, loc)?,
            prism::Node::RedoNode { .. } => Node {
                kind: NodeKind::Redo,
                loc,
            },
            prism::Node::RetryNode { .. } => Node {
                kind: NodeKind::Retry,
                loc,
            },
            prism::Node::DefinedNode { .. } => self.lower_defined_node(node, loc)?,
            prism::Node::AliasMethodNode { .. } => self.lower_alias_method_node(node, loc)?,
            prism::Node::AliasGlobalVariableNode { .. } => {
                self.lower_alias_global_variable_node(node, loc)?
            }
            prism::Node::UndefNode { .. } => self.lower_undef_node(node, loc)?,
            prism::Node::CaseNode { .. } => self.lower_case_node(node, loc)?,
            prism::Node::CaseMatchNode { .. } => self.lower_case_match_node(node, loc)?,
            prism::Node::MatchPredicateNode { .. } => self.lower_match_predicate_node(node, loc)?,
            prism::Node::MatchRequiredNode { .. } => self.lower_match_required_node(node, loc)?,
            prism::Node::InstanceVariableReadNode { .. } => {
                self.lower_instance_variable_read_node(node)?
            }
            prism::Node::InstanceVariableWriteNode { .. } => {
                self.lower_instance_variable_write_node(node)?
            }
            prism::Node::GlobalVariableReadNode { .. } => {
                self.lower_global_variable_read_node(node)?
            }
            prism::Node::GlobalVariableWriteNode { .. } => {
                self.lower_global_variable_write_node(node)?
            }
            prism::Node::ClassVariableReadNode { .. } => {
                self.lower_class_variable_read_node(node, loc)?
            }
            prism::Node::ClassVariableWriteNode { .. } => {
                self.lower_class_variable_write_node(node, loc)?
            }
            prism::Node::NumberedReferenceReadNode { .. } => {
                self.lower_numbered_reference_read_node(node, loc)?
            }
            prism::Node::BackReferenceReadNode { .. } => {
                self.lower_back_reference_read_node(node, loc)?
            }
            prism::Node::SourceFileNode { .. } => self.lower_source_file_node(loc)?,
            prism::Node::SourceLineNode { .. } => self.lower_source_line_node(node, loc)?,
            prism::Node::SourceEncodingNode { .. } => self.lower_source_encoding_node(loc)?,
            prism::Node::RescueModifierNode { .. } => self.lower_rescue_modifier_node(node, loc)?,
            prism::Node::AndNode { .. } => self.lower_and_node(node, loc)?,
            prism::Node::OrNode { .. } => self.lower_or_node(node, loc)?,
            prism::Node::ImplicitNode { .. } => {
                let implicit = node.as_implicit_node().unwrap();
                return self.lower_node(&implicit.value());
            }
            prism::Node::ShareableConstantNode { .. } => {
                let sc = node.as_shareable_constant_node().unwrap();
                return self.lower_node(&sc.write());
            }
            other => return Err(self.unsupported("expression", other)),
        })
    }
}
