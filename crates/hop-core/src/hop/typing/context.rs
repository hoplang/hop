use super::rest_spread::EnclosingRest;
use super::surroundings::Surroundings;
use super::r#type::{DataType, TypeHead};
use super::type_env::TypeEnv;
use super::type_error::TypeError;
use super::type_registry::TypeRegistry;
use super::variable_scope::VariableScope;
use crate::asset_reference::AssetReference;
use crate::definition_link::DefinitionLink;
use crate::document::DocumentRange;
use crate::document_id::DocumentId;
use crate::hover_annotation::HoverAnnotation;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;

pub struct Context<'a> {
    pub type_env: &'a TypeEnv,
    pub registry: &'a TypeRegistry,
    pub enclosing_rest: Option<&'a EnclosingRest<'a>>,
    pub scope: &'a mut VariableScope,
    pub surroundings: &'a mut Surroundings,
    pub generic_calls: &'a mut Vec<GenericCall>,
    pub errors: &'a mut Vec<TypeError>,
    pub annotations: &'a mut Vec<HoverAnnotation>,
    pub definition_links: &'a mut Vec<DefinitionLink>,
    pub asset_references: &'a mut Vec<AssetReference>,
}

#[derive(Debug, Clone)]
pub struct GenericCall {
    pub module: DocumentId,
    pub owner: Option<TypeHead>,
    pub name: FunctionName,
    pub type_args: Vec<(TypeName, DataType)>,
    pub range: DocumentRange,
}
