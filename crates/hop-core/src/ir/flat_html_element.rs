use crate::document::CheapString;
use crate::html::HtmlElementKind;
use crate::ir::value_id::ValueId;
use crate::symbols::attribute_name::AttributeName;

#[derive(Debug, Clone)]
pub struct FlatHtmlElement {
    pub element: HtmlElementKind,
    pub attributes: Vec<(AttributeName, FlatAttribute)>,
    pub children: Option<ValueId>,
    pub value: Option<ValueId>,
    pub checked: Option<ValueId>,
    pub on_click: Option<ValueId>,
    pub on_input: Option<ValueId>,
    pub on_keydown: Option<ValueId>,
    pub on_focusin: Option<ValueId>,
    pub on_focusout: Option<ValueId>,
}

#[derive(Debug, Clone)]
pub enum FlatAttribute {
    /// Must name a String.
    Value(ValueId),
    /// Must name a Bool.
    Presence(ValueId),
    /// Rendered as written, the value escaped, or the bare name when there
    /// is none.
    Constant(Option<CheapString>),
}

impl FlatHtmlElement {
    pub fn for_each_attribute_operand(&self, f: &mut impl FnMut(ValueId)) {
        for (_, attribute) in &self.attributes {
            match attribute {
                FlatAttribute::Value(name) | FlatAttribute::Presence(name) => f(*name),
                FlatAttribute::Constant(_) => {}
            }
        }
        if let Some(value) = self.value {
            f(value);
        }
        if let Some(checked) = self.checked {
            f(checked);
        }
    }

    pub fn for_each_attribute_operand_mut(&mut self, f: &mut impl FnMut(&mut ValueId)) {
        for (_, attribute) in &mut self.attributes {
            match attribute {
                FlatAttribute::Value(name) | FlatAttribute::Presence(name) => f(name),
                FlatAttribute::Constant(_) => {}
            }
        }
        if let Some(value) = &mut self.value {
            f(value);
        }
        if let Some(checked) = &mut self.checked {
            f(checked);
        }
    }
}
