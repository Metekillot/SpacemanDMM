//! Extensions to the language server protocol.

use foldhash::HashMap;

use lsp_types::SetTraceParams;
use lsp_types::SymbolKind;
use lsp_types::notification::*;
use lsp_types::request::*;

// ----------------------------------------------------------------------------
// SetTrace variant that VSC sends
pub enum SetTraceVsc {}
impl Notification for SetTraceVsc {
    const METHOD: &'static str = "$/setTraceNotification";
    type Params = SetTraceParams;
}

// ----------------------------------------------------------------------------
// WindowStatus
pub enum WindowStatus {}
impl Notification for WindowStatus {
    const METHOD: &'static str = "$window/status";
    type Params = WindowStatusParams;
}
#[derive(Debug, Default, Serialize, Deserialize)]
pub struct WindowStatusParams {
    pub environment: Option<String>,
    pub tasks: Vec<String>,
}

// ----------------------------------------------------------------------------
// ObjectTree
pub enum ObjectTree {}
impl Notification for ObjectTree {
    const METHOD: &'static str = "experimental/dreammaker/objectTree";
    type Params = ObjectTreeParams;
}
#[derive(Debug, Serialize, Deserialize)]
pub struct ObjectTreeParams {
    pub root: ObjectTreeType,
}
#[derive(Debug, Serialize, Deserialize)]
pub struct ObjectTreeType {
    pub name: String,
    /// The full type path, e.g. `/mob/living`. `name` is only the last segment.
    pub path: String,
    pub kind: SymbolKind,
    pub location: Option<lsp_types::Location>,
    pub vars: Vec<ObjectTreeVar>,
    pub procs: Vec<ObjectTreeProc>,
    pub children: Vec<ObjectTreeType>,
    pub n_vars: usize,
    pub n_procs: usize,
    pub n_children: usize,
}
#[derive(Debug, Serialize, Deserialize)]
pub struct ObjectTreeVar {
    pub name: String,
    pub kind: SymbolKind,
    pub location: Option<lsp_types::Location>,
    pub is_declaration: bool,
    /// Serialized `ast::Expression` as written in the source. Only present
    /// when the query set `include_ast`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub expression: Option<serde_json::Value>,
    /// Serialized `constants::Constant` the expression evaluated to, if it
    /// was evaluated. Only present when the query set `include_ast`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub constant: Option<serde_json::Value>,
    /// Annotations lying entirely within this var's definition. Only present
    /// when the query set `include_annotations`.
    /// Held as serialized `Vec<AnnotationTuple>`: `Annotation` is not `Send`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub annotations: Option<serde_json::Value>,
    /// Source text of the value assigned in this definition, as written.
    /// Only present when the query set `include_source` and a value is
    /// assigned.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source: Option<String>,
}
#[derive(Debug, Serialize, Deserialize)]
pub struct ObjectTreeProc {
    pub name: String,
    pub kind: SymbolKind,
    pub location: Option<lsp_types::Location>,
    pub is_verb: Option<bool>,
    /// Serialized `[ast::Parameter]`. Only present when the query set
    /// `include_ast`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parameters: Option<serde_json::Value>,
    /// Serialized `ast::Block` of the proc body. Only present when the query
    /// set `include_ast` and the proc has code.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub code: Option<serde_json::Value>,
    /// Annotations lying entirely within this proc's header and body. Only
    /// present when the query set `include_annotations`.
    /// Held as serialized `Vec<AnnotationTuple>`: `Annotation` is not `Send`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub annotations: Option<serde_json::Value>,
    /// Source text of the definition, as written. Only present when the query
    /// set `include_source`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source: Option<String>,
}

// ----------------------------------------------------------------------------
// ObjectTree2
pub enum ObjectTree2 {}
impl Notification for ObjectTree2 {
    const METHOD: &'static str = "experimental/dreammaker/objectTree2";
    type Params = ObjectTree2Params;
}
#[derive(Debug, Serialize, Deserialize)]
pub struct ObjectTree2Params {}

pub enum QueryObjectTree {}
impl Request for QueryObjectTree {
    const METHOD: &'static str = "experimental/dreammaker/objectTree2";
    type Params = QueryObjectTreeParams;
    type Result = QueryObjectTreeResult;
}
#[derive(Debug, Serialize, Deserialize)]
pub struct QueryObjectTreeParams {
    pub path: String,
    /// Return the whole subtree rather than one level of placeholders.
    pub recursive: Option<bool>,
    /// Include serialized ASTs: var expressions/constants and proc
    /// parameters/code.
    pub include_ast: Option<bool>,
    /// Include the parser annotations within each var and proc.
    pub include_annotations: Option<bool>,
    /// Include the source text of each var and proc definition, as written.
    pub include_source: Option<bool>,
}
pub type QueryObjectTreeResult = ObjectTreeType;

// ----------------------------------------------------------------------------
// Reparse
pub enum Reparse {}
impl Notification for Reparse {
    const METHOD: &'static str = "experimental/dreammaker/reparse";
    type Params = lsp_types::InitializedParams;
}

// ----------------------------------------------------------------------------
// StartDebugger
pub enum StartDebugger {}
impl Request for StartDebugger {
    const METHOD: &'static str = "experimental/dreammaker/startDebugger";
    type Params = StartDebuggerParams;
    type Result = StartDebuggerResult;
}
#[derive(Debug, Serialize, Deserialize)]
pub struct StartDebuggerParams {
    pub dreamseeker_exe: String,
    pub env: Option<HashMap<String, String>>,
}
#[derive(Debug, Serialize, Deserialize)]
pub struct StartDebuggerResult {
    pub port: u16,
}

// ----------------------------------------------------------------------------
// Annotation queries
pub enum QueryAnnotationTree {}
impl Request for QueryAnnotationTree {
    const METHOD: &'static str = "experimental/dreammaker/queryAnnotation";
    type Params = lsp_types::TextDocumentPositionParams;
    type Result = QueryAnnotationTreeResult;
}

#[derive(Debug, Serialize, Deserialize)]
pub struct QueryAnnotationTreeResult {
    #[serde(rename = "outputAnnotations")]
    pub output_annotations: Option<Vec<AnnotationTuple>>,
}

pub enum QueryAnnotationRange {}
impl Request for QueryAnnotationRange {
    const METHOD: &'static str = "experimental/dreammaker/queryAnnotationRange";
    type Params = QueryAnnotationRangeParams;
    type Result = QueryAnnotationTreeResult;
}

#[derive(Debug, Serialize, Deserialize)]
pub struct QueryAnnotationRangeParams {
    pub text_document: lsp_types::TextDocumentIdentifier,
    pub range: lsp_types::Range,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct AnnotationTuple {
    pub range: lsp_types::Location,
    /// A serialized `Annotation`, with any `dm::Location` inside it converted
    /// to an LSP `Location`.
    pub annotation: serde_json::Value,
}
