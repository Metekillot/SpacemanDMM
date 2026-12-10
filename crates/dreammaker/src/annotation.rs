//! Data structures for the parser to output mappings from input ranges to AST
//! elements at those positions.

use std::rc::Rc;

use serde::Serialize;

use interval_tree::{IntervalTree, RangeInclusive, RangePairIter, range};

use crate::Location;
use crate::ast::*;
use crate::docs::DocCollection;

type Iter<'a> = RangePairIter<'a, Location, Annotation>;

#[derive(Debug)]
pub enum Annotation {
    // contextual information
    TreeBlock(Vec<Ident>),
    TreePath(bool, Vec<Ident>),
    TypePath(RelativePath),
    Variable(Vec<Ident>),
    /// The exact source text of the value assigned in a var definition or
    /// override, without any `as`/`in` input specifier.
    VariableValue(Vec<Ident>),
    ProcHeader(Vec<Ident>, usize),
    ProcBody(Vec<Ident>, usize),
    /// The exact source text of one proc definition: its header and body,
    /// including the braces of a brace-delimited body.
    ProcDefinition(Vec<Ident>, usize),
    LocalVarScope(VarType, Ident),

    // local information about a specific token
    UnscopedCall(Ident),
    UnscopedVar(Ident),
    ScopedCall(Vec<Ident>, Ident),
    ScopedVar(Vec<Ident>, Ident),
    /// A static var access, e.g. `/type::var`
    TypePathVar(RelativePath, Ident),
    ParentCall,        // ..
    ReturnVal,         // .
    InSequence(usize), // where in TreePath or TypePath is this ident

    // a macro is called here, which is defined at this location
    MacroDefinition(Ident),
    MacroUse {
        name: String,
        definition_location: Location,
        docs: Option<Rc<DocCollection>>,
    },

    Include(std::path::PathBuf),
    Resource(std::path::PathBuf),

    // error annotations, mostly for autocompletion
    ScopedMissingIdent(Vec<Ident>), // when a . is followed by a non-ident
    IncompleteTypePath(RelativePath, PathOp),
    IncompleteTreePath(bool, Vec<Ident>),

    ProcArguments(Vec<Ident>, Ident, usize), // Vec empty for unscoped call
    /// Which argument of the call to the named proc this is. The proc name
    /// is kept for automated refactoring through the annotation queries.
    ProcArgument(Ident, usize),
}

/// The JSON form of an `Annotation`: tagged by variant name in `"type"`, with
/// named fields. This is the wire format of the language server's annotation
/// queries; `MacroUse::docs` is omitted.
#[derive(Serialize)]
#[serde(tag = "type")]
enum AnnotationJson<'a> {
    TreeBlock {
        idents: &'a [Ident],
    },
    TreePath {
        is_absolute: bool,
        idents: &'a [Ident],
    },
    TypePath {
        path: &'a RelativePath,
    },
    Variable {
        idents: &'a [Ident],
    },
    VariableValue {
        idents: &'a [Ident],
    },
    ProcHeader {
        idents: &'a [Ident],
        arity: usize,
    },
    ProcBody {
        idents: &'a [Ident],
        arity: usize,
    },
    ProcDefinition {
        idents: &'a [Ident],
        arity: usize,
    },
    LocalVarScope {
        var: &'a VarType,
        ident: &'a Ident,
    },
    UnscopedCall {
        ident: &'a Ident,
    },
    UnscopedVar {
        ident: &'a Ident,
    },
    ScopedCall {
        scope: &'a [Ident],
        ident: &'a Ident,
    },
    ScopedVar {
        scope: &'a [Ident],
        ident: &'a Ident,
    },
    TypePathVar {
        path: &'a RelativePath,
        ident: &'a Ident,
    },
    ParentCall,
    ReturnVal,
    InSequence {
        index: usize,
    },
    MacroDefinition {
        ident: &'a Ident,
    },
    MacroUse {
        name: &'a str,
        definition_location: Location,
    },
    Include {
        path: &'a std::path::Path,
    },
    Resource {
        path: &'a std::path::Path,
    },
    ScopedMissingIdent {
        idents: &'a [Ident],
    },
    IncompleteTypePath {
        path: &'a RelativePath,
        op: PathOp,
    },
    IncompleteTreePath {
        is_absolute: bool,
        idents: &'a [Ident],
    },
    ProcArguments {
        scope: &'a [Ident],
        ident: &'a Ident,
        arity: usize,
    },
    ProcArgument {
        ident: &'a Ident,
        index: usize,
    },
}

impl Serialize for Annotation {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        use AnnotationJson as J;
        match self {
            Annotation::TreeBlock(idents) => J::TreeBlock { idents },
            Annotation::TreePath(is_absolute, idents) => J::TreePath {
                is_absolute: *is_absolute,
                idents,
            },
            Annotation::TypePath(path) => J::TypePath { path },
            Annotation::Variable(idents) => J::Variable { idents },
            Annotation::VariableValue(idents) => J::VariableValue { idents },
            Annotation::ProcHeader(idents, arity) => J::ProcHeader {
                idents,
                arity: *arity,
            },
            Annotation::ProcBody(idents, arity) => J::ProcBody {
                idents,
                arity: *arity,
            },
            Annotation::ProcDefinition(idents, arity) => J::ProcDefinition {
                idents,
                arity: *arity,
            },
            Annotation::LocalVarScope(var, ident) => J::LocalVarScope { var, ident },
            Annotation::UnscopedCall(ident) => J::UnscopedCall { ident },
            Annotation::UnscopedVar(ident) => J::UnscopedVar { ident },
            Annotation::ScopedCall(scope, ident) => J::ScopedCall { scope, ident },
            Annotation::ScopedVar(scope, ident) => J::ScopedVar { scope, ident },
            Annotation::TypePathVar(path, ident) => J::TypePathVar { path, ident },
            Annotation::ParentCall => J::ParentCall,
            Annotation::ReturnVal => J::ReturnVal,
            Annotation::InSequence(index) => J::InSequence { index: *index },
            Annotation::MacroDefinition(ident) => J::MacroDefinition { ident },
            Annotation::MacroUse {
                name,
                definition_location,
                docs: _,
            } => J::MacroUse {
                name,
                definition_location: *definition_location,
            },
            Annotation::Include(path) => J::Include { path },
            Annotation::Resource(path) => J::Resource { path },
            Annotation::ScopedMissingIdent(idents) => J::ScopedMissingIdent { idents },
            Annotation::IncompleteTypePath(path, op) => J::IncompleteTypePath { path, op: *op },
            Annotation::IncompleteTreePath(is_absolute, idents) => J::IncompleteTreePath {
                is_absolute: *is_absolute,
                idents,
            },
            Annotation::ProcArguments(scope, ident, arity) => J::ProcArguments {
                scope,
                ident,
                arity: *arity,
            },
            Annotation::ProcArgument(ident, index) => J::ProcArgument {
                ident,
                index: *index,
            },
        }
        .serialize(serializer)
    }
}

#[derive(Debug)]
pub struct AnnotationTree {
    tree: IntervalTree<Location, Annotation>,
    len: usize,
}

impl Default for AnnotationTree {
    fn default() -> Self {
        AnnotationTree {
            tree: IntervalTree::new(),
            len: 0,
        }
    }
}

impl AnnotationTree {
    pub fn insert(&mut self, place: std::ops::Range<Location>, value: Annotation) {
        self.tree
            .insert(range(place.start, place.end.pred()), value);
        self.len += 1;
    }

    pub fn merge(&mut self, other: AnnotationTree) {
        self.len += other.len;
        self.tree.merge(other.tree);
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    pub fn iter(&self) -> Iter<'_> {
        self.tree.iter()
    }

    pub fn get_location(&self, loc: Location) -> Iter<'_> {
        self.tree.range(range(loc.pred(), loc))
    }

    pub fn get_range(&self, place: std::ops::Range<Location>) -> Iter<'_> {
        self.tree.range(range(place.start, place.end.pred()))
    }

    pub fn get_range_raw(&self, place: RangeInclusive<Location>) -> Iter<'_> {
        self.tree.range(place)
    }
}
