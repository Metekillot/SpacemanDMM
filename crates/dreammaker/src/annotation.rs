//! Data structures for the parser to output mappings from input ranges to AST
//! elements at those positions.

use std::rc::Rc;

use serde::{Deserialize, Serialize};

use crate::docs::DocCollection;
use interval_tree::{range, IntervalTree, RangeInclusive, RangePairIter};

use super::ast::*;
use super::Location;

use lsp_types;

pub type Iter<'a> = RangePairIter<'a, Location, Annotation>;

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(tag = "type")]
pub enum Annotation {
    // contextual information
    TreeBlock {
        idents: Vec<Ident>,
    },
    TreePath {
        is_absolute: bool,
        idents: Vec<Ident>,
    },
    TypePath {
        path: TypePath,
    },
    Variable {
        idents: Vec<Ident>,
    },
    /// The exact source text of the value assigned in a var definition or
    /// override, without any `as`/`in` input specifier.
    VariableValue {
        idents: Vec<Ident>,
    },
    ProcHeader {
        idents: Vec<Ident>,
        arity: usize,
    },
    ProcBody {
        idents: Vec<Ident>,
        arity: usize,
    },
    /// The exact source text of one proc definition: its header and body,
    /// including the braces of a brace-delimited body.
    ProcDefinition {
        idents: Vec<Ident>,
        arity: usize,
    },
    LocalVarScope {
        var: VarType,
        ident: Ident,
    },

    // local information about a specific token
    UnscopedCall {
        ident: Ident,
    },
    UnscopedVar {
        ident: Ident,
    },
    ScopedCall {
        scope: Vec<Ident>,
        ident: Ident,
    },
    ScopedVar {
        scope: Vec<Ident>,
        ident: Ident,
    },
    ParentCall,        // ..
    ReturnVal,         // .
    InSequence {
        index: usize,
    }, // where in TreePath or TypePath is this ident

    // a macro is called here, which is defined at this location
    MacroDefinition {
        ident: Ident,
    },
    MacroUse {
        name: String,
        definition_location: Location,
        #[serde(skip, default)]
        docs: Option<Rc<DocCollection>>,
    },

    Include {
        path: std::path::PathBuf,
    },
    Resource {
        path: std::path::PathBuf,
    },

    // error annotations, mostly for autocompletion
    ScopedMissingIdent {
        idents: Vec<Ident>,
    }, // when a . is followed by a non-ident
    IncompleteTypePath {
        path: TypePath,
        op: PathOp,
    },
    IncompleteTreePath {
        is_absolute: bool,
        idents: Vec<Ident>,
    },

    ProcArguments {
        scope: Vec<Ident>,
        ident: Ident,
        arity: usize,
    }, // Vec empty for unscoped call
    ProcArgument {
        ident: Ident,
        index: usize,
    }, // where in the prog arguments we are
}

#[derive(Debug)]
pub struct AnnotationTree {
    tree: IntervalTree<Location, Annotation>,
    len: usize,
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(remote = "RangeInclusive")]
pub struct RangeInclusiveDef<Idx> {
    pub start: Idx,
    pub end: Idx,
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
