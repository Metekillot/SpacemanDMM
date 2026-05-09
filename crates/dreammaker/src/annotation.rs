//! Data structures for the parser to output mappings from input ranges to AST
//! elements at those positions.

use std::rc::Rc;

use serde::{Deserialize, Deserializer, Serialize, Serializer};
use serde::ser::SerializeSeq;

use crate::docs::DocCollection;
use interval_tree::{range, IntervalTree, RangeInclusive, RangePairIter};

use super::ast::*;
use super::Location;

pub type Iter<'a> = RangePairIter<'a, Location, Annotation>;

#[derive(Debug, Serialize, Deserialize)]
pub enum Annotation {
    // contextual information
    TreeBlock(Vec<Ident>),
    TreePath(bool, Vec<Ident>),
    TypePath(TypePath),
    Variable(Vec<Ident>),
    ProcHeader(Vec<Ident>, usize),
    ProcBody(Vec<Ident>, usize),
    LocalVarScope(VarType, Ident),

    // local information about a specific token
    UnscopedCall(Ident),
    UnscopedVar(Ident),
    ScopedCall(Vec<Ident>, Ident),
    ScopedVar(Vec<Ident>, Ident),
    ParentCall,        // ..
    ReturnVal,         // .
    InSequence(usize), // where in TreePath or TypePath is this ident

    // a macro is called here, which is defined at this location
    MacroDefinition(Ident),
    MacroUse {
        name: String,
        definition_location: Location,
        #[serde(skip, default)]
        docs: Option<Rc<DocCollection>>,
    },

    Include(std::path::PathBuf),
    Resource(std::path::PathBuf),

    // error annotations, mostly for autocompletion
    ScopedMissingIdent(Vec<Ident>), // when a . is followed by a non-ident
    IncompleteTypePath(TypePath, PathOp),
    IncompleteTreePath(bool, Vec<Ident>),

    ProcArguments(Vec<Ident>, Ident, usize), // Vec empty for unscoped call
    ProcArgument(usize),                     // where in the prog arguments we are
}

#[derive(Debug)]
pub struct AnnotationTree {
    tree: IntervalTree<Location, Annotation>,
    len: usize,
}

#[derive(Serialize, Deserialize)]
#[serde(remote = "RangeInclusive")]
struct RangeInclusiveDef<Idx> {
    pub start: Idx,
    pub end: Idx,
}

#[derive(Serialize)]
struct AnnotationTuple<'a> {
    #[serde(with = "RangeInclusiveDef")]
    range: RangeInclusive<Location>,
    annotation: &'a Annotation,
}

#[derive(Deserialize)]
struct AnnotationTupleOwned {
    #[serde(with = "RangeInclusiveDef")]
    range: RangeInclusive<Location>,
    annotation: Annotation,
}

impl Serialize for AnnotationTree {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        let mut seq = serializer.serialize_seq(Some(self.len))?;
        for (range, annotation) in self.iter() {
            seq.serialize_element(&AnnotationTuple { range, annotation })?;
        }
        seq.end()
    }
}

impl<'de> Deserialize<'de> for AnnotationTree {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let vec: Vec<AnnotationTupleOwned> = Vec::deserialize(deserializer)?;
        let mut tree = AnnotationTree::default();
        for tuple in vec {
            tree.tree.insert(tuple.range, tuple.annotation);
            tree.len += 1;
        }
        Ok(tree)
    }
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
