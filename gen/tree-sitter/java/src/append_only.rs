//! fully compress all subtrees from a Java CST

use crate::types::impls::JavaEnabledTypeStore;
use crate::{
    TNode,
    types::{TStore, Type},
};
use hyperast::store::nodes::append_only::{Component, dyn_builder, eq_node, eq_space};
use hyperast::tree_gen::TsType as _;
use hyperast::tree_gen::utils_ts::TTreeCursor;
use hyperast::tree_gen::{
    self, Parents, PreResult, SubTreeMetrics, TreeGen, WithByteRange,
    parser::{Node, TreeCursor},
};
use hyperast::tree_gen::{NoOpMore, RoleAcc};
use hyperast::tree_gen::{StatsGlobalData, TextedGlobalData};
use hyperast::{
    full::FullNode,
    hashed::{IndexingHashBuilder, MetaDataHashsBuilder},
    types::{self, Role},
};
use hyperast::{
    hashed::{self, SyntaxNodeHashs},
    nodes::Space,
    tree_gen::{
        AccIndentation, Accumulator, BasicAccumulator, Spaces, ZippedTreeGen, compute_indentation,
        get_spacing,
    },
    types::LabelStore as LabelStoreTrait,
};
use std::fmt::Debug;
use std::marker::PhantomData;

use append_only::{NodeStore, Policy, VecPolicy};
use hyperast::store::nodes::{append_only, compo};

pub type SimpleStores<TS, P = VecPolicy> = hyperast::store::SimpleStores<TS, NodeStore<P>>;

pub type NodeIdentifier = hyperast::store::nodes::append_only::NodeIdentifier;

pub type FNode = FullNode<StatsGlobalData, Local>;

// TODO try to use a const generic for spaceless generation ?
// SPC: consider spaces ie. add them to the HyperAST,
// NOTE there is a big issue with the byteLen of subtree then.
// just provide a view abstracting spaces (see attempt in hyper_diff)
pub struct JavaTreeGen<
    'stores,
    'cache,
    TS = TStore,
    S = SimpleStores<TS>,
    More = (),
    const HIDDEN_NODES: bool = true,
> {
    // TODO replace with Arc<[u8]>
    pub line_break: Vec<u8>,
    pub stores: &'stores mut S,
    pub md_cache: &'cache mut MDCache,
    pub more: More,
    pub _p: PhantomData<TS>,
}

pub type MDCache = std::collections::HashMap<NodeIdentifier, MD, rustc_hash::FxBuildHasher>;

// NOTE only keep compute intensive metadata (where space/time tradeoff is worth storing)
// eg. decls refs, maybe hashes but not size and height
// * metadata: computation results from concrete code of node and its children
// they can be qualitative metadata .eg a hash or they can be quantitative .eg lines of code
pub struct MD {
    metrics: SubTreeMetrics<SyntaxNodeHashs<u32>>,
    precomp_queries: PrecompQueries,
}

impl From<Local> for MD {
    fn from(x: Local) -> Self {
        MD {
            metrics: x.metrics,
            precomp_queries: x.precomp_queries,
        }
    }
}

pub type Global<'a> = hyperast::tree_gen::SpacedGlobalData<'a, StatsGlobalData>;

type PrecompQueries = u16;

#[derive(Debug, Clone)]
pub struct Local {
    pub compressed_node: NodeIdentifier,
    // * metadata: computation results from concrete code of node and its children
    // they can be qualitative metadata, e.g. a hash or they can be quantitative e.g. lines of code
    pub metrics: SubTreeMetrics<SyntaxNodeHashs<u32>>,
    pub role: Option<Role>,
    pub precomp_queries: PrecompQueries,
}

impl Local {
    fn acc<Scope>(self, acc: &mut Acc<Scope>) {
        if self.metrics.size_no_spaces > 0 {
            acc.no_space.push(self.compressed_node)
        }
        if let Some(role) = self.role {
            let o = acc.simple.children.len();
            acc.role.acc(role, o);
        }
        acc.simple.push(self.compressed_node);
        acc.metrics.acc(self.metrics);
        acc.precomp_queries |= self.precomp_queries;
    }
}

pub struct Acc<Scope = hyperast::scripting::Acc> {
    simple: BasicAccumulator<Type, NodeIdentifier>,
    no_space: Vec<NodeIdentifier>,
    labeled: bool,
    start_byte: usize,
    end_byte: usize,
    metrics: SubTreeMetrics<SyntaxNodeHashs<u32>>,
    padding_start: usize,
    indentation: Spaces,
    role: RoleAcc<crate::types::Role>,
    precomp_queries: PrecompQueries,
    prepro: Option<Scope>,
}

impl<Scope> Accumulator for Acc<Scope> {
    type Node = FNode;
    fn push(&mut self, full_node: Self::Node) {
        full_node.local.acc(self);
    }
}

impl<Scope> AccIndentation for Acc<Scope> {
    fn indentation(&self) -> &Spaces {
        &self.indentation
    }
}

impl<Scope> WithByteRange for Acc<Scope> {
    fn has_children(&self) -> bool {
        !self.simple.children.is_empty()
    }

    fn begin_byte(&self) -> usize {
        self.start_byte
    }

    fn end_byte(&self) -> usize {
        self.end_byte
    }
}

impl types::Typed for Acc {
    type Type = Type;

    fn get_type(&self) -> Self::Type {
        self.simple.kind
    }
}

impl hyperast::tree_gen::WithChildren<NodeIdentifier> for Acc {
    fn children(&self) -> &[NodeIdentifier] {
        &self.simple.children
    }
}

impl hyperast::tree_gen::WithRole<Role> for Acc {
    fn role_at(&self, o: usize) -> Option<Role> {
        self.role
            .offsets
            .iter()
            .position(|x| *x as usize == o)
            .and_then(|x| self.role.roles.get(x))
            .cloned()
    }
}

impl<'acc> hyperast::tree_gen::WithLabel for &'acc Acc {
    type L = &'acc str;
}

impl Debug for Acc {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Acc")
            .field("simple", &self.simple)
            .field("no_space", &self.no_space)
            .field("labeled", &self.labeled)
            .field("start_byte", &self.start_byte)
            .field("end_byte", &self.end_byte)
            .field("metrics", &self.metrics)
            .field("padding_start", &self.padding_start)
            .field("indentation", &self.indentation)
            .finish()
    }
}

/// enables recovering of hidden nodes from tree-sitter
#[cfg(not(debug_assertions))]
const HIDDEN_NODES: bool = true;
/// enables recovering of hidden nodes from tree-sitter
// NOTE static mut allows me to change it in unit tests
#[cfg(debug_assertions)]
pub static mut HIDDEN_NODES: bool = true;

#[cfg(not(debug_assertions))]
const fn should_get_hidden_nodes() -> bool {
    HIDDEN_NODES
}
#[cfg(debug_assertions)]
pub(crate) fn should_get_hidden_nodes() -> bool {
    unsafe { HIDDEN_NODES }
}

/// Implements [ZippedTreeGen] to offer a visitor for Java generation
impl<'stores, 'cache, P: Policy, TS, More, const HIDDEN_NODES: bool> ZippedTreeGen
    for JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, More, HIDDEN_NODES>
where
    TS: JavaEnabledTypeStore + 'static + hyperast::types::RoleStore<Role = Role, IdF = u16>,
    TS::Ty: Component,
    More: tree_gen::Prepro<SimpleStores<TS, P>>
        + tree_gen::PreproTSG<SimpleStores<TS, P>, Acc = Acc<More::Scope>>,
{
    // type Node1 = SimpleNode1<NodeIdentifier, String>;
    type Stores = SimpleStores<TS, P>;
    type Text = [u8];
    type Node<'b> = TNode<'b>;
    type TreeCursor<'b> = TTreeCursor<'b, HIDDEN_NODES>;

    fn stores(&mut self) -> &mut Self::Stores {
        self.stores
    }

    fn init_val(&mut self, text: &[u8], node: &Self::Node<'_>) -> Self::Acc {
        let kind = TS::obtain_type(node);
        let parent_indentation = Space::try_format_indentation(&self.line_break)
            .unwrap_or_else(|| vec![Space::Space; self.line_break.len()]);
        let indent = compute_indentation(
            &self.line_break,
            text,
            node.start_byte(),
            0,
            &parent_indentation,
        );
        let labeled = node.has_label();
        let prepro = if More::USING {
            Some(self.more.preprocessing(kind).unwrap())
        } else {
            None
        };
        Acc {
            simple: BasicAccumulator::new(kind),
            no_space: vec![],
            labeled,
            start_byte: node.start_byte(),
            end_byte: node.end_byte(),
            metrics: Default::default(),
            padding_start: 0,
            indentation: indent,
            role: Default::default(),
            precomp_queries: Default::default(),
            prepro,
        }
    }

    fn pre_skippable(
        &mut self,
        text: &Self::Text,
        cursor: &Self::TreeCursor<'_>,
        stack: &Parents<Self::Acc>,
        global: &mut Self::Global,
    ) -> PreResult<Self::Acc> {
        let node = cursor.node();
        let Some(kind) = TS::try_obtain_type(&node) else {
            return PreResult::Skip;
        };
        if !should_get_hidden_nodes() {
            if kind.is_repeat() {
                return PreResult::Ignore;
            } else if kind == Type::_UnannotatedType
                || kind == Type::_VariableDeclaratorList
                || kind == Type::_VariableDeclaratorId
            {
                return PreResult::Ignore;
            }
        }
        if (!HIDDEN_NODES && kind.is_hidden()) || kind.is_repeat() {
            return PreResult::Ignore;
        }
        if node.0.is_missing() {
            return PreResult::Skip;
        }
        if kind.is_hidden() && node.start_byte() == node.end_byte() {
            return PreResult::Ignore;
        }
        let mut acc = self.pre(text, &node, stack, global);
        // TODO replace with wrapper
        if !stack
            .parent()
            .map_or(false, |a| a.simple.kind.is_supertype())
        {
            if let Some(r) = cursor.0.field_name() {
                if let Ok(r) = r.try_into() {
                    acc.role.current = Some(r);
                } else {
                    log::error!("cannot convert role: {}", r)
                }
            }
        }
        if kind.is_leaf() {
            acc.labeled = true;
            return PreResult::SkipChildren(acc);
        }
        PreResult::Ok(acc)
    }

    fn pre(
        &mut self,
        text: &[u8],
        node: &Self::Node<'_>,
        stack: &Parents<Self::Acc>,
        global: &mut Self::Global,
    ) -> Self::Acc {
        let parent_indentation = &stack.parent().unwrap().indentation();
        let kind = TS::obtain_type(node);
        assert!(
            global.sum_byte_length() <= node.start_byte(),
            "{}: {} <= {}",
            kind,
            global.sum_byte_length(),
            node.start_byte()
        );
        let indent = compute_indentation(
            &self.line_break,
            text,
            node.start_byte(),
            global.sum_byte_length(),
            parent_indentation,
        );
        let prepro = if More::USING {
            Some(self.more.preprocessing(kind).unwrap())
        } else {
            None
        };
        Acc {
            labeled: node.has_label(),
            start_byte: node.start_byte(),
            end_byte: node.end_byte(),
            metrics: Default::default(),
            padding_start: global.sum_byte_length(),
            indentation: indent,
            simple: BasicAccumulator::new(kind),
            no_space: vec![],
            role: Default::default(),
            precomp_queries: Default::default(),
            prepro,
        }
    }

    fn acc(&mut self, parent: &mut Self::Acc, full_node: <Self::Acc as Accumulator>::Node) {
        // let id = full_node.local.compressed_node;
        // let ty = parent.simple.kind;
        parent.push(full_node);
        if let Some(_p) = &mut parent.prepro {
            unimplemented!("for now use the legion builder if you need preprocessing scripts");
        }
    }

    fn _post(
        &mut self,
        parent: &mut Self::Acc,
        global: &mut Self::Global,
        text: &[u8],
        acc: Self::Acc,
    ) {
        let spacing = get_spacing(acc.padding_start, acc.start_byte, text);
        if let Some(spacing) = spacing {
            self.make_space(global, &spacing, parent);
        }
        let node = self.post(|n| parent.push(n), global, text, acc);
        parent.push(node);
    }

    fn post(
        &mut self,
        _acc_node: impl FnMut(<Self::Acc as Accumulator>::Node),
        global: &mut Self::Global,
        text: &Self::Text,
        acc: Self::Acc,
    ) -> <<Self as TreeGen>::Acc as Accumulator>::Node {
        let label = if acc.labeled {
            std::str::from_utf8(&text[acc.start_byte..acc.end_byte]).ok()
        } else {
            None
        };
        self.make(global, acc, label)
    }
}

pub fn tree_sitter_parse(text: &[u8]) -> tree_sitter::Tree {
    hyperast::tree_gen::utils_ts::tree_sitter_parse(text, &crate::language())
}

impl<'stores, 'cache, P: Policy, TS: JavaEnabledTypeStore, X>
    JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, NoOpMore<X, Acc>, true>
{
    pub fn new(stores: &'stores mut SimpleStores<TS, P>, md_cache: &'cache mut MDCache) -> Self {
        Self {
            line_break: "\n".as_bytes().to_vec(),
            stores,
            md_cache,
            more: Default::default(),
            _p: Default::default(),
        }
    }
}

impl<'stores, 'cache, P: Policy, TS, More>
    JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, More, true>
{
    pub fn without_hidden_nodes(
        self,
    ) -> JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, More, false> {
        JavaTreeGen {
            line_break: self.line_break,
            stores: self.stores,
            md_cache: self.md_cache,
            more: self.more,
            _p: self._p,
        }
    }
}

impl<'stores, 'cache, P: Policy, TS: JavaEnabledTypeStore + 'static, More>
    JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, More, true>
{
    pub fn with_preprocessing(
        stores: &'stores mut SimpleStores<TS, P>,
        md_cache: &'cache mut MDCache,
        more: More,
    ) -> Self {
        Self {
            line_break: "\n".as_bytes().to_vec(),
            stores,
            md_cache,
            more,
            _p: Default::default(),
        }
    }
}

impl<'stores, 'cache, P: Policy, TS: JavaEnabledTypeStore + 'static, More, const HIDDEN_NODES: bool>
    JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, More, HIDDEN_NODES>
{
    pub fn with_more<M>(
        self,
        more: M,
    ) -> JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, M, HIDDEN_NODES> {
        JavaTreeGen {
            line_break: self.line_break,
            stores: self.stores,
            md_cache: self.md_cache,
            more,
            _p: self._p,
        }
    }

    pub fn set_line_break(self, line_break: Vec<u8>) -> Self {
        JavaTreeGen {
            line_break,
            stores: self.stores,
            md_cache: self.md_cache,
            more: self.more,
            _p: self._p,
        }
    }
}

impl<'stores, 'cache, P: Policy, TS, More, const HIDDEN_NODES: bool>
    JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, More, HIDDEN_NODES>
where
    TS: JavaEnabledTypeStore<Ty2 = Type>
        + 'static
        + hyperast::types::RoleStore<Role = Role, IdF = u16>,
    TS::Ty: Component,
    More: tree_gen::Prepro<SimpleStores<TS, P>>
        + tree_gen::PreproTSG<SimpleStores<TS, P>, Acc = Acc<More::Scope>>,
{
    pub(crate) fn make_space(
        &mut self,
        global: &<Self as TreeGen>::Global,
        spacing: &[u8],
        acc: &mut <Self as TreeGen>::Acc,
    ) {
        let full_node = FullNode {
            global: global.simple(),
            local: self.make_spacing(spacing),
        };
        self.acc(acc, full_node);
    }

    fn make_spacing(&mut self, spacing: &[u8]) -> Local {
        let kind = Type::Spaces;
        let interned_kind = TS::intern(kind);
        debug_assert_eq!(kind, TS::resolve(interned_kind));
        let spacing = std::str::from_utf8(spacing).unwrap();
        let line_count = tree_gen::newline_count(&Some(spacing));
        let spacing_id = self.stores.label_store.get_or_insert(spacing);
        let hbuilder: hashed::HashesBuilder<SyntaxNodeHashs<u32>> =
            hashed::HashesBuilder::new(Default::default(), &interned_kind, &spacing, 1);
        let hsyntax = hbuilder.most_discriminating();
        let hashable = &hsyntax;

        let eq = eq_space(&interned_kind, &spacing_id);
        let insertion = self.stores.node_store.prepare_insertion(&hashable, eq);

        let mut hashs = hbuilder.build();
        hashs.structt = 0;
        hashs.label = 0;

        let compressed_node = if let Some(id) = insertion.occupied_id() {
            id
        } else {
            let mut b = dyn_builder::EntityBuilder::<P>::with_lang(crate::types::Lang);
            b.add(interned_kind);
            b.add(compo::BytesLen(spacing.len().try_into().unwrap()));
            b.add(spacing_id);
            if line_count != 0 {
                b.add(compo::LineCount(line_count));
            }
            hashs.persist(&mut b);
            if More::USING {
                unimplemented!("for now use the legion builder if you need preprocessing scripts");
            };
            insertion.vacant().insert_built(b.build())
        };
        Local {
            compressed_node,
            metrics: SubTreeMetrics {
                size: 1,
                height: 0,
                size_no_spaces: 0,
                hashs,
                line_count,
            },
            role: None,
            precomp_queries: Default::default(),
        }
    }

    pub fn tree_sitter_parse(text: &[u8]) -> Result<tree_sitter::Tree, tree_sitter::Tree> {
        let mut parser = tree_sitter::Parser::new();
        let language = crate::language();
        parser.set_language(&language).unwrap();
        let tree = parser.parse(text, None).unwrap();
        if tree.root_node().has_error() {
            Err(tree)
        } else {
            Ok(tree)
        }
    }

    pub fn generate_file(
        &mut self,
        name: &[u8],
        text: &'stores [u8],
        cursor: tree_sitter::TreeCursor,
    ) -> <<Self as TreeGen>::Acc as Accumulator>::Node {
        let mut global = Global::from(TextedGlobalData::new(Default::default(), text));
        let init = self.init_val(text, &TNode(cursor.node()));
        let xx = TTreeCursor(cursor);
        let mut acc =
            tree_gen::_handle_file_bounds(self, text, xx, &mut global, init, |slf, g, s, acc| {
                Self::make_space(slf, g, s, acc)
            });

        let label = Some(std::str::from_utf8(name).unwrap());

        use hyperast::types::HyperType;
        if !acc.simple.kind.is_file() {
            log::warn!("ignoring parsing error at the root of the file");
            acc.simple.kind = Type::Program;
        }

        let full_node = self.make(&mut global, acc, label);

        #[cfg(feature = "impact")]
        match full_node.local.ana.as_ref() {
            Some(x) => {
                log::debug!("refs in file:",);
                for x in x.display_refs(&self.stores.label_store) {
                    log::debug!("    {}", x);
                }
                log::debug!("decls in file:",);
                for x in x.display_decls(&self.stores.label_store) {
                    log::debug!("    {}", x);
                }
            }
            None => log::debug!("None"),
        };

        full_node
    }
}

impl<'stores, 'cache, P: Policy, TS, More, const HIDDEN_NODES: bool> TreeGen
    for JavaTreeGen<'stores, 'cache, TS, SimpleStores<TS, P>, More, HIDDEN_NODES>
where
    TS: JavaEnabledTypeStore + 'static + hyperast::types::RoleStore<Role = Role, IdF = u16>,
    TS::Ty: Component,
    More: tree_gen::Prepro<SimpleStores<TS, P>>
        + tree_gen::PreproTSG<SimpleStores<TS, P>, Acc = Acc<More::Scope>>,
{
    type Acc = Acc<More::Scope>;
    type Global = Global<'stores>;
    fn make(
        &mut self,
        global: &mut Self::Global,
        mut acc: Self::Acc,
        label: Option<&str>,
    ) -> <<Self as TreeGen>::Acc as Accumulator>::Node {
        let kind = acc.simple.kind;
        let interned_kind = TS::intern(kind);
        let metrics = acc.metrics.finalize(&interned_kind, &label);

        let hashable = &metrics.hashs.most_discriminating();

        let label_id = label.as_ref().map(|label| {
            // Some notable type can contain very different labels,
            // they might benefit from a particular storing (like a blob storage, even using git's object database )
            // eg. acc.simple.kind == Type::Comment and acc.simple.kind.is_literal()
            self.stores.label_store.get_or_insert(*label)
        });
        let eq = eq_node(&interned_kind, label_id.as_ref(), &acc.simple.children);

        #[cfg(feature = "subtree-stats")]
        self.stores
            .node_store
            .inner
            .stats()
            .add_height_non_dedup(metrics.height);
        // &metrics.hashs.structt,

        let insertion =
            self.stores
                .node_store
                .prepare_insertion_by_height(metrics.height, hashable, eq);

        let local = if let Some(compressed_node) = insertion.occupied_id() {
            let md = self.md_cache.get(&compressed_node).unwrap();
            let metrics = md.metrics;
            let precomp_queries = md.precomp_queries;
            Local {
                compressed_node,
                metrics,
                role: acc.role.current,
                precomp_queries,
            }
        } else {
            let mut metrics = metrics.map_hashs(|h| h.build());
            metrics.line_count += tree_gen::newline_count(&label);
            let byte_len = (acc.end_byte - acc.start_byte).try_into().unwrap();
            let children_is_empty = acc.simple.children.is_empty();

            if More::ENABLED || More::GRAPHING || More::USING {
                unimplemented!("for now use the legion builder if you need preprocessing scripts");
            }

            let vacant = insertion.vacant();
            let mut dyn_builder = dyn_builder::EntityBuilder::<P>::with_lang(crate::types::Lang);
            dyn_builder.add(compo::BytesLen(byte_len));

            let current_role = Option::take(&mut acc.role.current);
            acc.role.add_md(&mut dyn_builder);

            #[cfg(feature = "subtree-stats")]
            vacant
                .1
                .1
                .stats()
                .add_height_dedup(metrics.height, metrics.hashs);
            let hashs = metrics.add_md_metrics(&mut dyn_builder, children_is_empty);
            hashs.persist(&mut dyn_builder);

            if acc.simple.children.len() != acc.no_space.len() {
                tree_gen::add_cs_no_spaces(&mut dyn_builder, acc.no_space);
            }

            acc.simple
                .add_primary(&mut dyn_builder, interned_kind, label_id);

            let compressed_node = vacant.insert_built(dyn_builder.build());

            // TODO see if possible to only keep md in md_cache, but would need a generational cache I think
            self.md_cache.insert(
                compressed_node,
                MD {
                    metrics,
                    precomp_queries: acc.precomp_queries,
                },
            );
            Local {
                compressed_node,
                metrics,
                role: current_role,
                precomp_queries: acc.precomp_queries,
            }
        };

        let full_node = FullNode {
            global: global.simple(),
            local,
        };
        full_node
    }
}
