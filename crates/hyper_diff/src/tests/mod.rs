macro_rules! tree {
    ( $k:expr ) => {
        hyperast::test_utils::simple_tree::SimpleTree::new($k, None, vec![])
    };
    ( $k:expr, $l:expr) => {
        hyperast::test_utils::simple_tree::SimpleTree::new($k, Some($l), vec![])
    };
    ( $k:expr, $l:expr; [$($x:expr),+ $(,)?]) => {
        hyperast::test_utils::simple_tree::SimpleTree::new($k, Some($l), vec![$($x),+])
    };
    ( $k:expr; [$($x:expr),+ $(,)?]) => {
        hyperast::test_utils::simple_tree::SimpleTree::new($k, None, vec![$($x),+])
    };
}
pub(crate) use tree;

pub mod apply_actions_tests;
pub mod examples;
pub mod generator_property_tests;
pub mod hungarian_tests;
pub mod java_apply_tests;
pub mod lazy_decompression_tests;
pub mod pair_tests;
pub mod script_generator_paths_simple_tests;
pub mod script_generator_paths_tests;
pub mod shared_generator_tests;
pub mod simple_examples;
pub mod simple_matcher_examples;
pub mod simple_matcher_test;
