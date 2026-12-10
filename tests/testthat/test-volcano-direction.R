make_df <- function() {
  data.frame(id = letters[1:8],
             logFC = c(3, -3, 2, -2, 1, -1, 0.5, -0.5),
             logP  = c(8, 7, 6, 5, 4, 3, 2, 1),
             Significant = TRUE, stringsAsFactors = FALSE)
}

test_that("direction flags default to both and respect tokens", {
  expect_equal(volcano_dir_flags(character(0)), c(up = TRUE, down = TRUE))
  expect_equal(volcano_dir_flags("label_up"), c(up = TRUE, down = FALSE))
  expect_equal(volcano_dir_flags(c("label_up", "label_down")), c(up = TRUE, down = TRUE))
  expect_equal(volcano_dir_flags("label_dir_none"), c(up = FALSE, down = FALSE))
})

test_that("per-direction counts come from tokens, else n_top", {
  expect_equal(volcano_dir_counts(c("n_up:3", "n_down:5")), c(up = 3L, down = 5L))
  expect_equal(volcano_dir_counts(character(0), 7), c(up = 7L, down = 7L))
})

test_that("top-N is taken separately for each ticked direction", {
  df <- make_df()
  both <- volcano_select_significant(
    df, c("label_up", "label_down", "n_up:2", "n_down:1"), top = TRUE)
  expect_setequal(both$id, c("a", "c", "b"))
  up_only <- volcano_select_significant(df, c("label_up", "n_up:3"), top = TRUE)
  expect_setequal(up_only$id, c("a", "c", "e"))
  down_only <- volcano_select_significant(df, c("label_down", "n_down:2"), top = TRUE)
  expect_setequal(down_only$id, c("b", "d"))
})

test_that("all-significant mode respects the ticked directions", {
  df <- make_df()
  expect_equal(nrow(volcano_select_significant(df, character(0), top = FALSE)), 8)
  expect_setequal(volcano_select_significant(df, "label_down", top = FALSE)$id,
                  c("b", "d", "f", "h"))
  expect_equal(nrow(volcano_select_significant(df, "label_dir_none", top = FALSE)), 0)
})

test_that("volcano_labeled_feature_ids honours direction tokens", {
  df <- make_df()
  expect_setequal(
    volcano_labeled_feature_ids(
      df, c("significant_top20", "label_up", "label_down", "n_up:1", "n_down:1"),
      character(0)),
    c("a", "b"))
})
