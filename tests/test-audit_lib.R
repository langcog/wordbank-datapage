# Run with: Rscript -e 'testthat::test_file("tests/test-audit_lib.R")'
library(testthat)
source(file.path(if (basename(getwd()) == "tests") ".." else ".", "etl", "audit_lib.R"))

test_that("duplicate keys and orphans are counted", {
  df <- tibble(a = c(1, 1, 2), b = c("x", "x", "y"))
  expect_equal(n_duplicate_keys(df, c("a", "b")), 1)
  expect_equal(n_duplicate_keys(df, "b"), 1)
  expect_equal(n_orphans(tibble(id = c(1, 2, 3, 3)), tibble(id = 1:2), "id"), 1)
})

test_that("label_loss finds values the decoder doesn't know", {
  decode <- function(d) mutate(d, sex = factor(sex, levels = c("Female", "Male")))
  ch <- tibble(sex = c("Female", "M", "M", NA, "Male"))
  out <- label_loss(ch, decode, cols = "sex")
  expect_equal(out$n_values, 4)
  expect_equal(out$n_lost, 2)
  expect_equal(out$lost_values, "M")
})

test_that("invisible characters are detected", {
  expect_equal(n_invisible_chars(c("ok", "zero​width", "nb sp", NA)), 2)
})

resp_fixture <- function() tibble(
  dataset_name = "D", language = "L", form = "WG",
  data_id = rep(1:3, each = 2),
  value = c("produces", NA, NA, NA, "understands", NA),
  produces = c(TRUE, FALSE, NA, NA, FALSE, NA),
  understands = c(TRUE, FALSE, NA, NA, TRUE, NA))

test_that("missingness_summary separates empty and no-information admins", {
  out <- missingness_summary(resp_fixture())
  expect_equal(out$n_admins, 3)
  expect_equal(out$n_empty, 1)    # admin 2: no answered item
  expect_equal(out$n_noinfo, 1)   # admin 2: no produces/understands either
  expect_equal(out$share_prod_na, 3 / 6)
})

test_that("missingness_changes flags a jump in missing produces", {
  base <- tibble(dataset_name = c("D", "E"), language = "L", form = "WG",
                 share_prod_na = c(0, 0.1), n_empty = c(0L, 0L))
  cand <- tibble(dataset_name = c("D", "E"), language = "L", form = "WG",
                 share_prod_na = c(0.6, 0.12), n_empty = c(0L, 0L))
  expect_equal(missingness_changes(base, cand)$dataset_name, "D")
})

test_that("production_mismatch compares totals with item codes", {
  admins <- tibble(data_id = 1:3, dataset_name = "D", language = "L", form = "WS",
                   production = c(2L, 0L, 5L))
  sums <- tibble(data_id = 1:3, n_produced = c(2L, 0L, 4L))
  out <- production_mismatch(admins, sums)
  expect_equal(out$n_mismatch, 1)
  # a missing total is fine for a fully missing administration, not otherwise
  admins$production <- c(NA, NA, 4L)
  expect_equal(production_mismatch(admins, sums)$n_mismatch, 1)
})

test_that("trace_lost_keys recognises merged children and reformatted ids", {
  lost <- tibble(dataset_origin_name = c("D_WG", "D_WS", "L"), study_internal_id = c("7", "8", "009"),
                 child_id = c(1L, 2L, 3L))
  adm_base <- tibble(data_id = 1:4, child_id = c(1L, 2L, 3L, 4L))
  adm_cand <- tibble(data_id = 1:4, child_id = c(10L, 11L, 12L, 13L))
  cand <- tibble(child_id = c(10L, 11L, 12L), dataset_origin_name = c("D", "D", "L"),
                 study_internal_id = c("7", "8", "9"))
  out <- trace_lost_keys(lost, adm_base, adm_cand, cand)
  expect_equal(sum(out$n[out$how == "same study id, new dataset_origin_name"]), 2)
  expect_equal(sum(out$n[out$how == "leading zeros dropped"]), 1)
  # administrations re-keyed as well: still recognised by name and stripped id
  out2 <- trace_lost_keys(lost[3, ], adm_base, tibble(data_id = 99L, child_id = 12L), cand)
  expect_equal(out2$how, "leading zeros dropped")
})

test_that("item_alignment separates aligned from scrambled datasets", {
  set.seed(1)
  items <- tibble(item_id = paste0("i", 1:60), category = rep(c("a", "b", "c"), 20),
                  difficulty = runif(60))
  mk <- function(ds, perm = FALSE, n = 100) {
    d <- items
    if (perm) d$difficulty <- sample(d$difficulty)
    tibble(language = "L", form = "WG", dataset_name = ds, item_id = d$item_id,
           category = d$category, age = 18L, n = n,
           k = round(n * (d$difficulty + rnorm(60, 0, 0.02)) |> pmin(n) |> pmax(0)))
  }
  props <- bind_rows(mk("ref1"), mk("ref2"), mk("good"), mk("scrambled", perm = TRUE),
                     mk("tiny", n = 5))
  out <- item_alignment(props)
  r <- setNames(out$r_within, out$dataset_name)
  expect_gt(r[["good"]], 0.8)   # reference pool includes the scrambled set
  expect_lt(r[["scrambled"]], 0.5)
  expect_true(is.na(r[["tiny"]]))   # too few children to judge
})

test_that("id_stability finds reassigned child_ids and lost natural keys", {
  base <- tibble(child_id = 1:4, dataset_origin_name = "D",
                 study_internal_id = c("001", "002", "003", "004"))
  cand <- tibble(child_id = c(1L, 2L, 9L, 4L), dataset_origin_name = "D",
                 study_internal_id = c("001", "002", "003", "4"))  # leading zero lost
  s <- id_stability(base, cand)
  expect_equal(s$n_keys_lost, 1)
  expect_equal(s$n_child_id_changed, 1)
})

test_that("derived_status tells fresh, stale and wrong apart", {
  local <- list(t = c(10, 5.0)); base <- list(t = c(8, 4.0))
  expect_true(derived_status(list(t = c(10, 5.0)), local, base)$matches_local)
  expect_true(derived_status(list(t = c(8, 4.0)), local, base)$same_as_baseline)
  out <- derived_status(list(t = c(10, 6.0)), local, base)
  expect_false(out$matches_local || out$same_as_baseline)
})

test_that("demote_known only demotes fully tracked FAILs", {
  known <- tibble(check = "c", dataset_name = "A", issue = "url")
  expect_equal(demote_known("FAIL", "c", tibble(dataset_name = "A"), known)$level, "WARN")
  expect_equal(demote_known("FAIL", "c", tibble(dataset_name = c("A", "B")), known)$level, "FAIL")
  expect_equal(demote_known("FAIL", "other", tibble(dataset_name = "A"), known)$level, "FAIL")
  expect_equal(demote_known("PASS", "c", NULL, known)$level, "PASS")
})
