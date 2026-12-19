#!/usr/bin/env Rscript
# Audit a candidate Wordbank release against the previous one, before it is
# released. Writes audits/<candidate>_<date>.md and exits 1 if any check FAILs.
# See docs/RELEASING.md for where this sits in the release workflow.
#
#   Rscript etl/audit_release.R [candidate] [baseline]
#     candidate  version to audit (default "next", the unreleased version)
#     baseline   version to compare against (default: the current release)
#
# Needs the candidate's core tables and item responses in data/ (from
# fetch_redivis_tables.R <candidate> --all and fetch_item_responses.R
# <candidate>) and, to check the derived tables, the locally recomputed
# derived parquet files. Item-level checks read the local files; everything
# else queries Redivis. Prints only counts and dataset names, never child
# identifiers.

suppressMessages({
  library(redivis)
  library(arrow)
  library(dplyr)
  library(purrr)
})
source("etl/audit_lib.R")
if (file.exists(".secrets")) readRenviron(".secrets")

args <- commandArgs(trailingOnly = TRUE)
candidate <- if (length(args) >= 1) args[[1]] else "next"
dataset <- function(v = NULL) redivis$organization("datapages")$dataset("wordbank:627v", version = v)
baseline <- if (length(args) >= 2) args[[2]] else { d <- dataset(); d$get(); d$properties$version$tag }
ref <- function(v, t) sprintf("`datapages.wordbank:627v:%s.%s`", gsub(".", "_", v, fixed = TRUE), t)
q <- function(sql) redivis$query(sql)$to_tibble()

core_tables <- c("instruments", "datasets", "children", "administrations",
                 "items", "language_exposures", "health_conditions", "item_responses")
derived_tables <- c("item_summaries", "uni_lemma_summaries", "vocab_summaries",
                    "aoa", "item_embeddings")

known <- read.csv("etl/audit_known_issues.csv")
results <- list()
add <- function(level, check, detail = "", table = NULL) {
  d <- demote_known(level, check, table, known)
  if (nzchar(d$note)) { level <- d$level; detail <- paste(detail, d$note, sep = ". ") }
  results[[length(results) + 1]] <<- list(level = level, check = check,
                                          detail = detail, table = table)
  message(sprintf("[%s] %s %s", level, check, detail))
}
md_table <- function(d, max_rows = 40) {
  if (is.null(d) || nrow(d) == 0) return("")
  d <- head(as.data.frame(d), max_rows)
  fmt <- function(x) if (is.numeric(x)) ifelse(abs(x - round(x)) < 1e-9, format(round(x), big.mark = ","), sprintf("%.3f", x)) else as.character(x)
  cells <- do.call(cbind, lapply(d, fmt))   # a matrix even for a single row
  rows <- apply(cells, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  paste(c(paste0("| ", paste(names(d), collapse = " | "), " |"),
          paste0("|", strrep("---|", ncol(d))), rows), collapse = "\n")
}

message("auditing ", candidate, " against ", baseline)

# ---- local copy really is the candidate -----------------------------------
admins <- read_parquet("data/administrations.parquet")
n_remote_admins <- q(sprintf("SELECT COUNT(*) n FROM %s", ref(candidate, "administrations")))$n
if (nrow(admins) != n_remote_admins) {
  stop("data/ does not hold ", candidate, " (", nrow(admins), " local vs ",
       n_remote_admins, " remote administrations); fetch it first")
}
children <- read_parquet("data/children.parquet")
items <- read_parquet("data/items.parquet")
datasets <- read_parquet("data/datasets.parquet")
instruments <- read_parquet("data/instruments.parquet")

# ---- row counts and uploads -----------------------------------------------
counts <- map_dfr(c(core_tables, derived_tables), function(t) tibble(
  table = t,
  baseline = q(sprintf("SELECT COUNT(*) n FROM %s", ref(baseline, t)))$n,
  candidate = q(sprintf("SELECT COUNT(*) n FROM %s", ref(candidate, t)))$n)) |>
  mutate(change = candidate - baseline)
add("INFO", "row counts", table = counts)

if (candidate == "next") {
  ds <- dataset("next")
  ups <- map_dfr(setdiff(c(core_tables, derived_tables), "item_responses"), function(t)
    tibble(table = t, uploads = length(ds$table(t)$list_uploads())))
  bad <- filter(ups, uploads != 1)
  # uploads within one unreleased version combine, so two uploads double a table
  add(if (nrow(bad)) "FAIL" else "PASS", "one upload per table",
      if (nrow(bad)) "tables with more or fewer than one upload" else "", bad)
}

# ---- keys and joins ---------------------------------------------------------
keys <- list(administrations = list(admins, "data_id"),
             children = list(children, "child_id"),
             datasets = list(datasets, "dataset_id"),
             instruments = list(instruments, c("language", "form")),
             items = list(items, c("language", "form", "item_id")))
dups <- map_dfr(names(keys), function(t) tibble(table = t,
  key = paste(keys[[t]][[2]], collapse = " + "),
  duplicates = n_duplicate_keys(keys[[t]][[1]], keys[[t]][[2]])))
dup_resp <- q(sprintf("SELECT COUNT(*) n FROM (SELECT data_id, item_id FROM %s GROUP BY 1, 2 HAVING COUNT(*) > 1)",
                      ref(candidate, "item_responses")))$n
dups <- bind_rows(dups, tibble(table = "item_responses", key = "data_id + item_id", duplicates = dup_resp))
add(if (any(dups$duplicates > 0)) "FAIL" else "PASS", "unique keys", table = filter(dups, duplicates > 0))

orph <- tibble(
  check = c("administrations without a child", "administrations without a dataset",
            "administrations without an instrument"),
  n = c(n_orphans(admins, children, "child_id"),
        n_orphans(admins, datasets, c("dataset_name", "language", "form")),
        n_orphans(admins, instruments, c("language", "form"))))
add(if (any(orph$n > 0)) "FAIL" else "PASS", "joins resolve", table = filter(orph, n > 0))

# ---- labels and text ---------------------------------------------------------
decode <- wordbankr:::factor_demographics
loss <- label_loss(children, decode)
add(if (any(loss$n_lost > 0)) "FAIL" else "PASS",
    sprintf("demographic labels decode in wordbankr %s", packageVersion("wordbankr")),
    "values the package would turn into NA", filter(loss, n_lost > 0))

inv <- n_invisible_chars(datasets$citation) + n_invisible_chars(datasets$contributor)
add(if (inv > 0) "WARN" else "PASS", "no invisible characters in citations",
    if (inv > 0) paste(inv, "strings") else "")

# ---- item-level checks (local files) ----------------------------------------
word_items <- items |> filter(item_kind == "word") |> select(language, form, item_id, category) |>
  left_join(instruments |> select(language, form, form_type), by = c("language", "form"))
adm_small <- admins |> select(data_id, dataset_name, age, in_age_range)
miss <- list(); sums <- list(); props <- list(); orphan_resp <- list()
for (f in list.files("data/item_responses", full.names = TRUE)) {
  r_all <- read_parquet(f, col_select = c("language", "form", "data_id", "item_id",
                                          "value", "produces", "understands"))
  orphan_resp[[f]] <- r_all |> anti_join(items, by = c("language", "form", "item_id")) |>
    inner_join(adm_small, by = "data_id") |>
    count(dataset_name, language, form, item_id, name = "n_responses")
  r <- r_all |>
    inner_join(word_items, by = c("language", "form", "item_id")) |>
    inner_join(adm_small, by = "data_id")
  if (nrow(r) == 0) next
  miss[[f]] <- missingness_summary(r)
  sums[[f]] <- r |> group_by(data_id) |> summarise(n_produced = sum(produces %in% TRUE), .groups = "drop")
  # WG production is mostly at floor, so align WG-type forms on comprehension
  r$score <- if (identical(r$form_type[1], "WG")) r$understands else r$produces
  props[[f]] <- r |> filter(in_age_range, !is.na(score)) |>
    group_by(language, form, dataset_name, item_id, category, age) |>
    summarise(n = n(), k = sum(score), .groups = "drop")
}
miss <- bind_rows(miss)

orph_r <- bind_rows(orphan_resp)
add(if (nrow(orph_r)) "FAIL" else "PASS", "responses match items",
    "responses whose item_id is not in `items` (they drop out of every join)", orph_r)

pm <- production_mismatch(admins, bind_rows(sums)) |>
  mutate(share = n_mismatch / n_admins)
add(if (any(pm$share > 0.01)) "FAIL" else if (nrow(pm)) "WARN" else "PASS",
    "production totals match item codes",
    "administrations whose `production` differs from the count of produced word items", pm)

base_miss <- q(sprintf("
  SELECT a.dataset_name, a.language, a.form, COUNT(*) n_resp,
         COUNTIF(r.produces IS NULL) n_prod_na
  FROM %s r JOIN %s i ON r.language = i.language AND r.form = i.form AND r.item_id = i.item_id
  JOIN %s a ON r.data_id = a.data_id
  WHERE i.item_kind = 'word' GROUP BY 1, 2, 3",
  ref(baseline, "item_responses"), ref(baseline, "items"), ref(baseline, "administrations"))) |>
  mutate(share_prod_na = n_prod_na / n_resp, n_empty = 0L)
base_empty <- q(sprintf("
  SELECT a.dataset_name, a.language, a.form, COUNTIF(s.k = 0) n_empty FROM %s a JOIN (
    SELECT r.data_id, COUNTIF(r.value IS NOT NULL) k FROM %s r JOIN %s i
      ON r.language = i.language AND r.form = i.form AND r.item_id = i.item_id
    WHERE i.item_kind = 'word' GROUP BY 1) s USING (data_id) GROUP BY 1, 2, 3",
  ref(baseline, "administrations"), ref(baseline, "item_responses"), ref(baseline, "items")))
base_miss <- base_miss |> select(-n_empty) |>
  left_join(base_empty, by = c("dataset_name", "language", "form"))
mc <- missingness_changes(base_miss, miss) |>
  transmute(dataset_name, language, form, n_admins,
            empty_admins = n_empty, prod_missing = share_prod_na)
add(if (nrow(mc)) "WARN" else "PASS", "missingness did not jump",
    "datasets where missing `produces` rose > 5 points or empty administrations appeared; a blank may mean 'no', not 'missing'",
    mc)

al <- item_alignment(bind_rows(props)) |> filter(!is.na(r_within))
low <- al |> filter(r_within < 0.8) |> arrange(r_within)
add(if (nrow(low)) "WARN" else "PASS", "item-level data line up across datasets",
    sprintf("within-category r with the rest of the instrument (comprehension for WG-type forms, production otherwise); %d datasets scored, flagged below 0.8", nrow(al)),
    low)

# ---- identifiers -----------------------------------------------------------
base_children <- dataset(baseline)$table("children")$to_tibble()
ids <- id_stability(base_children, children)
base_adm <- dataset(baseline)$table("administrations")$to_tibble() |> select(data_id, child_id)
traced <- trace_lost_keys(ids$lost, base_adm, admins |> select(data_id, child_id), children)
add(if (ids$n_keys_lost > 0) "WARN" else "PASS", "natural keys persist",
    sprintf("%d natural keys (dataset_origin_name + study_internal_id) gone, traced through their administrations. Crosswalks keyed on the old names (Peekbank) must be updated.",
            ids$n_keys_lost), traced)
add("INFO", "child_ids changed for unchanged keys",
    sprintf("%d child_ids changed although the natural key did not; merges renumber children, and child_id is not a persistent identifier",
            ids$n_child_id_changed), ids$changed_by_dataset)

# ---- derived tables --------------------------------------------------------
checksum_sql <- c(item_summaries = "SUM(n_children) + SUM(IFNULL(prop, 0))",
                  uni_lemma_summaries = "SUM(n) + SUM(IFNULL(prop, 0))",
                  vocab_summaries = "SUM(n_children) + SUM(vocab)",
                  aoa = "SUM(IFNULL(aoa, 0))")
remote_sum <- function(v) map(set_names(names(checksum_sql)), function(t) {
  r <- q(sprintf("SELECT COUNT(*) n, %s s FROM %s", checksum_sql[[t]], ref(v, t)))
  c(r$n, r$s)
})
local_sum <- map(set_names(names(checksum_sql)), function(t) {
  f <- file.path("data", paste0(t, ".parquet"))
  if (!file.exists(f)) return(NULL)
  d <- read_parquet(f)
  s <- switch(t,
    item_summaries = sum(d$n_children) + sum(d$prop, na.rm = TRUE),
    uni_lemma_summaries = sum(d$n) + sum(d$prop, na.rm = TRUE),
    vocab_summaries = sum(d$n_children) + sum(d$vocab),
    aoa = sum(d$aoa, na.rm = TRUE))
  c(nrow(d), s)
})
dst <- derived_status(remote_sum(candidate), local_sum, remote_sum(baseline), tol = 1e-4)
stale <- filter(dst, !matches_local)
add(if (nrow(stale)) "FAIL" else "PASS", "derived tables are recomputed from this version",
    "tables on Redivis that differ from a local recompute (same_as_baseline = never recomputed)",
    stale)

# ---- report ------------------------------------------------------------------
levels <- map_chr(results, "level")
n_fail <- sum(levels == "FAIL"); n_warn <- sum(levels == "WARN")
dir.create("audits", showWarnings = FALSE)
path <- file.path("audits", sprintf("%s_%s.md", candidate, format(Sys.Date())))
lines <- c(sprintf("# Wordbank release audit: %s vs %s (%s)", candidate, baseline, Sys.Date()), "",
           "*Generated by etl/audit_release.R. Counts and dataset names only.*", "",
           sprintf("**%d FAIL, %d WARN, %d PASS.** FAILs block release; each WARN needs a decision recorded in the release notes or an issue.",
                   n_fail, n_warn, sum(levels == "PASS")), "")
for (r in results) {
  lines <- c(lines, sprintf("## %s: %s", r$level, r$check), "")
  if (nzchar(r$detail)) lines <- c(lines, r$detail, "")
  tb <- md_table(r$table)
  if (nzchar(tb)) lines <- c(lines, tb, "")
}
writeLines(lines, path)
message("\n", n_fail, " FAIL, ", n_warn, " WARN; report: ", path)
quit(status = if (n_fail > 0) 1 else 0)
