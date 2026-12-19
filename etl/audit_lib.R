# Check functions for etl/audit_release.R. Each takes data frames and returns a
# small summary; none touches the network, so all are tested offline in
# tests/test-audit_lib.R. Every check here exists because its failure mode
# reached a candidate release at least once (see docs/RELEASING.md).

suppressMessages(library(dplyr))

# rows sharing a key with an earlier row
n_duplicate_keys <- function(df, keys) {
  sum(duplicated(df[keys]))
}

# distinct keys in `child` with no match in `parent`
n_orphans <- function(child, parent, keys) {
  nrow(anti_join(distinct(child[keys]), distinct(parent[keys]), by = keys))
}

# demographic values that `decode` (wordbankr's factor coding) turns into NA:
# a label the package doesn't know silently becomes missing for every user
label_loss <- function(children, decode,
                       cols = c("sex", "birth_order", "caregiver_education",
                                "ethnicity", "race")) {
  for (col in setdiff(cols, names(children))) children[[col]] <- NA_character_
  decoded <- decode(children[cols])
  bind_rows(lapply(cols, function(col) {
    raw <- as.character(children[[col]])
    lost <- !is.na(raw) & is.na(decoded[[col]])
    tibble(column = col, n_values = sum(!is.na(raw)), n_lost = sum(lost),
           lost_values = paste(sort(unique(raw[lost])), collapse = " | "))
  }))
}

# strings containing zero-width spaces, byte-order marks or non-breaking spaces
n_invisible_chars <- function(x) {
  sum(grepl("[​﻿ ]", x), na.rm = TRUE)
}

# Per dataset x instrument: word responses with produces missing, and
# administrations with no answered word item (all `value` NA) or no
# information at all (all `produces` and `understands` NA).
# `resp`: dataset_name, language, form, data_id, value, produces, understands
# (word items only).
missingness_summary <- function(resp) {
  per_admin <- resp |>
    group_by(dataset_name, language, form, data_id) |>
    summarise(answered = sum(!is.na(value)),
              informative = sum(!is.na(produces) | !is.na(understands)),
              .groups = "drop")
  per_resp <- resp |>
    group_by(dataset_name, language, form) |>
    summarise(n_resp = n(), n_prod_na = sum(is.na(produces)), .groups = "drop")
  per_admin |>
    group_by(dataset_name, language, form) |>
    summarise(n_admins = n(), n_empty = sum(answered == 0),
              n_noinfo = sum(informative == 0), .groups = "drop") |>
    inner_join(per_resp, by = c("dataset_name", "language", "form")) |>
    mutate(share_prod_na = n_prod_na / n_resp)
}

# datasets whose share of missing `produces` rose by more than `jump`, or that
# gained empty administrations, between two missingness summaries
missingness_changes <- function(baseline, candidate, jump = 0.05) {
  candidate |>
    left_join(baseline |> select(dataset_name, language, form,
                                 share_prod_na_base = share_prod_na,
                                 n_empty_base = n_empty),
              by = c("dataset_name", "language", "form")) |>
    mutate(share_prod_na_base = coalesce(share_prod_na_base, 0),
           n_empty_base = coalesce(n_empty_base, 0L)) |>
    filter(share_prod_na - share_prod_na_base > jump | n_empty > n_empty_base)
}

# Administrations whose stored production total differs from the number of
# word items coded `produces`. A missing total is consistent only with no
# produced items (a fully missing administration). `word_sums`: data_id, n_produced.
production_mismatch <- function(admins, word_sums) {
  admins |>
    inner_join(word_sums, by = "data_id") |>
    mutate(mismatch = if_else(is.na(production), n_produced > 0,
                              production != n_produced)) |>
    group_by(dataset_name, language, form) |>
    summarise(n_admins = n(), n_mismatch = sum(mismatch), .groups = "drop") |>
    filter(n_mismatch > 0)
}

# Does each dataset's item-level data line up with the rest of its instrument?
# For every dataset, correlate its per-item proportions (k/n: the caller passes
# comprehension for WG-type forms, where production is mostly floor) with those
# of all other datasets on the same instrument at the same ages, after
# centring within category, so the score reflects item identity rather than
# category difficulty. Clean datasets score about 0.9; answers attached to the
# wrong items score near 0 (Elison in v3.4: 0.01).
# `props`: language, form, dataset_name, item_id, category, age,
#          n (children answering), k (children producing, or understanding)
item_alignment <- function(props, min_children = 20, min_reference = 50) {
  props |>
    group_by(language, form) |>
    group_modify(function(inst, key) {
      sizes <- inst |>
        group_by(dataset_name, age) |>
        summarise(n = max(n), .groups = "drop")
      bind_rows(lapply(unique(inst$dataset_name), function(ds) {
        own <- inst |> filter(dataset_name == ds)
        ref <- inst |> filter(dataset_name != ds, age %in% own$age)
        n_own <- sum(sizes$n[sizes$dataset_name == ds])
        n_ref <- sum(sizes$n[sizes$dataset_name != ds & sizes$age %in% own$age])
        out <- tibble(dataset_name = ds, n_children = n_own, n_reference = n_ref,
                      n_items = NA_integer_, r_within = NA_real_)
        if (n_own < min_children || n_ref < min_reference) return(out)
        p <- function(d) d |> group_by(item_id, category) |>
          summarise(p = sum(k) / sum(n), .groups = "drop")
        j <- inner_join(p(own), p(ref), by = c("item_id", "category"),
                        suffix = c("_own", "_ref")) |>
          filter(is.finite(p_own), is.finite(p_ref)) |>
          group_by(category) |>
          mutate(c_own = p_own - mean(p_own), c_ref = p_ref - mean(p_ref)) |>
          ungroup()
        out$n_items <- nrow(j)
        if (nrow(j) >= 10 && sd(j$c_own) > 0 && sd(j$c_ref) > 0) {
          out$r_within <- cor(j$c_own, j$c_ref)
        }
        out
      }))
    }) |>
    ungroup()
}

# Persistence of child identifiers between two `children` tables
# (child_id, dataset_origin_name, study_internal_id). The natural key is
# dataset_origin_name + study_internal_id; external projects (Peekbank) link on
# it, so it must survive, and the child_id behind it should not change.
id_stability <- function(baseline, candidate) {
  key <- c("dataset_origin_name", "study_internal_id")
  norm <- function(d) d |>
    mutate(study_internal_id = as.character(study_internal_id)) |>
    filter(!is.na(study_internal_id), study_internal_id != "")
  b <- norm(baseline); c <- norm(candidate)
  m <- inner_join(b |> select(all_of(key), child_id),
                  c |> select(all_of(key), child_id),
                  by = key, suffix = c("_base", "_cand"),
                  relationship = "many-to-many")
  lost <- anti_join(distinct(b[key]), distinct(c[key]), by = key)
  list(
    n_baseline = nrow(baseline), n_candidate = nrow(candidate),
    n_keys_lost = nrow(lost),
    keys_lost_by_dataset = lost |> count(dataset_origin_name, name = "n_lost"),
    lost = semi_join(b, lost, by = key) |> select(all_of(key), child_id),
    n_child_id_changed = n_distinct(m$child_id_base[m$child_id_base != m$child_id_cand]),
    changed_by_dataset = m |> filter(child_id_base != child_id_cand) |>
      distinct(dataset_origin_name, child_id_base) |>
      count(dataset_origin_name, name = "n_changed")
  )
}

# Where did natural keys that vanished go? Follows each lost key's child through
# its administrations (data_id is mostly stable) to the candidate's child, and
# classifies: same study id under a new dataset_origin_name (children merged
# across forms), study id reformatted, or untraceable.
# `lost`: dataset_origin_name, study_internal_id, child_id (baseline);
# `adm_base`, `adm_cand`: data_id, child_id; `cand_children`: child_id,
# dataset_origin_name, study_internal_id.
trace_lost_keys <- function(lost, adm_base, adm_cand, cand_children) {
  map <- inner_join(adm_base, adm_cand, by = "data_id", suffix = c("_base", "_cand")) |>
    distinct(child_id_base, child_id_cand)
  lost |>
    mutate(study_internal_id = as.character(study_internal_id),
           sid_strip = sub("^0+", "", study_internal_id)) |>
    left_join(map, by = c("child_id" = "child_id_base"), relationship = "many-to-many") |>
    left_join(cand_children |> transmute(child_id, origin_new = dataset_origin_name,
                                         sid_new = as.character(study_internal_id)),
              by = c("child_id_cand" = "child_id")) |>
    # administrations re-keyed too: fall back to the same dataset name with the
    # study id compared up to leading zeros
    left_join(cand_children |> transmute(dataset_origin_name, sid_strip = sub("^0+", "", as.character(study_internal_id)),
                                         sid_by_name = as.character(study_internal_id)) |>
                distinct(dataset_origin_name, sid_strip, .keep_all = TRUE),
              by = c("dataset_origin_name", "sid_strip")) |>
    mutate(how = case_when(
      !is.na(child_id_cand) & study_internal_id == sid_new ~ "same study id, new dataset_origin_name",
      !is.na(child_id_cand) & sub("^0+", "", study_internal_id) == sub("^0+", "", sid_new) ~ "leading zeros dropped",
      !is.na(child_id_cand) ~ "study id changed",
      !is.na(sid_by_name) ~ "leading zeros dropped",
      TRUE ~ "not traceable")) |>
    distinct(dataset_origin_name, study_internal_id, how, origin_new) |>
    count(dataset_origin_name, how, origin_new, name = "n")
}

# Do the derived tables on Redivis match what compute_derived.R etc. produce
# locally? `remote`, `local`, `baseline`: named lists of c(rows, checksum).
derived_status <- function(remote, local, baseline, tol = 1e-6) {
  bind_rows(lapply(names(local), function(t) {
    same <- function(a, b) !is.null(a) && !is.null(b) && a[1] == b[1] &&
      abs(a[2] - b[2]) <= tol * max(1, abs(b[2]))
    tibble(table = t, rows_remote = remote[[t]][1], rows_local = local[[t]][1],
           matches_local = same(remote[[t]], local[[t]]),
           same_as_baseline = same(remote[[t]], baseline[[t]]))
  }))
}

# A FAIL whose every flagged dataset has a filed issue for that check (see
# etl/audit_known_issues.csv) is demoted to WARN, so a problem already in
# released data doesn't block the next release once it is tracked. Anything
# new in the same check still FAILs. `known`: check, dataset_name, issue.
demote_known <- function(level, check, table, known) {
  if (level != "FAIL" || is.null(table) || !"dataset_name" %in% names(table)) {
    return(list(level = level, note = ""))
  }
  k <- known[known$check == check, ]
  flagged <- unique(table$dataset_name)
  if (length(flagged) == 0 || !all(flagged %in% k$dataset_name)) {
    return(list(level = level, note = ""))
  }
  list(level = "WARN", note = paste("Known issue, tracked in:",
                                    paste(unique(k$issue[k$dataset_name %in% flagged]), collapse = ", ")))
}
