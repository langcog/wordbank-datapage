# Releasing a new version of the Wordbank data

*Drafted with Claude Opus 5.5; review before relying on it.*

A Wordbank release is a new version of the
[datapages.wordbank](https://stanford.redivis.com/datasets/627v-9ewzpdvz0) dataset on
Redivis, followed by a rebuild of this site. Released versions are immutable and
permanent, so everything below happens in the unreleased **`next`** version, and nothing
is released until the audit passes.

## Who does what

| step | who | where |
|---|---|---|
| 1. import new or corrected data into `next` | data import maintainer (Alvin) | [langcog/wordbank-import](https://github.com/langcog/wordbank-import) |
| 2–6. derived tables, audit, release | site maintainer | this repo, `etl/` |
| 7. site rebuild | site maintainer | this repo |
| 8. package and announcements | wordbankr maintainer (Mika) | [langcog/wordbankr](https://github.com/langcog/wordbankr) |

The import pipeline uploads the **core tables** (`instruments`, `datasets`, `children`,
`administrations`, `items`, `item_responses`, `language_exposures`,
`health_conditions`). It does **not** recompute the **derived tables**
(`item_summaries`, `uni_lemma_summaries`, `vocab_summaries`, `aoa`, `item_embeddings`).
Releasing straight from the import leaves those stale; this happened with v3.4.

## Steps

Run from the repo root with `REDIVIS_API_TOKEN` in `.secrets`. Prefix `Rscript` with
`RENV_CONFIG_AUTOLOADER_ENABLED=FALSE` if renv is active.

```sh
# 1. (import maintainer) upload corrected core tables into `next`, then say so

# 2. pull the candidate: core tables, then item responses (~1 hour, resumable)
rm -rf data/item_responses
Rscript etl/fetch_redivis_tables.R next --all
Rscript etl/fetch_item_responses.R next

# 3. recompute the derived tables from it
Rscript etl/compute_derived.R      # item, uni-lemma and vocabulary summaries (~2 min)
Rscript etl/compute_aoa.R          # ages of acquisition (~5 min)
Rscript etl/compute_embeddings.R   # embeds only new word definitions; needs GEMINI_API_KEY

# 4. upload them into `next` (replaces each table; refuses files that lose data)
Rscript etl/upload_redivis.R --tables item_summaries,uni_lemma_summaries,vocab_summaries,aoa,item_embeddings

# 5. audit `next` against the current release
Rscript etl/audit_release.R        # writes audits/next_<date>.md; exit 1 on any FAIL

# 6. release (refuses without a clean audit from today)
Rscript etl/release_next.R "What changed: new datasets, fixes, issue numbers."

# 7. rebuild the site from the released data
Rscript etl/write_site_slices.R
git add slices/responses slices/networks audits && git commit && git push   # push deploys
```

Step 8, after the release: the wordbankr maintainer runs the package's
`tests/testthat/test-current-release.R` (also run nightly in CI), and release notes go
out if the release is user-visible.

## The audit

`etl/audit_release.R` compares the candidate with the current release. Every check exists
because its failure reached a candidate at least once.

| check | level | what it catches | first seen |
|---|---|---|---|
| one upload per table | FAIL | uploads within one unreleased version append, so a re-upload doubles a table | v1.1, `next` 2026-09 |
| unique keys | FAIL | duplicate administrations, children, items, or (data_id, item_id) responses | v3.0 |
| joins resolve | FAIL | administrations pointing at missing children, datasets or instruments | v3.0 |
| responses match items | FAIL | responses whose `item_id` isn't in `items` (Nazzi's `#N/A`), which drop out of every join | v3.0, found 2026-12 |
| demographic labels decode in wordbankr | FAIL | a label the package doesn't know (`M`, `bachelor`, `Ninth`) becomes NA for every user | v3.0 |
| production totals match item codes | FAIL above 1% of a dataset | totals that don't equal the produced word items (a missing total is fine for a fully missing administration) | v3.0, found 2026-12 |
| derived tables are recomputed | FAIL | derived tables left from the previous version | v3.4 |
| missingness did not jump | WARN | blanks that mean "no" recoded as missing, or administrations with no answers | v3.0, `next` 2026-10 |
| item-level data line up across datasets | WARN below r = 0.8 | answers attached to the wrong items; scored on comprehension for WG-type forms, where production is mostly zero | Elison, v3.4 |
| natural keys persist | WARN | a `dataset_origin_name` + `study_internal_id` that disappears, traced through its administrations: children merged under a new dataset name, or a reformatted study id; either breaks the Peekbank crosswalk | `next` 2026-10 and 2026-12 |
| child_ids changed | INFO | `child_id` renumbered for an unchanged key. Merges do this; `child_id` is not a persistent identifier | — |
| no invisible characters in citations | WARN | zero-width and non-breaking spaces pasted into citations | v3.0 |

FAILs block the release. A WARN can be accepted, but write the decision down: either in
the release notes or in an issue on wordbank-import.

A new check will often catch a problem that is already in released data. That shouldn't
hold up a release that doesn't make it worse: file an issue, add a row to
`etl/audit_known_issues.csv` (check, dataset, issue link), and the audit reports that
FAIL as a WARN, for those datasets only. Remove the row once the issue is fixed. Some WARNs are expected every time.
For example, a few datasets have known poor item alignment:

- **Kern** (French (French) WS) and **Fernald** (Spanish (Mexican) WS and WG): reported to
  have items shuffled within categories that can't be recovered. The Fernald source file
  codes nearly every word as produced.
- **Tardif** (Mandarin (Beijing) WS): vocabulary far above every other sample at the same
  ages. Its items line up, but its levels don't.

The audit reads child identifiers but prints only counts and dataset names. Keep it that
way: reports are committed to this public repo.

## Versions

Version numbers follow the data. A minor bump (v3.3 → v3.4) adds or corrects data. A
major bump (v2.0 → v3.0) changes table structure or codings; wordbankr absorbs these so
its output stays the same, and any difference users would see goes in the package NEWS.
Redivis assigns the number when the version is released.

## Things that have gone wrong

- **Stale derived tables.** The import pipeline doesn't recompute them, and releasing
  without step 3 ships last version's summaries under the new tag.
- **Doubled tables.** Uploading into an unreleased version appends. `upload_redivis.R
  --tables` deletes the table's existing uploads first. Anything else that uploads must
  do the same.
- **Unordered responses.** Redivis returns rows in no fixed order. `write_site_slices.R`
  sorts them; unsorted, the committed response slices are ~20× larger.
- **Word-level exclusions.** `etl/word_level_exclusions.R` keeps datasets with
  known-bad item data out of the site's word-level views (trajectories, cross-linguistic,
  networks, downloads). Empty it once the import is fixed, and update the note on the
  Data page to match.
