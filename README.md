# wordbank-datapage

A static rebuild of [wordbank.stanford.edu](http://wordbank.stanford.edu) on the
[datapages](https://github.com/datapages/datapage) infrastructure: data hosted on
[Redivis](https://redivis.com/datapages) (versioned, free), site built with Quarto,
visualization in-browser with Observable Plot. Intended to nondestructively supersede
the Django + Shiny stack ([wordbank](https://github.com/langcog/wordbank),
[wordbank-shiny](https://github.com/langcog/wordbank-shiny)).

## Architecture

```
raw contributed data --langcog/wordbank-import-->  Redivis: datapages.wordbank `next` (core tables)
Redivis `next`       --etl/ (this repo)-------->   derived tables, audit, release
Redivis (released)   --etl/write_site_slices.R-->  slices/ --> Quarto/OJS site (GitHub Pages)
```

See [docs/RELEASING.md](docs/RELEASING.md) for the release workflow.

## Tables

Core (shaped like the corresponding `wordbankr` return values):

| table | grain | source |
|---|---|---|
| `instruments` | language-form | `get_instruments()` |
| `datasets` | contributed dataset (carries `license`, incl. CC-BY-NC) | `get_datasets()` |
| `administrations` | child × test | `get_administration_data(include_* = TRUE)` |
| `children` | child | distinct child rows from administrations |
| `language_exposures` | administration × language | unnested from administrations |
| `health_conditions` | child × condition | unnested from administrations |
| `items` | item × instrument | `get_item_data()` |
| `item_responses` | administration × item (long) | `get_instrument_data()` per instrument |

Derived (power the site's visualizations):

| table | grain | replaces |
|---|---|---|
| `item_summaries` | instrument × item × age × measure → proportion | item_trajectories / item_data apps |
| `uni_lemma_summaries` | language × uni_lemma × age × measure → proportion | uni_lemmas app (`all_prop_data.feather`) |
| `vocab_summaries` | instrument × measure × age → empirical quantiles | vocab_norms app (model fits deferred) |

## ETL and releases

New data are imported into the unreleased `next` version of the Redivis dataset by
[langcog/wordbank-import](https://github.com/langcog/wordbank-import). Recomputing the
derived tables, auditing the candidate and releasing it are done here: see
[docs/RELEASING.md](docs/RELEASING.md). `etl/extract_wordbank.R` is the original
extraction from the legacy MySQL database and is no longer part of a release.
