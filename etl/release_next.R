#!/usr/bin/env Rscript
# Release the unreleased "next" version of the Wordbank dataset on Redivis.
# Refuses unless today's audit (etl/audit_release.R) found no FAILs. Applies
# the dataset/table/variable documentation first, then releases, then renames
# the audit report after the new version tag. See docs/RELEASING.md.
#
#   Rscript etl/release_next.R "release notes"

suppressMessages(library(redivis))
if (file.exists(".secrets")) readRenviron(".secrets")

notes <- commandArgs(trailingOnly = TRUE)
if (length(notes) != 1 || nchar(notes) < 20) stop("give the release notes as one argument")

audit <- file.path("audits", sprintf("next_%s.md", format(Sys.Date())))
if (!file.exists(audit)) stop("no audit from today: run etl/audit_release.R first")
if (!any(grepl("^\\*\\*0 FAIL", readLines(audit)))) stop(audit, " has FAILs; not releasing")

message("applying documentation")
source("etl/set_metadata.R")

old <- redivis$organization("datapages")$dataset("wordbank:627v"); old$get()
message("releasing next (current release: ", old$properties$version$tag, ")")
redivis$organization("datapages")$dataset("wordbank:627v", version = "next")$release(release_notes = notes)

Sys.sleep(15)
new <- redivis$organization("datapages")$dataset("wordbank:627v"); new$get()
tag <- new$properties$version$tag
if (identical(tag, old$properties$version$tag)) stop("release did not take: current is still ", tag)
file.rename(audit, file.path("audits", sprintf("%s_%s.md", tag, format(Sys.Date()))))
message("released ", tag)
