# release_static.R — pack the static page for its GitHub release.
#
# The static page (export_static.R writes static/) is published on GitHub Pages
# by .github/workflows/pages.yml. It is not in git: the whole folder goes up as
# one archive, static-site.tar.gz, attached to the release that DATA_RELEASE
# names, and the workflow deploys it as it is.
#
# The atlas is experimental, so there is one release, data-dev, and each upload
# overwrites its archive. A release named for a version, made once and never
# overwritten, can come when the maps are stable.
#
# Run from the repository's root, after export_static.R:
#   Rscript release_static.R
# It packs the archive and writes its notes to release/NOTES. It uploads
# nothing itself: upload_release.R does, run by hand.

tag <- "data-dev"
if (!file.exists(file.path("static", "index.html")) || !file.exists(file.path("static", "atlas", "cells.json"))) {
  stop("No static page: run build.R, depth.R and export_static.R first.")
}
meta <- readRDS(file.path(Sys.getenv("OBUSATLAS_DATA", "data"), "meta.rds"))

dir.create("release", showWarnings = FALSE)
archive <- file.path("release", "static-site.tar.gz")
unlink(archive)
# R's own tar writes plain archives, without the macOS extended attributes that
# GNU tar on the GitHub runner warns about. Paths are relative to static/.
old <- setwd("static")
utils::tar(file.path("..", archive), files = list.files(".", all.files = FALSE), compression = "gzip", tar = "internal")
setwd(old)

writeLines(tag, "DATA_RELEASE")
notes <- sprintf(paste0(
  "The static page of the atlas maps (experimental; overwritten by each upload). ",
  "Data built %s with obus %s from %s; page exported %s."),
  format(meta$built, "%Y-%m-%d"), meta$obus, meta$tables, format(Sys.Date()))
writeLines(notes, file.path("release", "NOTES"), useBytes = TRUE)

cat(sprintf("\n%s: %.1f MB, for release %s, which each upload overwrites.\n", archive, file.size(archive) / 1e6, tag),
    "Upload it with:  LC_ALL=en_US.UTF-8 Rscript upload_release.R\n", sep = "")
