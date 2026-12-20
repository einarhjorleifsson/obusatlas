# upload_release.R — attach the static page to its GitHub release.
#
# Run by hand after release_static.R, which packs release/static-site.tar.gz,
# writes its notes to release/NOTES and the release's name to DATA_RELEASE.
# Nothing uploads on its own.
#
# As obusdash's: it goes through R's stored GitHub credential (gh::gh(), and
# httr2 for the upload), not through the gh command line. The upload goes to the
# upload_url the release itself returns: piggyback does not see a release made
# seconds earlier, and the release-assets listing answers from a cache.
#
# data-dev, the one release while the atlas is experimental, is created the
# first time and overwritten after that: the old archive is deleted and the new
# one attached, and the notes are replaced. The upload is checked against the
# sha256 digest GitHub reports for the asset. After a replacement, the download
# address can serve the old file for a few minutes.
#
# An upload does not start the Pages workflow; the last lines say how to.
#
# Run from the repository's root:  LC_ALL=en_US.UTF-8 Rscript upload_release.R

DEV <- "data-dev"
archive <- file.path("release", "static-site.tar.gz")
stopifnot(file.exists(archive), file.exists("DATA_RELEASE"), file.exists("release/NOTES"))
tag   <- trimws(readLines("DATA_RELEASE", warn = FALSE)[1])
notes <- paste(readLines("release/NOTES", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
stopifnot(identical(tag, DEV))

# the repository from the git remote: https://github.com/<owner>/<name>(.git)
origin <- system2("git", c("remote", "get-url", "origin"), stdout = TRUE)
repo <- sub("\\.git$", "", sub("^.*github\\.com[:/]", "", origin))
stopifnot(grepl("^[^/]+/[^/]+$", repo))

found <- tryCatch(gh::gh("GET /repos/{repo}/releases/tags/{tag}", repo = repo, tag = tag),
                  http_error_404 = function(e) NULL)
if (is.null(found)) {
  rel <- gh::gh("POST /repos/{repo}/releases", repo = repo, tag_name = tag, name = tag,
                body = notes, prerelease = TRUE, target_commitish = "main")
  message("Created release ", tag, " in ", repo)
} else {
  rel <- gh::gh("PATCH /repos/{repo}/releases/{id}", repo = repo, id = found$id, body = notes)
  for (a in found$assets) {
    if (identical(a$name, basename(archive))) {
      gh::gh("DELETE /repos/{repo}/releases/assets/{id}", repo = repo, id = a$id)
      message("Deleted the old ", a$name)
    }
  }
}

upload <- sub("\\{.*$", "", rel$upload_url)
asset <- httr2::request(upload) |>
  httr2::req_url_query(name = basename(archive)) |>
  httr2::req_auth_bearer_token(gh::gh_token()) |>
  httr2::req_headers(Accept = "application/vnd.github+json") |>
  httr2::req_body_file(archive, type = "application/gzip") |>
  httr2::req_timeout(600) |>
  httr2::req_perform() |>
  httr2::resp_body_json()

# the file's bytes: openssl::sha256(file(archive)) gives a different hash
local <- paste0("sha256:", as.character(openssl::sha256(readBin(archive, "raw", file.size(archive)))))
cat(sprintf("Uploaded %s (%.1f MB) to %s %s\n", asset$name, asset$size / 1e6, repo, tag))
cat("digest", if (identical(asset$digest, local)) "matches" else
  paste0("DIFFERS: GitHub ", asset$digest %||% "none", ", local ", local), "\n")
cat(asset$browser_download_url, "\n")
cat("\nAn upload does not start the Pages workflow. To start it:\n",
    sprintf("  Rscript -e 'gh::gh(\"POST /repos/%s/actions/workflows/pages.yml/dispatches\", ref = \"main\")'\n",
            repo), sep = "")
