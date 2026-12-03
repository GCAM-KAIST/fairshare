#' Download a source file into the cache and record it in the manifest
#'
#' A file already in the cache is not downloaded again; its sha256 is checked against the manifest instead.
#' The manifest (`data-raw/manifest.csv`) holds one row per file: file name, URL, sha256, size and the date it was
#' downloaded.
#'
#' @param url Source URL.
#' @param file File name in the cache.
#' @param dir Cache folder.
#' @param manifest Manifest file.
#' @param note Free text stored in the manifest (for example the version).
#' @return The path of the cached file, invisibly.
fs_download <- function(url, file, dir = "data-raw/cache", manifest = "data-raw/manifest.csv", note = "") {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, file)
  man <- if (file.exists(manifest)) {
    utils::read.csv(manifest, stringsAsFactors = FALSE, colClasses = "character")
  } else {
    data.frame(file = character(), url = character(), sha256 = character(), bytes = character(),
               downloaded = character(), note = character())
  }
  if (!file.exists(path)) {
    tmp <- paste0(path, ".part")
    on.exit(unlink(tmp), add = TRUE)
    old <- options(timeout = max(1800, getOption("timeout")))
    on.exit(options(old), add = TRUE)
    for (attempt in 1:3) {
      ok <- tryCatch({
        utils::download.file(url, tmp, mode = "wb", quiet = TRUE, method = "libcurl")
        TRUE
      }, error = function(e) {
        if (attempt == 3) stop("download failed three times: ", url, "\n", conditionMessage(e))
        FALSE
      })
      if (ok) break
      Sys.sleep(10 * attempt)
    }
    file.rename(tmp, path)
  }
  sha <- digest::digest(file = path, algo = "sha256")
  row <- man[man$file == file, , drop = FALSE]
  if (nrow(row) == 1) {
    if (!identical(row$sha256, sha)) {
      stop("sha256 of ", path, " differs from the manifest: the cached file changed")
    }
  } else {
    man <- rbind(man, data.frame(file = file, url = url, sha256 = sha, bytes = as.character(file.size(path)),
                                 downloaded = format(Sys.Date()), note = note))
    man <- man[order(man$file), ]
    utils::write.csv(man, manifest, row.names = FALSE)
  }
  invisible(path)
}
