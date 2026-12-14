restore_publication_links <- function(root = getwd(), write = FALSE) {
  packages <- c("yaml", "xml2", "jsonlite")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Install: ", paste(missing, collapse = ", "), call. = FALSE)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (!file.exists(file.path(root, "_quarto.yml")) || !dir.exists(file.path(root, "publications"))) {
    stop("Open your website root: ", root, call. = FALSE)
  }
  paths <- list.files(file.path(root, "publications"), pattern = "\\.qmd$", recursive = TRUE, full.names = TRUE)
  paths <- paths[grepl("/publications/(articles|working-papers|other)/", gsub("\\\\", "/", paths))]
  if (!length(paths)) stop("No publication .qmd files found.", call. = FALSE)
  site <- "https://www.alexandertrinidad.com/"
  backup <- paste0(root, "-links-backup-", format(Sys.time(), "%Y%m%d-%H%M%S"))
  keys <- c("final-version", "doi", "postprint", "green-version", "accepted-manuscript", "preprint", "pdf", "materials", "data", "code", "preregistration", "open-access")
  present <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  clean <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("[_+-]", " ", tolower(utils::URLdecode(x)))))
  read_html <- function(x) xml2::read_html(x, encoding = "UTF-8", options = c("RECOVER", "NOERROR", "NOWARNING", "NONET"))
  attr <- function(x, k) { v <- xml2::xml_attr(x, k); v[is.na(v)] <- ""; v }
  empty <- function() data.frame(label = character(), target = character(), stringsAsFactors = FALSE)
  html_links <- function(doc) {
    a <- xml2::xml_find_all(doc, "//a[@href]")
    if (!length(a)) return(empty())
    labels <- vapply(a, function(node) {
      imgs <- xml2::xml_find_all(node, ".//img")
      paste(c(xml2::xml_text(node), attr(node, "title"), attr(node, "aria-label"), attr(imgs, "alt"), attr(imgs, "src"), attr(imgs, "title")), collapse = " ")
    }, character(1))
    data.frame(label = labels, target = attr(a, "href"), stringsAsFactors = FALSE)
  }
  md_links <- function(text, pattern, image = FALSE) {
    hits <- regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1L]]
    if (!length(hits)) return(empty())
    parts <- regmatches(hits, regexec(pattern, hits, perl = TRUE))
    data.frame(label = vapply(parts, function(p) if (image) paste(p[2L], p[3L]) else p[2L], ""),
               target = vapply(parts, function(p) p[if (image) 4L else 3L], ""), stringsAsFactors = FALSE)
  }
  resolve <- function(x, base) {
    if (!present(x) || grepl("^(#|mailto:|javascript:|data:)", x, ignore.case = TRUE)) return("")
    if (grepl("^10\\.[0-9]{4,9}/", x)) x <- paste0("https://doi.org/", x)
    x <- xml2::url_absolute(x, base)
    if (is.na(x) || !grepl("^https?://", x, ignore.case = TRUE)) return("")
    x
  }
  fields_from <- function(pairs, base) {
    out <- list()
    for (i in seq_len(nrow(pairs))) {
      label <- clean(pairs$label[i])
      target <- resolve(pairs$target[i], base)
      if (!nzchar(target) || grepl("(^https?://([^/]*[.])?shields[.]io/|[.](svg|png|jpe?g|gif|webp)([?#]|$))", target, ignore.case = TRUE)) next
      if (grepl("post *print|accepted manuscript|green (version|open access|oa)", label)) {
        key <- "postprint"
      } else if (grepl("pre *print", label) && !grepl("registration", label)) {
        key <- "preprint"
      } else if (grepl("final version|published version|version of record|gold (version|open access|oa)|publisher|^doi$|read the published version", label)) {
        key <- "final-version"
        if ((is.null(out[[key]]) || identical(out[[key]], target)) &&
            grepl("open access|gold (version|oa)", label) && !grepl("not open|non open|closed|restricted", label)) out[["open-access"]] <- TRUE
      } else if (grepl("pre *registration", label)) {
        key <- "preregistration"
      } else if (grepl("materials|replication package|supplementary|supplemental", label)) {
        key <- "materials"
      } else if (grepl("^(research |open )?data(set)?$|badge[/]data\\b", label, perl = TRUE)) {
        key <- "data"
      } else if (grepl("^code$|analysis (code|scripts)|badge[/]code\\b", label, perl = TRUE)) {
        key <- "code"
      } else if (grepl("^pdf$|badge[/]pdf\\b|download pdf", label, perl = TRUE)) {
        key <- "pdf"
      } else next
      if (is.null(out[[key]])) out[[key]] <- target
    }
    out
  }
  process <- function(path) {
    rel <- substring(normalizePath(path, winslash = "/"), nchar(root) + 2L)
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    ends <- which(grepl("^---[[:blank:]]*$", lines))
    if (length(ends) < 2L || ends[1L] != 1L) stop("Missing YAML header")
    end <- ends[2L]
    header <- lines[seq_len(end - 2L) + 1L]
    body <- if (end < length(lines)) lines[(end + 1L):length(lines)] else character()
    meta <- yaml::yaml.load(paste(header, collapse = "\n"), eval.expr = FALSE)
    if (is.null(meta)) meta <- list()
    base <- paste0(site, sub("\\.qmd$", ".html", rel))
    text <- paste(c(header, body), collapse = "\n")
    pairs <- rbind(
      md_links(text, "\\[!\\[([^]]*)\\]\\(<?([^[:space:])>]+)>?[^)]*\\)(?:\\{[^}]*\\})?\\]\\(<?([^[:space:])>]+)>?[^)]*\\)", TRUE),
      md_links(text, "\\[([^]\\[]+)\\]\\(<?([^[:space:])>]+)>?[^)]*\\)"),
      html_links(read_html(paste0("<html><body>", text, "</body></html>")))
    )
    for (k in c("links", "other-links", "format-links")) {
      for (link in meta[[k]]) {
        if (!is.list(link)) next
        label <- paste(unlist(link[c("text", "name", "label", "title")]), collapse = " ")
        target <- if (present(link$href)) link$href else link$url
        if (present(target)) pairs <- rbind(pairs, data.frame(label = label, target = target))
      }
    }
    rendered <- file.path(root, "docs", sub("\\.qmd$", ".html", rel))
    if (file.exists(rendered)) {
      doc <- tryCatch(read_html(rendered), error = function(e) NULL)
      if (!is.null(doc)) pairs <- rbind(pairs, html_links(doc))
    }
    found <- fields_from(pairs, base)
    if (is.null(found$doi) && !present(meta$doi)) {
      citation_doi <- if (is.list(meta$citation)) meta$citation$doi else NULL
      if (present(citation_doi)) {
        found$doi <- resolve(citation_doi, base)
      } else {
        start <- grep("^#{1,6}[[:space:]]+Citation\\b", body, ignore.case = TRUE, perl = TRUE)
        if (length(start)) {
          next_heading <- which(seq_along(body) > start[1L] & grepl("^#{1,6}[[:space:]]", body))
          end_c <- if (length(next_heading)) next_heading[1L] - 1L else length(body)
          citation_text <- paste(body[start[1L]:end_c], collapse = " ")
        } else citation_text <- paste(body, collapse = " ")
        dois <- regmatches(citation_text, gregexpr("10\\.[0-9]{4,9}/[-._;()/:A-Za-z0-9]+", citation_text, perl = TRUE))[[1L]]
        dois <- unique(sub("[.,;)]+$", "", dois))
        if (length(dois) == 1L) found$doi <- paste0("https://doi.org/", dois)
      }
    }
    if (is.null(found$postprint)) {
      for (k in c("green-version", "accepted-manuscript")) if (present(meta[[k]])) found$postprint <- resolve(meta[[k]], base)
    }
    if (any(c("green-version", "accepted-manuscript", "postprint") %in% names(meta))) found$postprint <- NULL
    if (!is.null(found[["final-version"]]) && present(meta[["final-version"]])) {
      if (!identical(resolve(meta[["final-version"]], base), found[["final-version"]])) found[["open-access"]] <- NULL
      found[["final-version"]] <- NULL
    }
    found <- found[vapply(found, function(x) isTRUE(x) || present(x), logical(1))]
    additions <- found[setdiff(names(found), names(meta))]
    existing <- intersect(keys, names(meta))
    visible <- unique(c(existing, names(additions)))
    status <- if (!length(setdiff(visible, "open-access"))) "NO RESOURCE LINKS FOUND" else paste(visible, collapse = ", ")
    message(rel, ": ", status, if (length(additions)) paste0(" [add: ", paste(names(additions), collapse = ", "), "]") else "")
    if (length(additions) && write) {
      dst <- file.path(backup, rel)
      dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
      if (!file.copy(path, dst, overwrite = FALSE)) stop("Cannot back up file; no changes made to this file")
      new <- vapply(names(additions), function(k) paste0(k, ": ", jsonlite::toJSON(additions[[k]], auto_unbox = TRUE)), "")
      writeLines(enc2utf8(c(lines[seq_len(end - 1L)], new, lines[end:length(lines)])), path, useBytes = TRUE)
    }
    c(changed = as.integer(length(additions) > 0L), missing = as.integer(!length(setdiff(visible, "open-access"))))
  }
  result <- lapply(paths, function(path) tryCatch(process(path), error = function(e) {
    message("SKIPPED ", path, ": ", conditionMessage(e))
    c(changed = 0L, missing = 1L)
  }))
  counts <- colSums(do.call(rbind, result))
  message("\n", if (write) "Updated " else "Would update ", counts[["changed"]], " of ", length(paths), " files; ", counts[["missing"]], " need manual checking.")
  if (write && counts[["changed"]] > 0L) message("Backups: ", backup)
  if (!write) message("Preview only. Run restore_publication_links(write = TRUE) to save changes.")
  invisible(counts)
}
