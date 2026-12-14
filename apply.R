apply_publications <- function(package_dir, root = getwd()) {
  packages <- c("jsonlite", "xml2")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Install the missing R packages first: install.packages(c(",
         paste(shQuote(missing), collapse = ", "), "))", call. = FALSE)
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  package_dir <- normalizePath(package_dir, winslash = "/", mustWork = TRUE)
  site <- "https://www.alexandertrinidad.com/"
  old_rel <- "publications/working-papers/trinidad2025.qmd"
  old <- file.path(root, old_rel)
  if (!all(file.exists(file.path(root, c("_quarto.yml", "publications.qmd", old_rel))))) {
    stop("Open your website RStudio project and run this script from its root directory.", call. = FALSE)
  }

  verified <- list(
    Aczel2025 = list(doi = "10.1038/s41586-025-09844-9", postprint = "https://research-information.bris.ac.uk/ws/portalfiles/portal/484965629/preprint_version_2.pdf", preprint = "https://doi.org/10.31222/osf.io/twqsv_v1", materials = "https://osf.io/q5h2c/", code = "https://github.com/marton-balazs-kovacs/multi100/"),
    yastrebov2025 = list(doi = "10.1007/s10940-025-09633-7", `open-access` = TRUE, materials = "https://osf.io/rj57y/files/osfstorage"),
    vozmediano2025 = list(doi = "10.1057/s41284-025-00499-9", postprint = paste0(site, "files/vozmediano_2025_bilbo_foc_mobili.pdf")),
    cea2025 = list(doi = "10.5093/ejpalc2025a10", `open-access` = TRUE),
    trinidad2025 = list(doi = "10.1089/cyber.2024.0476", postprint = paste0(site, "files/trinidad_prev_cyber_foc_2025.pdf"), materials = "https://osf.io/rfnst/overview"),
    young2025 = list(doi = "10.5093/ejpalc2025a7", `open-access` = TRUE, materials = "https://osf.io/tp3ba/overview"),
    jauregui2025 = list(doi = "10.1177/10778012251362225", postprint = paste0(site, "files/jauregui_2025_w_foc_donost_mix_met.pdf"), materials = "https://osf.io/dxef2/"),
    naegel2024 = list(doi = "10.18716/ojs/krimoj/2024.4.7", `open-access` = TRUE, `publication-kind` = "Conference report", `abstract-link` = "Citation & summary"),
    marteache2024 = list(doi = "10.1177/00111287231163100", postprint = "https://osf.io/as9u7_v1", materials = "https://osf.io/2zts4/overview"),
    trinidad2022 = list(doi = "10.1177/00139165211060521"),
    trinidad2021 = list(doi = "10.1177/0011128720916141"),
    trinidad2019_2 = list(doi = "10.47741/17943108.55"),
    trinidad2019 = list(doi = "10.1016/j.ijlcj.2019.100347"),
    trinidad2018 = list(doi = "10.1080/23744006.2019.1591693"),
    trinidad2014 = list(`final-version` = "https://ojs.ehu.eus/index.php/inecs/article/view/13228", `open-access` = TRUE)
  )

  read_qmd <- function(path) {
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    if (length(lines) < 2L || !grepl("^---[[:blank:]]*$", lines[1L])) stop("Missing YAML: ", path)
    end <- which(grepl("^---[[:blank:]]*$", lines))
    if (length(end) < 2L) stop("Unclosed YAML: ", path)
    end <- end[2L]
    list(header = if (end > 2L) lines[2L:(end - 1L)] else character(),
         body = if (end < length(lines)) lines[(end + 1L):length(lines)] else character())
  }

  set_fields <- function(header, fields, overwrite = FALSE) {
    for (key in names(fields)) {
      line <- paste0(key, ": ", jsonlite::toJSON(fields[[key]], auto_unbox = TRUE, null = "null"))
      start <- which(startsWith(header, paste0(key, ":")))
      if (!length(start)) {
        header <- c(header, line)
      } else if (overwrite) {
        if (length(start) > 1L) stop("Duplicate YAML key: ", key)
        end <- start
        while (end < length(header) && grepl("^(?:[[:blank:]]+[^[:blank:]]|-[[:blank:]])", header[end + 1L], perl = TRUE)) end <- end + 1L
        header <- c(head(header, start - 1L), line, tail(header, length(header) - end))
      }
    }
    header
  }

  save_qmd <- function(path, qmd) {
    writeLines(enc2utf8(c("---", qmd$header, "---", qmd$body)), path, useBytes = TRUE)
  }

  badge_fields <- function(qmd, rel) {
    text <- paste(c(qmd$header, qmd$body), collapse = "\n")
    doc <- xml2::read_html(paste0("<html><body>", text, "</body></html>"), encoding = "UTF-8", options = c("RECOVER", "NOERROR", "NOWARNING", "NONET"))
    nodes <- xml2::xml_find_all(doc, "//a[@href]//img")
    attr <- function(nodes, name) {
      x <- xml2::xml_attr(nodes, name)
      x[is.na(x)] <- ""
      x
    }
    labels <- paste(attr(nodes, "alt"), attr(nodes, "src"))
    targets <- attr(xml2::xml_find_first(nodes, "ancestor::a[@href][1]"), "href")
    pattern <- "\\[!\\[([^]]*)\\]\\(<?([^[:space:])>]+)>?[^)]*\\)(?:\\{[^}]*\\})?\\]\\(<?([^[:space:])>]+)>?[^)]*\\)"
    hits <- regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1L]]
    for (hit in hits) {
      groups <- regmatches(hit, regexec(pattern, hit, perl = TRUE))[[1L]]
      labels <- c(labels, paste(groups[2L], groups[3L]))
      targets <- c(targets, groups[4L])
    }
    out <- list()
    base <- paste0(site, dirname(rel), "/")
    for (i in seq_along(targets)) {
      label <- gsub("[_-]", " ", tolower(utils::URLdecode(labels[i])))
      target <- targets[i]
      if (!nzchar(target) || startsWith(target, "#")) next
      if (!grepl("shields\\.io|final version|postprint|green version|preprint|materials|replication|pdf|data|code|accepted manuscript|preregistration", label)) next
      target <- xml2::url_absolute(target, base)
      if (is.na(target) || !grepl("^https?://", target, ignore.case = TRUE)) next
      if (grepl("postprint|accepted manuscript|green version|green open access", label)) {
        key <- "postprint"
      } else if (grepl("preprint", label)) {
        key <- "preprint"
      } else if (grepl("final version|published version|version of record", label)) {
        key <- "final-version"
        if (grepl("open access|openaccess", label)) out[["open-access"]] <- TRUE
      } else if (grepl("preregistration|pre registration", label)) {
        key <- "preregistration"
      } else if (grepl("materials|replication|supplement", label)) {
        key <- "materials"
      } else if (grepl("\\b(code|scripts)\\b", label, perl = TRUE)) {
        key <- "code"
      } else if (grepl("\\b(data|dataset)\\b", label, perl = TRUE)) {
        key <- "data"
      } else if (grepl("pdf", label)) {
        key <- "pdf"
      } else next
      if (is.null(out[[key]])) out[[key]] <- target
    }
    out
  }

  # Migrate resource links while retaining the original publication pages.
  for (folder in c("articles", "working-papers", "other")) {
    rels <- list.files(file.path(root, "publications", folder), pattern = "\\.qmd$")
    for (filename in rels) {
      rel <- paste("publications", folder, filename, sep = "/")
      path <- file.path(root, rel)
      qmd <- read_qmd(path)
      fields <- badge_fields(qmd, rel)
      stem <- tools::file_path_sans_ext(filename)
      if (folder == "articles") {
        defaults <- verified[[stem]]
        if (length(defaults)) fields <- utils::modifyList(defaults, fields)
      }
      if (folder == "working-papers" && stem != "trinidad2025") fields[["publication-group"]] <- "working-paper"
      if (length(fields)) {
        qmd$header <- set_fields(qmd$header, fields)
        save_qmd(path, qmd)
      }
    }
  }

  # Promote the published working paper without changing its URL.
  qmd <- read_qmd(old)
  new <- read_qmd(file.path(package_dir, old_rel))
  fields <- list(title = "Examining the link between low self-control and COVID-19 measures adherence: A specification curve analysis approach", year = 2026L, date = "2026-11-28", publication = "European Journal of Criminology", `publication-group` = "peer-reviewed", doi = "https://doi.org/10.1177/14773708261504368", `final-version` = "https://doi.org/10.1177/14773708261504368", `open-access` = TRUE, preprint = "https://doi.org/10.31235/osf.io/fma4e_v1", `google-scholar` = TRUE, citation = list(type = "article-journal", `container-title` = "European Journal of Criminology", doi = "10.1177/14773708261504368"))
  qmd$header <- set_fields(qmd$header, fields, overwrite = TRUE)
  citation <- grep("^##[[:blank:]]+Citation\\b", qmd$body, perl = TRUE)
  new_citation <- grep("^##[[:blank:]]+Citation\\b", new$body, perl = TRUE)[1L]
  next_heading <- which(seq_along(new$body) > new_citation & grepl("^#{1,2}[[:blank:]]", new$body))
  citation_block <- new$body[new_citation:(if (length(next_heading)) next_heading[1L] - 1L else length(new$body))]
  if (length(citation)) {
    start <- citation[1L]
    next_heading <- which(seq_along(qmd$body) > start & grepl("^#{1,2}[[:blank:]]", qmd$body))
    end <- if (length(next_heading)) next_heading[1L] - 1L else length(qmd$body)
    qmd$body <- c(head(qmd$body, start - 1L), citation_block, tail(qmd$body, length(qmd$body) - end))
  } else {
    qmd$body <- c(qmd$body, "", citation_block)
  }
  save_qmd(old, qmd)

  rels <- list.files(package_dir, pattern = "\\.(qmd|css|ejs)$", recursive = TRUE)
  for (rel in setdiff(rels, old_rel)) {
    src <- file.path(package_dir, rel)
    dst <- file.path(root, rel)
    if (file.exists(dst) && identical(normalizePath(src), normalizePath(dst))) next
    if (startsWith(rel, "publications/") && file.exists(dst)) {
      if (unname(tools::md5sum(src)) != unname(tools::md5sum(dst))) message("Skipped existing file: ", rel)
      next
    }
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(src, dst, overwrite = TRUE)) stop("Unable to copy: ", rel)
  }
  message("Publications updated. Run quarto preview to check the listing.")
  invisible(TRUE)
}

local({
  source_paths <- lapply(sys.frames(), function(frame) frame$ofile)
  source_paths <- Filter(function(path) is.character(path) && length(path) == 1L, source_paths)
  if (length(source_paths)) {
    script <- tail(source_paths, 1L)[[1L]]
  } else {
    script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  }
  if (length(script) != 1L) stop("Run source(file.choose()) and select apply.R.", call. = FALSE)
  apply_publications(dirname(normalizePath(script, mustWork = TRUE)))
})
