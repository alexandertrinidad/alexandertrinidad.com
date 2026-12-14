organise_publications <- function(root = getwd(), write = FALSE) {
  if (!requireNamespace("yaml", quietly = TRUE)) {
    stop('Run install.packages("yaml") first.', call. = FALSE)
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (
    !file.exists(file.path(root, "_quarto.yml")) ||
      !file.exists(file.path(root, "publications.qmd")) ||
      !dir.exists(file.path(root, "publications"))
  ) {
    stop("Not the website root: ", root, call. = FALSE)
  }
  themes <- c(
    "Crime, space & environment",
    "Crime & safety perceptions",
    "Psychology & behaviour",
    "Victimisation & forensic psychology",
    "Youth & delinquency",
    "Open science & research methods"
  )
  groups <- list(
    c(
      "crime patterns",
      "geometry of crime",
      "cpted",
      "context",
      "environment",
      "tourism",
      "environmental criminology",
      "spatial analysis",
      "crime and place"
    ),
    c(
      "crime perceptions",
      "active mobility",
      "safety perceptions",
      "perceived safety",
      "fear of crime",
      "risk perception"
    ),
    c(
      "cyberpsychology",
      "low self-control",
      "self-control",
      "covid19",
      "covid-19",
      "psychology",
      "psychological symptoms",
      "behaviour",
      "behavior"
    ),
    c(
      "victimization",
      "victimisation",
      "csa",
      "child sexual abuse",
      "forensic psychology",
      "trauma",
      "ptsd"
    ),
    c(
      "juvenile delinquency",
      "youth offending",
      "adolescent behaviour",
      "adolescent behavior",
      "juvenile offending",
      "youth delinquency"
    ),
    c(
      "apc analysis",
      "meta-analysis",
      "meta-science",
      "metascience",
      "mixed methods",
      "multi-analyst",
      "multiverse analysis",
      "official data",
      "open science",
      "quantitative methods",
      "robustness",
      "systematic review",
      "research synthesis",
      "reproducibility",
      "research methods"
    )
  )
  rules <- list(
    "analytical robustness" = 6L,
    "bounding approach to age" = c(2L, 6L),
    "comparing safety perceptions" = c(1L, 2L),
    "forensic psychological harm" = c(3L, 4L, 6L),
    "negative online experiences" = c(2L, 3L, 5L),
    "ptsd prevalence" = c(3L, 4L, 6L),
    "safety perception before and after" = c(1L, 2L),
    "open science und open data|open science in european criminology|criminology is lagging behind" = 6L,
    "theft victimization in urban|theft victimisation in urban|tourist and resident robberies" = c(
      1L,
      4L
    ),
    "environmental conditions associated with youth delinquency|residence.to.crime|scenarios of juvenile delinquency|jumping at the opportunity" = c(
      1L,
      5L
    ),
    "environmental factors in juvenile delinquency" = c(1L, 5L, 6L),
    "infracciones juveniles" = c(5L, 6L),
    "low self.control and covid" = c(3L, 6L),
    "subjective perceptions of safety|measuring women.s perceptions of safety" = c(
      1L,
      2L
    ),
    "reporting delay in child sexual abuse" = c(3L, 4L),
    "online victimization perceptions|online victimisation perceptions" = c(
      2L,
      3L,
      4L
    )
  )
  read_qmd <- function(path) {
    x <- readLines(path, encoding = "UTF-8", warn = FALSE)
    bounds <- which(grepl("^---[[:space:]]*$", x))
    if (length(bounds) < 2L || bounds[1L] != 1L) {
      stop("Invalid YAML header: ", path, call. = FALSE)
    }
    end <- bounds[2L]
    h <- x[seq_len(end - 2L) + 1L]
    list(
      header = h,
      rest = x[seq.int(end, length(x))],
      meta = parse(h),
      original = x
    )
  }
  parse <- function(h) {
    yaml::yaml.load(paste(h, collapse = "\n"), eval.expr = FALSE)
  }
  replace_block <- function(h, key, value) {
    block <- strsplit(
      yaml::as.yaml(setNames(list(as.list(value)), key)),
      "\n",
      fixed = TRUE
    )[[1L]]
    at <- grep(paste0("^", key, "[[:blank:]]*:"), h)
    if (!length(at)) {
      return(c(h, block))
    }
    if (length(at) != 1L) {
      stop("Duplicate YAML key: ", key, call. = FALSE)
    }
    following <- which(seq_along(h) > at & grepl("^[^[:space:]#-][^:]*:", h))
    end <- if (length(following)) following[1L] - 1L else length(h)
    c(
      head(h, at - 1L),
      block,
      if (end < length(h)) h[seq.int(end + 1L, length(h))]
    )
  }
  make_file <- function(q, h) c("---", h, q$rest)
  plan <- list()
  page <- file.path(root, "publications.qmd")
  q <- read_qmd(page)
  h <- q$header
  sizes <- c(
    "working-papers" = 3L,
    "peer-reviewed" = 8L,
    "other-publications" = 5L
  )
  listings <- q$meta$listing
  ids <- vapply(
    listings,
    function(x) {
      if (is.list(x) && length(x$id) == 1L) as.character(x$id) else ""
    },
    ""
  )
  if (!all(names(sizes) %in% ids) || anyDuplicated(ids)) {
    stop(
      "Unexpected listing IDs in publications.qmd; no files changed.",
      call. = FALSE
    )
  }
  for (id in names(sizes)) {
    i <- match(id, ids)
    at <- grep(
      paste0(
        "^[[:blank:]]*-[[:blank:]]+id:[[:blank:]]*['\"]?",
        id,
        "['\"]?[[:blank:]]*$"
      ),
      h
    )
    if (length(at) != 1L) {
      stop("Cannot locate listing: ", id, call. = FALSE)
    }
    indent <- nchar(sub("^([[:blank:]]*).*", "\\1", h[at])) + 2L
    next_id <- which(
      seq_along(h) > at & grepl("^[[:blank:]]*-[[:blank:]]+id:", h)
    )
    next_key <- which(seq_along(h) > at & grepl("^[^[:space:]#-][^:]*:", h))
    end <- min(c(length(h) + 1L, next_id, next_key)) - 1L
    line <- which(
      seq_along(h) > at &
        seq_along(h) <= end &
        grepl("^[[:blank:]]+page-size:", h)
    )
    if (length(line) > 1L) {
      stop("Duplicate page-size in ", id, call. = FALSE)
    }
    value <- paste0(strrep(" ", indent), "page-size: ", sizes[[id]])
    if (length(line)) {
      h[line] <- value
    } else {
      h <- append(h, value, after = end)
    }
    listings[[i]][["page-size"]] <- sizes[[id]]
  }
  expected <- q$meta
  expected$listing <- listings
  if (!identical(parse(h), expected)) {
    stop("Unexpected change in listing YAML; no files changed.", call. = FALSE)
  }
  if (!identical(h, q$header)) {
    plan[[page]] <- make_file(q, h)
  }
  cat(
    "Page sizes: Working Papers 3 | Peer-reviewed 5 | Other Publications 5\n\n"
  )
  files <- list.files(
    file.path(root, "publications"),
    pattern = "\\.qmd$",
    full.names = TRUE,
    recursive = TRUE
  )
  files <- files[grepl(
    "/publications/(articles|working-papers|other)/",
    gsub("\\\\", "/", files)
  )]
  if (!length(files)) {
    stop("No publication files found; no files changed.", call. = FALSE)
  }
  review <- character()
  norm <- function(x) tolower(trimws(x))
  for (path in files) {
    q <- read_qmd(path)
    old <- unique(as.character(unlist(q$meta$categories, use.names = FALSE)))
    old <- old[!is.na(old) & nzchar(trimws(old))]
    title <- as.character(q$meta$title)[1L]
    hit <- if (!is.na(title)) {
      which(vapply(
        names(rules),
        function(p) grepl(p, title, ignore.case = TRUE, perl = TRUE),
        logical(1)
      ))
    } else {
      integer()
    }
    if (length(hit)) {
      selected <- sort(unique(unlist(rules[hit])))
    } else {
      selected <- which(vapply(
        seq_along(groups),
        function(i) any(norm(old) %in% norm(c(themes[i], groups[[i]]))),
        logical(1)
      ))
    }
    if (!length(selected)) {
      review <- c(
        review,
        paste(basename(path), paste(old, collapse = ", "), sep = ": ")
      )
      next
    }
    new <- themes[selected]
    if (length(new) > 3L) {
      review <- c(
        review,
        paste0(basename(path), ": more than three categories")
      )
    }
    if (identical(old, new)) {
      next
    }
    h <- replace_block(q$header, "categories", new)
    if (length(old) && is.null(q$meta[["publication-keywords"]])) {
      h <- replace_block(h, "publication-keywords", old)
    }
    updated <- parse(h)
    old_meta <- q$meta
    old_meta[c("categories", "publication-keywords")] <- NULL
    updated[c("categories", "publication-keywords")] <- NULL
    if (
      !identical(old_meta, updated) ||
        !identical(
          as.character(unlist(parse(h)$categories, use.names = FALSE)),
          new
        )
    ) {
      stop(
        "Unexpected YAML change: ",
        path,
        "; no files changed.",
        call. = FALSE
      )
    }
    plan[[path]] <- make_file(q, h)
    cat(basename(path), " -> ", paste(new, collapse = " | "), "\n", sep = "")
  }
  if (length(review)) {
    cat(
      "\nReview manually (unmatched publications are left unchanged):\n",
      paste(review, collapse = "\n"),
      "\n",
      sep = ""
    )
  }
  if (!length(plan)) {
    cat("\nNothing to update.\n")
    return(invisible(NULL))
  }
  if (!isTRUE(write)) {
    cat("\nPreview only: ", length(plan), " file(s) would change.\n", sep = "")
    return(invisible(NULL))
  }
  backup <- tempfile(
    pattern = paste0(basename(root), "-categories-backup-"),
    tmpdir = dirname(root)
  )
  if (!dir.create(backup)) {
    stop("Could not create backup.", call. = FALSE)
  }
  for (path in names(plan)) {
    rel <- substring(gsub("\\\\", "/", path), nchar(root) + 2L)
    dest <- file.path(backup, rel)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(path, dest)) {
      stop("Backup failed; no files changed: ", path, call. = FALSE)
    }
  }
  for (path in names(plan)) {
    writeLines(plan[[path]], path, useBytes = TRUE)
  }
  cat("\nUpdated ", length(plan), " file(s).\nBackup: ", backup, "\n", sep = "")
  invisible(backup)
}
