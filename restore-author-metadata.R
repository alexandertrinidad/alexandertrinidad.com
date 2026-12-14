restore_author_metadata <- function(write = FALSE, root = getwd()) {
  if (!requireNamespace("yaml", quietly = TRUE)) {
    stop('Install the yaml package first.')
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (!file.exists(file.path(root, "_quarto.yml"))) {
    stop("Open your website root first.")
  }
  cologne <- "University of Cologne, Germany"
  basque <- "University of the Basque Country (UPV/EHU), Spain"
  santiago <- "University of Santiago de Compostela, Spain"
  entry <- function(orcid, affiliations = NULL) {
    list(orcid = orcid, affiliations = affiliations)
  }
  alex <- "0000-0002-0762-5367"
  records <- list(
    "10.6093/1970-9870/13513" = list(
      "Jose Pina-Sánchez" = entry(
        "0000-0002-9416-6022",
        "University of Leeds, UK"
      ),
      "Ian Loader" = entry("0000-0002-6419-0486", "University of Oxford, UK"),
      "Alexander Trinidad" = entry(alex, cologne)
    ),
    "10.70478/rijt.2026.13.07" = list(
      "Carlota Jauregui" = entry("0000-0003-4968-8670", basque),
      "Alexander Trinidad" = entry(alex, cologne),
      "Laura Vozmediano" = entry("0000-0003-3239-8327", basque)
    ),
    "10.5817/cp2026-3-3" = list(
      "Maite Azabal-Gallego" = entry("0000-0001-8671-2540", basque),
      "Alexander Trinidad" = entry(alex, cologne),
      "Verónica Marcos" = entry("0000-0002-5751-8885", santiago),
      "Mercedes Novo" = entry("0000-0002-0942-1501", santiago),
      "Laura Vozmediano" = entry("0000-0003-3239-8327", basque)
    ),
    "criminology is lagging behind" = list(
      "Torbjørn Skardhamar" = entry(
        "0000-0002-5589-8570",
        "University of Oslo, Norway"
      ),
      "Asier Moneva" = entry(
        "0000-0002-2156-0213",
        c(
          "Netherlands Institute for the Study of Crime and Law Enforcement (NSCR), Netherlands",
          "The Hague University of Applied Sciences, Netherlands"
        )
      ),
      "Alexander Trinidad" = entry(alex, cologne),
      "Isabelle van der Vegt" = entry(
        "0000-0001-6448-3388",
        "Utrecht University, Netherlands"
      ),
      "Jakob Demant" = entry(
        "0000-0003-3333-224X",
        "University of Copenhagen, Denmark"
      )
    ),
    "10.1016/j.ijlcj.2026.100928" = list(
      "Blanca Cea" = entry("0000-0001-9905-2780", santiago),
      "Álvaro Montes" = entry("0000-0003-4370-4465", santiago),
      "Alexander Trinidad" = entry(alex, cologne),
      "Ramón Arce" = entry("0000-0002-5622-3022", santiago)
    ),
    "10.1177/14773708261507588" = list(
      "Christof Nägel" = entry("0000-0003-2161-539X", cologne),
      "Alexander Trinidad" = entry(alex, cologne)
    ),
    "10.1177/14773708261504368" = list(
      "Alexander Trinidad" = entry(alex, cologne),
      "André Ernst" = entry("0000-0002-6258-748X", cologne),
      "Fabian A Hasselhorn" = entry(
        "0000-0002-8450-7911",
        c("University of Cologne, Germany", "Bielefeld University, Germany")
      )
    ),
    "10.1089/cyber.2024.0476" = list(
      "Alexander Trinidad" = entry(alex, cologne),
      "Verónica Marcos" = entry("0000-0002-5751-8885", santiago),
      "Álvaro Montes" = entry("0000-0003-4370-4465", santiago),
      "Dolores Seijo" = entry(santiago)
    ),
    "10.5093/ejpalc2025a7" = list(
      "Laura Young" = entry(
        "0009-0007-1407-179X",
        "University of Mannheim, Germany"
      ),
      "Alexander Trinidad" = entry(alex, cologne),
      "Maite Azabal-Gallego" = entry("0000-0001-8671-2540", basque)
    ),
    "Examining Temporal and Spatial Dynamics of Tourist and Resident Robberies: A Comparative Analysis" = list(
      "Alexander Trinidad" = entry(alex, cologne),
      "Nerea Mareteache" = entry(
        "0000-0003-4534-5320",
        "California State University San Bernardino, USA"
      ),
      "Juanjo Medina" = entry(
        "0000-0003-4407-8830",
        "University of Seville, Spain"
      )
    )
  )
  norm <- function(x) {
    tolower(gsub(
      "[[:space:][:punct:]]+",
      "",
      iconv(as.character(x), to = "ASCII//TRANSLIT")
    ))
  }
  parse <- function(x) {
    yaml::yaml.load(paste(x, collapse = "\n"), eval.expr = FALSE)
  }
  has <- function(x) length(x) > 0L && any(nzchar(as.character(unlist(x))))
  aff <- function(a) has(a$affiliations) || has(a$affiliation)
  name_of <- function(a) {
    if (is.character(a)) {
      return(a[1L])
    }
    if (is.character(a$name)) {
      return(a$name[1L])
    }
    if (is.list(a$name)) {
      return(paste(c(a$name$given, a$name$family), collapse = " "))
    }
    ""
  }
  files <- list.files(
    file.path(root, "publications"),
    pattern = "\\.qmd$",
    recursive = TRUE,
    full.names = TRUE
  )
  files <- files[grepl(
    "/publications/(articles|working-papers|other)/",
    gsub("\\\\", "/", files)
  )]
  if (!length(files)) {
    stop("No publication files found.")
  }
  plan <- list()
  review <- character()
  for (path in files) {
    x <- readLines(path, encoding = "UTF-8", warn = FALSE)
    bounds <- which(grepl("^---[[:blank:]]*$", x))
    if (length(bounds) < 2L || bounds[1L] != 1L) {
      next
    }
    end <- bounds[2L]
    h <- x[seq_len(end - 2L) + 1L]
    m <- parse(h)
    a <- m$author
    if (is.null(a)) {
      next
    }
    if (!is.list(a) || !is.null(a$name)) {
      a <- list(a)
    }
    if (
      !all(vapply(a, function(z) is.list(z) || is.character(z), logical(1)))
    ) {
      next
    }
    old <- a
    doi <- if (is.character(m$doi)) {
      m$doi[1L]
    } else if (is.list(m$citation) && is.character(m$citation$doi)) {
      m$citation$doi[1L]
    } else {
      ""
    }
    key <- tolower(sub(
      "^https?://(dx\\.)?doi\\.org/",
      "",
      doi,
      ignore.case = TRUE
    ))
    if (
      identical(tolower(as.character(m$title)), "criminology is lagging behind")
    ) {
      key <- "criminology is lagging behind"
    }
    ref <- if (length(key) == 1L && !is.na(key) && nzchar(key)) {
      records[[key]]
    } else {
      NULL
    }
    for (i in seq_along(a)) {
      n <- name_of(a[[i]])
      if (!nzchar(n) || grepl("^et al[.]?$", n, ignore.case = TRUE)) {
        next
      }
      match_id <- match(norm(n), norm(names(ref)))
      if (!is.na(match_id)) {
        if (is.character(a[[i]])) {
          a[[i]] <- list(name = n)
        }
        z <- ref[[match_id]]
        if (!has(a[[i]]$orcid) && has(z$orcid)) {
          a[[i]]$orcid <- z$orcid
        }
        if (!aff(a[[i]]) && has(z$affiliations)) {
          a[[i]]$affiliations <- lapply(z$affiliations, function(v) {
            list(name = v)
          })
        }
      }
      current <- if (is.list(a[[i]])) a[[i]] else list(name = n)
      missing <- c(
        if (!has(current$orcid)) "ORCID",
        if (!aff(current)) "affiliation"
      )
      if (length(missing)) {
        review <- c(
          review,
          paste0(
            basename(path),
            " | ",
            n,
            " | missing: ",
            paste(missing, collapse = ", ")
          )
        )
      }
    }
    if (identical(old, a)) {
      next
    }
    at <- grep("^author[[:blank:]]*:", h)
    if (length(at) != 1L) {
      stop("Cannot identify author block: ", path, "; no files changed.")
    }
    following <- which(seq_along(h) > at & grepl("^[^[:space:]#-][^:]*:", h))
    last <- if (length(following)) following[1L] - 1L else length(h)
    block <- strsplit(
      yaml::as.yaml(list(author = a), indent.mapping.sequence = TRUE),
      "\n",
      fixed = TRUE
    )[[1L]]
    updated <- c(
      head(h, at - 1L),
      block,
      if (last < length(h)) h[seq.int(last + 1L, length(h))]
    )
    expected <- m
    expected$author <- a
    if (!identical(parse(updated), expected)) {
      stop("Unexpected YAML change: ", path, "; no files changed.")
    }
    plan[[path]] <- c("---", updated, x[seq.int(end, length(x))])
    message("Author metadata: ", basename(path))
  }
  if (length(review)) {
    message(
      "\nMissing or unverified metadata (not guessed):\n",
      paste(review, collapse = "\n")
    )
  }
  if (!length(plan)) {
    message("\nNo verified additions needed.")
    return(invisible(review))
  }
  if (!isTRUE(write)) {
    message("\nPreview: ", length(plan), " file(s) would change.")
    return(invisible(review))
  }
  backup <- tempfile(
    pattern = paste0(basename(root), "-authors-backup-"),
    tmpdir = dirname(root)
  )
  if (!dir.create(backup)) {
    stop("Could not create backup.")
  }
  for (p in names(plan)) {
    dest <- file.path(backup, substring(gsub("\\\\", "/", p), nchar(root) + 2L))
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(p, dest)) stop("Backup failed; no files changed.")
  }
  for (p in names(plan)) {
    writeLines(enc2utf8(plan[[p]]), p, useBytes = TRUE)
  }
  message("\nUpdated ", length(plan), " files. Backup: ", backup)
  invisible(review)
}
