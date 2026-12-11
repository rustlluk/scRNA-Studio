.gene_alias_cache <- new.env(parent = emptyenv())

normalize_gene_alias_key <- function(x) {
    gsub("[^a-z0-9]+", "", tolower(trimws(as.character(x %||% ""))))
}

infer_alias_species <- function(features) {
    features <- as.character(features %||% character())
    features <- features[nzchar(features)]
    if (!length(features)) return("Unknown")
    has_human_mt <- any(startsWith(features, "MT-"))
    has_mouse_mt <- any(startsWith(features, "mt-"))
    if (has_human_mt && !has_mouse_mt) return("Human")
    if (has_mouse_mt && !has_human_mt) return("Mouse")
    sample_genes <- utils::head(features[!grepl("^(MT-|mt-|ERCC-)", features)], 500L)
    if (!length(sample_genes)) return("Unknown")
    upper_count <- sum(grepl("^[A-Z0-9.-]+$", sample_genes))
    title_count <- sum(grepl("^[A-Z][a-z0-9.-]+$", sample_genes))
    if (upper_count > title_count * 1.5) "Human" else if (title_count > upper_count * 1.5) "Mouse" else "Unknown"
}

gene_alias_data_path <- function() {
    installed <- system.file("extdata", "gene-aliases.tsv.gz", package = "scRNAStudio")
    if (nzchar(installed) && file.exists(installed)) return(installed)
    local_path <- file.path("analysis", "inst", "extdata", "gene-aliases.tsv.gz")
    if (file.exists(local_path)) return(local_path)
    ""
}

build_token_env <- function(tokens_list, normalize = FALSE) {
    lens <- lengths(tokens_list)
    keep <- which(lens > 0L)
    if (!length(keep)) return(new.env(hash = TRUE, parent = emptyenv()))
    flat_tokens <- unlist(tokens_list[keep], use.names = FALSE)
    flat_rows <- rep.int(keep, lens[keep])
    keys <- if (normalize) normalize_gene_alias_key(flat_tokens) else tolower(trimws(flat_tokens))
    valid <- nzchar(keys) & (!normalize | nchar(keys) >= 2L)
    if (!any(valid)) return(new.env(hash = TRUE, parent = emptyenv()))
    grouped <- split(flat_rows[valid], keys[valid])
    grouped <- lapply(grouped, unique)
    list2env(grouped, hash = TRUE, parent = emptyenv())
}

load_gene_alias_index <- function() {
    if (!is.null(.gene_alias_cache$index)) return(.gene_alias_cache$index)
    path <- gene_alias_data_path()
    if (!nzchar(path)) {
        empty_df <- data.frame(
            human_symbol = character(), mouse_symbol = character(), cd = character(),
            aliases = character(), primary_aliases = character(), name = character(),
            stringsAsFactors = FALSE
        )
        empty_env <- new.env(hash = TRUE, parent = emptyenv())
        idx <- list(
            df = empty_df,
            human_row = integer(),
            mouse_row = integer(),
            hint_text = character(),
            primary_exact = empty_env,
            primary_norm = empty_env,
            alias_exact = empty_env,
            alias_norm = empty_env,
            name_exact = empty_env,
            name_norm = empty_env,
            multiword_env = empty_env
        )
        .gene_alias_cache$index <- idx
        return(idx)
    }

    con <- gzfile(path, open = "rt", encoding = "UTF-8")
    on.exit(close(con), add = TRUE)
    df <- utils::read.delim(
        con, sep = "\t", quote = "", comment.char = "",
        stringsAsFactors = FALSE, colClasses = "character", fill = TRUE
    )
    for (col in c("human_symbol", "mouse_symbol", "cd", "aliases", "primary_aliases", "name")) {
        if (!col %in% names(df)) df[[col]] <- ""
        df[[col]][is.na(df[[col]])] <- ""
    }

    n <- nrow(df)
    h_idx <- which(nzchar(df$human_symbol))
    human_row <- stats::setNames(h_idx, toupper(df$human_symbol[h_idx]))
    human_row <- human_row[!duplicated(names(human_row))]

    m_split <- strsplit(df$mouse_symbol, "|", fixed = TRUE)
    m_lens <- lengths(m_split)
    m_keep <- which(m_lens > 0L)
    m_syms <- unlist(m_split[m_keep], use.names = FALSE)
    m_rows <- rep.int(m_keep, m_lens[m_keep])
    m_valid <- nzchar(m_syms)
    mouse_row <- stats::setNames(m_rows[m_valid], toupper(m_syms[m_valid]))
    mouse_row <- mouse_row[!duplicated(names(mouse_row))]

    alias_split <- strsplit(df$aliases, "|", fixed = TRUE)
    primary_split <- strsplit(df$primary_aliases, "|", fixed = TRUE)
    name_list <- as.list(df$name)

    hint_text <- vapply(seq_len(n), function(i) {
        al <- alias_split[[i]]
        al <- al[nzchar(al)]
        nm <- df$name[[i]]
        parts <- utils::head(al, 6L)
        if (length(parts) < 3L && nzchar(nm) && !tolower(nm) %in% tolower(parts)) {
            parts <- c(parts, nm)
        }
        txt <- paste(parts, collapse = ", ")
        if (nchar(txt) > 120L) paste0(substr(txt, 1L, 117L), "...") else txt
    }, character(1L))

    all_phrases <- c(unlist(alias_split, use.names = FALSE), df$name)
    mw_phrases <- unique(all_phrases[grepl("[[:space:]]", all_phrases)])
    mw_keys <- unique(normalize_gene_alias_key(mw_phrases))
    mw_keys <- mw_keys[nchar(mw_keys) >= 5L]
    multiword_env <- if (length(mw_keys)) {
        list2env(stats::setNames(as.list(rep(TRUE, length(mw_keys))), mw_keys),
                 hash = TRUE, parent = emptyenv())
    } else {
        new.env(hash = TRUE, parent = emptyenv())
    }

    idx <- list(
        df = df,
        human_row = human_row,
        mouse_row = mouse_row,
        hint_text = hint_text,
        primary_exact = build_token_env(primary_split, normalize = FALSE),
        primary_norm = build_token_env(primary_split, normalize = TRUE),
        alias_exact = build_token_env(alias_split, normalize = FALSE),
        alias_norm = build_token_env(alias_split, normalize = TRUE),
        name_exact = build_token_env(name_list, normalize = FALSE),
        name_norm = build_token_env(name_list, normalize = TRUE),
        multiword_env = multiword_env
    )
    .gene_alias_cache$index <- idx
    idx
}

#' Check whether strings match known multi-word gene or protein aliases
#'
#' @param text Character vector of candidate phrases.
#' @return Logical vector indicating whether each phrase is a known multi-word alias.
#' @export
is_gene_alias_phrase <- function(text) {
    if (!length(text)) return(logical())
    idx <- load_gene_alias_index()
    keys <- normalize_gene_alias_key(text)
    vapply(keys, function(k) {
        nzchar(k) && exists(k, envir = idx$multiword_env, inherits = FALSE)
    }, logical(1L), USE.NAMES = FALSE)
}

#' Build searchable alias hint strings for matrix features
#'
#' @param features Character vector of gene symbols present in the count matrix.
#' @param species Optional species casing ("Human", "Mouse", or "Unknown").
#'   When NULL, species casing is inferred from `features`.
#' @return Named character vector of concise alias hints aligned with `features`.
#' @export
gene_alias_hints <- function(features, species = NULL) {
    features <- as.character(features %||% character())
    if (!length(features)) return(character())
    idx <- load_gene_alias_index()
    if (is.null(species)) species <- infer_alias_species(features)
    u_feat <- toupper(features)
    h_rows <- unname(idx$human_row[u_feat])
    m_rows <- unname(idx$mouse_row[u_feat])
    rows <- if (identical(species, "Mouse")) {
        ifelse(!is.na(m_rows), m_rows, h_rows)
    } else {
        ifelse(!is.na(h_rows), h_rows, m_rows)
    }
    hints <- ifelse(is.na(rows), "", idx$hint_text[rows])
    stats::setNames(hints, features)
}

#' Resolve case mismatches, CD nomenclature, and protein aliases against matrix features
#'
#' @param genes Character vector of queried gene symbols, CD markers, or protein names.
#' @param features Character vector of canonical gene symbols present in the count matrix.
#' @param species Optional species casing ("Human", "Mouse", or "Unknown").
#'   When NULL, species casing is inferred from `features`.
#' @return Data frame with columns `query`, `match`, `kind`, and list-column `candidates`.
#' @export
resolve_gene_aliases <- function(genes, features, species = NULL) {
    genes <- as.character(genes %||% character())
    genes <- genes[!is.na(genes) & nzchar(trimws(genes))]
    features <- as.character(features %||% character())
    features <- features[!is.na(features) & nzchar(features)]
    if (!length(genes)) {
        out <- data.frame(query = character(), match = character(), kind = character(), stringsAsFactors = FALSE)
        out$candidates <- list()
        return(out)
    }
    if (is.null(species)) species <- infer_alias_species(features)
    idx <- load_gene_alias_index()
    df <- idx$df

    feature_set <- unique(features)
    case_map <- split(feature_set, toupper(feature_set))

    row_to_symbols <- function(row_i) {
        h <- df$human_symbol[[row_i]]
        m_raw <- df$mouse_symbol[[row_i]]
        m <- if (nzchar(m_raw)) strsplit(m_raw, "|", fixed = TRUE)[[1L]] else character()
        m <- m[nzchar(m)]
        m_fallback <- if (nzchar(h)) paste0(toupper(substring(h, 1L, 1L)), tolower(substring(h, 2L))) else character()

        ordered_groups <- if (identical(species, "Mouse")) {
            list(m, m_fallback, h)
        } else if (identical(species, "Human")) {
            list(h, m)
        } else {
            list(h, m, m_fallback)
        }
        for (grp in ordered_groups) {
            grp <- unique(grp[nzchar(grp)])
            if (!length(grp)) next
            exact_hits <- grp[grp %in% feature_set]
            if (length(exact_hits)) return(exact_hits)
            ci_hits <- unique(unlist(case_map[toupper(grp)], use.names = FALSE))
            if (length(ci_hits)) return(ci_hits)
        }
        character()
    }

    lookup_tier <- function(env, key) {
        if (!nzchar(key) || !exists(key, envir = env, inherits = FALSE)) return(character())
        rows <- get(key, envir = env, inherits = FALSE)
        unique(unlist(lapply(rows, row_to_symbols), use.names = FALSE))
    }

    n_q <- length(genes)
    matches <- rep(NA_character_, n_q)
    kinds <- rep("missing", n_q)
    cands_list <- vector("list", n_q)

    for (i in seq_len(n_q)) {
        q <- trimws(genes[[i]])
        if (q %in% feature_set) {
            matches[[i]] <- q
            kinds[[i]] <- "exact"
            cands_list[[i]] <- q
            next
        }
        ci <- case_map[[toupper(q)]]
        if (length(ci) == 1L) {
            matches[[i]] <- ci[[1L]]
            kinds[[i]] <- "case"
            cands_list[[i]] <- ci
            next
        } else if (length(ci) > 1L) {
            kinds[[i]] <- "ambiguous"
            cands_list[[i]] <- ci
            next
        }

        k_exact <- tolower(q)
        k_norm <- normalize_gene_alias_key(q)
        tiers <- list(
            list(env = idx$primary_exact, key = k_exact),
            list(env = idx$primary_norm, key = if (nchar(k_norm) >= 2L) k_norm else ""),
            list(env = idx$alias_exact, key = k_exact),
            list(env = idx$alias_norm, key = if (nchar(k_norm) >= 2L) k_norm else ""),
            list(env = idx$name_exact, key = k_exact),
            list(env = idx$name_norm, key = if (nchar(k_norm) >= 4L) k_norm else "")
        )
        found <- character()
        for (tier in tiers) {
            hits <- lookup_tier(tier$env, tier$key)
            if (length(hits)) {
                found <- hits
                break
            }
        }
        if (length(found) == 1L) {
            matches[[i]] <- found[[1L]]
            kinds[[i]] <- "alias"
            cands_list[[i]] <- found
        } else if (length(found) > 1L) {
            kinds[[i]] <- "ambiguous"
            cands_list[[i]] <- found
        } else {
            cands_list[[i]] <- character()
        }
    }

    out <- data.frame(query = genes, match = matches, kind = kinds, stringsAsFactors = FALSE)
    out$candidates <- cands_list
    out
}

#' Look up official HGNC/MGI gene names, orthologs, and aliases offline
#'
#' @param genes Character vector of gene symbols, CD designations, or protein aliases.
#' @param species Optional species hint ("Human", "Mouse", or "Unknown").
#' @return Data frame with columns `query`, `human_symbol`, `mouse_symbol`, `name`, `cd`, and `aliases`.
#' @export
describe_gene_symbols <- function(genes, species = NULL) {
    genes <- as.character(genes %||% character())
    genes <- genes[!is.na(genes) & nzchar(trimws(genes))]
    empty <- data.frame(
        query = character(), human_symbol = character(), mouse_symbol = character(),
        name = character(), cd = character(), aliases = character(),
        stringsAsFactors = FALSE
    )
    if (!length(genes)) return(empty)
    idx <- load_gene_alias_index()
    df <- idx$df
    if (!nrow(df)) return(empty)

    lookup_row <- function(q) {
        u <- toupper(q)
        prefer_mouse <- identical(species, "Mouse")
        if (prefer_mouse) {
            if (u %in% names(idx$mouse_row)) return(idx$mouse_row[[u]])
            if (u %in% names(idx$human_row)) return(idx$human_row[[u]])
        } else {
            if (u %in% names(idx$human_row)) return(idx$human_row[[u]])
            if (u %in% names(idx$mouse_row)) return(idx$mouse_row[[u]])
        }
        k_exact <- tolower(q)
        k_norm <- normalize_gene_alias_key(q)
        tiers <- list(
            list(env = idx$primary_exact, key = k_exact),
            list(env = idx$primary_norm, key = if (nchar(k_norm) >= 2L) k_norm else ""),
            list(env = idx$alias_exact, key = k_exact),
            list(env = idx$alias_norm, key = if (nchar(k_norm) >= 3L) k_norm else ""),
            list(env = idx$name_exact, key = k_exact)
        )
        for (tier in tiers) {
            if (nzchar(tier$key) && exists(tier$key, envir = tier$env, inherits = FALSE)) {
                rows <- get(tier$key, envir = tier$env, inherits = FALSE)
                if (length(rows) == 1L) return(rows[[1L]])
                if (length(rows) > 1L) return(rows[[1L]])
            }
        }
        NA_integer_
    }

    rows <- vapply(trimws(genes), lookup_row, integer(1L), USE.NAMES = FALSE)
    n <- length(genes)
    clean_aliases <- function(r) {
        if (is.na(r)) return("")
        raw <- unlist(strsplit(c(df$primary_aliases[[r]], df$aliases[[r]]), "|", fixed = TRUE), use.names = FALSE)
        raw <- unique(trimws(gsub('^"|"$', "", raw)))
        raw <- raw[nzchar(raw)]
        paste(utils::head(raw, 6L), collapse = ", ")
    }
    data.frame(
        query = genes,
        human_symbol = ifelse(is.na(rows), "", df$human_symbol[rows]),
        mouse_symbol = ifelse(is.na(rows), "", df$mouse_symbol[rows]),
        name = ifelse(is.na(rows), "", df$name[rows]),
        cd = ifelse(is.na(rows), "", df$cd[rows]),
        aliases = vapply(rows, clean_aliases, character(1L)),
        stringsAsFactors = FALSE
    )
}
