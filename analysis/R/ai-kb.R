.ai_kb_cache <- new.env(parent = emptyenv())

.ai_kb_stopwords <- c(
    "the", "and", "for", "with", "that", "this", "from", "your", "into",
    "when", "what", "how", "can", "are", "was", "were", "will", "would",
    "should", "could", "have", "has", "had", "not", "but", "all", "any",
    "use", "used", "using", "you", "our", "its", "their", "then", "than",
    "which", "where", "why", "who", "also", "more", "most", "only", "some",
    "such", "each", "other", "about", "after", "before", "between", "does",
    "did", "doing", "been", "being", "here", "there", "these", "those"
)

ai_kb_tokenize <- function(text) {
    text <- paste(as.character(text %||% ""), collapse = " ")
    if (!nzchar(trimws(text))) return(character())
    lower <- tolower(text)
    raw_tokens <- regmatches(lower, gregexpr("[a-z0-9_.:/-]+", lower, perl = TRUE))[[1L]]
    if (!length(raw_tokens)) return(character())
    parts <- unlist(strsplit(raw_tokens, "[_.:/-]+", perl = TRUE), use.names = FALSE)
    tokens <- c(raw_tokens, parts)
    tokens <- gsub("^[^a-z0-9]+|[^a-z0-9]+$", "", tokens, perl = TRUE)
    tokens <- tokens[nchar(tokens) >= 2L & !(tokens %in% .ai_kb_stopwords)]
    tokens
}

ai_kb_data_path <- function() {
    installed <- system.file("extdata", "ai-kb.rds", package = "scRNAStudio")
    if (nzchar(installed) && file.exists(installed)) return(installed)
    local_path <- file.path("analysis", "inst", "extdata", "ai-kb.rds")
    if (file.exists(local_path)) return(local_path)
    ""
}

empty_ai_kb <- function() {
    list(
        version = 1L,
        built_at = NA_character_,
        chunks = data.frame(
            id = character(),
            source = character(),
            workflow = character(),
            title = character(),
            url = character(),
            keywords = character(),
            text = character(),
            stringsAsFactors = FALSE
        ),
        doc_tf = list(),
        doc_lengths = numeric(),
        avg_dl = 1,
        idf = numeric(),
        keywords_lower = list()
    )
}

build_ai_kb_index <- function(chunks) {
    if (!is.data.frame(chunks) || !nrow(chunks)) return(empty_ai_kb())
    n_docs <- nrow(chunks)
    doc_tokens <- lapply(seq_len(n_docs), function(i) {
        c(
            ai_kb_tokenize(chunks$title[[i]]),
            ai_kb_tokenize(chunks$title[[i]]),
            ai_kb_tokenize(chunks$keywords[[i]]),
            ai_kb_tokenize(chunks$keywords[[i]]),
            ai_kb_tokenize(chunks$text[[i]])
        )
    })
    doc_lengths <- vapply(doc_tokens, length, numeric(1L))
    avg_dl <- mean(doc_lengths)
    if (!is.finite(avg_dl) || avg_dl <= 0) avg_dl <- 1

    doc_tf <- lapply(doc_tokens, function(toks) {
        if (!length(toks)) return(integer())
        tab <- table(toks)
        stats::setNames(as.integer(tab), names(tab))
    })

    all_terms <- unique(unlist(lapply(doc_tf, names), use.names = FALSE))
    df_counts <- stats::setNames(integer(length(all_terms)), all_terms)
    for (tf in doc_tf) {
        if (length(tf)) {
            nms <- names(tf)
            df_counts[nms] <- df_counts[nms] + 1L
        }
    }
    idf <- log((n_docs - df_counts + 0.5) / (df_counts + 0.5) + 1)
    keywords_lower <- lapply(seq_len(n_docs), function(i) {
        kw <- tolower(trimws(strsplit(chunks$keywords[[i]] %||% "", "[,;|\\s]+", perl = TRUE)[[1L]]))
        unique(kw[nzchar(kw)])
    })

    list(
        version = 1L,
        built_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
        chunks = chunks,
        doc_tf = doc_tf,
        doc_lengths = doc_lengths,
        avg_dl = avg_dl,
        idf = idf,
        keywords_lower = keywords_lower
    )
}

#' Load the offline scRNA Studio AI knowledge base
#'
#' @param refresh Logical; force reloading from disk instead of using the session cache.
#' @return A list containing the chunk table and precomputed BM25 index structures.
#' @export
ai_kb_chunks <- function(refresh = FALSE) {
    if (!isTRUE(refresh) && !is.null(.ai_kb_cache$kb)) return(.ai_kb_cache$kb)
    path <- ai_kb_data_path()
    if (!nzchar(path)) {
        kb <- empty_ai_kb()
        .ai_kb_cache$kb <- kb
        return(kb)
    }
    kb <- tryCatch(readRDS(path), error = function(e) empty_ai_kb())
    if (!is.list(kb) || !is.data.frame(kb$chunks)) kb <- empty_ai_kb()
    if (is.null(kb$doc_tf) || is.null(kb$idf)) kb <- build_ai_kb_index(kb$chunks)
    .ai_kb_cache$kb <- kb
    kb
}

score_ai_kb_bm25 <- function(kb, query, workflow = "", k1 = 1.5, b = 0.75) {
    n_docs <- nrow(kb$chunks)
    if (!n_docs) return(numeric())
    q_tokens <- unique(ai_kb_tokenize(query))
    if (!length(q_tokens)) return(numeric(n_docs))

    q_lower <- tolower(paste(as.character(query %||% ""), collapse = " "))
    q_raw_tokens <- unique(regmatches(q_lower, gregexpr("[a-z0-9_.:-]+", q_lower, perl = TRUE))[[1L]])
    q_raw_tokens <- gsub("^[^a-z0-9]+|[^a-z0-9]+$", "", q_raw_tokens, perl = TRUE)
    q_raw_tokens <- q_raw_tokens[nzchar(q_raw_tokens)]

    idf_map <- kb$idf
    valid_q <- q_tokens[q_tokens %in% names(idf_map)]
    scores <- numeric(n_docs)
    avg_dl <- kb$avg_dl %||% 1

    if (length(valid_q)) {
        for (i in seq_len(n_docs)) {
            tf_vec <- kb$doc_tf[[i]]
            if (!length(tf_vec)) next
            hits <- intersect(valid_q, names(tf_vec))
            if (!length(hits)) next
            dl <- kb$doc_lengths[[i]]
            norm_len <- 1 - b + b * (dl / avg_dl)
            f <- unname(tf_vec[hits])
            idf <- unname(idf_map[hits])
            scores[[i]] <- sum(idf * (f * (k1 + 1)) / (f + k1 * norm_len))
        }
    }

    # Strong boost for explicit function/parameter/symbol keyword matches
    if (length(q_raw_tokens)) {
        for (i in seq_len(n_docs)) {
            kw <- kb$keywords_lower[[i]]
            if (!length(kw)) next
            exact_hits <- sum(q_raw_tokens %in% kw)
            if (exact_hits > 0L) scores[[i]] <- scores[[i]] + 3.5 * exact_hits
        }
    }

    # Workflow affinity boost when a document already has lexical relevance
    wf <- tolower(trimws(as.character(workflow %||% "")))
    if (nzchar(wf)) {
        doc_wf <- tolower(trimws(as.character(kb$chunks$workflow)))
        pos <- scores > 0
        same_wf <- pos & (doc_wf == wf)
        gen_wf <- pos & (doc_wf == "general")
        scores[same_wf] <- scores[same_wf] * 1.35
        scores[gen_wf] <- scores[gen_wf] * 1.05
    }

    # Gentle intent-aware balancing so R coding queries favor API/script/Seurat chunks
    # while biological / marker / protocol interpretation queries favor biology/markers chunks.
    if ("source" %in% names(kb$chunks) && any(scores > 0)) {
        doc_src <- tolower(as.character(kb$chunks$source))
        pos <- scores > 0
        is_code_q <- grepl("\\b(rscript|ggplot|layerdata|joinlayers|findmarkers|seurat|scrnastudio|script|function|argument|error|warning|syntax|slot|assay5|code)\\b",
                           q_lower, perl = TRUE)
        is_bio_q <- grepl("\\b(marker|markers|cell[- ]?type|lineage|annotate|label|doublet|ambient|dropout|sparsity|umi|smart-?seq|droplet|plate|protocol|pbmc|t[- ]?cell|b[- ]?cell|monocyte|macrophage|dendritic|nk|platelet|erythroid|epithelial|fibroblast|endothelial|neuron|microglia|ribosomal|stress|dissociation|pseudoreplication|batch|what is|what does)\\b",
                          q_lower, perl = TRUE)
        if (is_code_q && !is_bio_q) {
            code_mask <- pos & (doc_src %in% c("api", "script", "seurat"))
            scores[code_mask] <- scores[code_mask] * 1.15
        } else if (is_bio_q && !is_code_q) {
            bio_mask <- pos & (doc_src %in% c("biology", "markers"))
            scores[bio_mask] <- scores[bio_mask] * 1.20
        }
    }

    scores
}

#' Fuse BM25 lexical scores and embedding similarity scores using Reciprocal Rank Fusion
#'
#' @param bm25_scores Numeric vector of lexical BM25 scores aligned with KB chunks.
#' @param embed_scores Numeric vector of cosine similarity scores aligned with KB chunks.
#' @param k Smoothing constant in the RRF denominator (default 60).
#' @param bm25_weight Weight applied to the lexical BM25 RRF term.
#' @param embed_weight Weight applied to the dense embedding RRF term.
#' @return Numeric vector of fused RRF scores.
#' @export
combine_hybrid_ranks <- function(bm25_scores, embed_scores, k = 60L, bm25_weight = 1.0, embed_weight = 1.0) {
    n <- length(bm25_scores)
    if (!n) return(numeric())
    fused <- numeric(n)
    k <- max(1, as.numeric(k))

    pos_bm25 <- which(is.finite(bm25_scores) & bm25_scores > 0)
    if (length(pos_bm25)) {
        ord_b <- pos_bm25[order(bm25_scores[pos_bm25], decreasing = TRUE)]
        fused[ord_b] <- fused[ord_b] + bm25_weight / (k + seq_along(ord_b))
    }

    if (length(embed_scores) == n) {
        pos_emb <- which(is.finite(embed_scores) & embed_scores > 0)
        if (length(pos_emb)) {
            ord_e <- pos_emb[order(embed_scores[pos_emb], decreasing = TRUE)]
            fused[ord_e] <- fused[ord_e] + embed_weight / (k + seq_along(ord_e))
        }
    }

    fused
}

#' Search the offline scRNA Studio knowledge base
#'
#' @param query User question or search string.
#' @param workflow Optional active Studio workflow name for score boosting.
#' @param top_k Maximum number of chunks to return.
#' @param max_chars Maximum cumulative character budget across returned chunk texts.
#' @param source Optional character vector filtering chunk sources (e.g. api, script, guide, faq, seurat).
#' @param embed_scores Optional numeric vector of dense embedding cosine similarities aligned with \code{ai_kb_chunks()$chunks}.
#' @return Data frame of matched chunks sorted by relevance score.
#' @export
search_ai_kb <- function(query, workflow = "", top_k = 5L, max_chars = 6500L, source = NULL, embed_scores = NULL) {
    kb <- ai_kb_chunks()
    chunks <- kb$chunks
    empty <- data.frame(
        id = character(), source = character(), workflow = character(),
        title = character(), url = character(), score = numeric(), text = character(),
        stringsAsFactors = FALSE
    )
    if (!nrow(chunks)) return(empty)

    bm25 <- score_ai_kb_bm25(kb, query, workflow = workflow)
    scores <- if (!is.null(embed_scores) && length(embed_scores) == nrow(chunks)) {
        combine_hybrid_ranks(bm25, embed_scores)
    } else {
        bm25
    }

    keep <- scores > 0
    if (!is.null(source) && length(source)) {
        keep <- keep & (chunks$source %in% source)
    }
    idx <- which(keep)
    if (!length(idx)) return(empty)
    idx <- idx[order(scores[idx], decreasing = TRUE)]

    top_k <- max(1L, as.integer(top_k %||% 5L))
    max_chars <- max(500L, as.integer(max_chars %||% 6500L))
    chosen <- integer()
    used_chars <- 0L
    for (i in idx) {
        if (length(chosen) >= top_k) break
        len <- nchar(chunks$text[[i]]) + nchar(chunks$title[[i]]) + 40L
        if (length(chosen) > 0L && used_chars + len > max_chars) next
        chosen <- c(chosen, i)
        used_chars <- used_chars + len
    }
    if (!length(chosen)) return(empty)

    data.frame(
        id = chunks$id[chosen],
        source = chunks$source[chosen],
        workflow = chunks$workflow[chosen],
        title = chunks$title[chosen],
        url = chunks$url[chosen],
        score = round(scores[chosen], 4L),
        text = chunks$text[chosen],
        stringsAsFactors = FALSE
    )
}
