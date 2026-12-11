% Generated for scRNAStudio offline AI knowledge base
\name{search_ai_kb}
\alias{search_ai_kb}
\title{Search the offline scRNA Studio knowledge base}
\usage{
search_ai_kb(query, workflow = "", top_k = 5L, max_chars = 6500L,
    source = NULL, embed_scores = NULL)
}
\arguments{
\item{query}{User question or search string.}
\item{workflow}{Optional active Studio workflow name for score boosting.}
\item{top_k}{Maximum number of chunks to return.}
\item{max_chars}{Maximum cumulative character budget across returned chunk texts.}
\item{source}{Optional character vector filtering chunk sources (e.g. api, script, guide, faq, seurat).}
\item{embed_scores}{Optional numeric vector of dense embedding cosine similarities aligned with \code{ai_kb_chunks()$chunks}.}
}
\value{Data frame of matched chunks sorted by relevance score.}
\description{Retrieves relevant documentation chunks using Okapi BM25 with workflow and symbol boosting, or hybrid Reciprocal Rank Fusion when embedding similarities are supplied.}
