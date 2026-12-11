% Generated for scRNAStudio offline AI knowledge base
\name{combine_hybrid_ranks}
\alias{combine_hybrid_ranks}
\title{Fuse BM25 lexical scores and embedding similarity scores using Reciprocal Rank Fusion}
\usage{
combine_hybrid_ranks(bm25_scores, embed_scores, k = 60L, bm25_weight = 1,
    embed_weight = 1)
}
\arguments{
\item{bm25_scores}{Numeric vector of lexical BM25 scores aligned with KB chunks.}
\item{embed_scores}{Numeric vector of cosine similarity scores aligned with KB chunks.}
\item{k}{Smoothing constant in the RRF denominator (default 60).}
\item{bm25_weight}{Weight applied to the lexical BM25 RRF term.}
\item{embed_weight}{Weight applied to the dense embedding RRF term.}
}
\value{Numeric vector of fused RRF scores.}
\description{Combines lexical BM25 scores and dense embedding cosine similarity scores into a single ranking using Reciprocal Rank Fusion.}
