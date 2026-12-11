% Generated for scRNAStudio offline AI knowledge base
\name{ai_kb_chunks}
\alias{ai_kb_chunks}
\title{Load the offline scRNA Studio AI knowledge base}
\usage{
ai_kb_chunks(refresh = FALSE)
}
\arguments{
\item{refresh}{Logical; force reloading from disk instead of using the session cache.}
}
\value{A list containing the chunk table and precomputed BM25 index structures.}
\description{Loads the bundled offline knowledge base (\code{ai-kb.rds}) containing \code{scRNAStudio} API docs, pipeline scripts, the analysis guide, FAQs, and curated Seurat 6.0.1 reference summaries.}
