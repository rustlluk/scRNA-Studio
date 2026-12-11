% Generated from roxygen2 comments in R/
\name{set_count_metadata}
\alias{set_count_metadata}
\title{Edit an annotation for selected cells}
\usage{
set_count_metadata(sample, column, wells, values)
}
\arguments{
\item{sample}{Imported count sample.}
\item{column}{Annotation column to create or update.}
\item{wells}{Cell IDs to update.}
\item{values}{Character annotations, one per cell or a single shared value.}
}
\value{The updated count sample.}
\description{Edit an annotation for selected cells.}
