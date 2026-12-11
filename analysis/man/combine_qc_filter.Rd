\name{combine_qc_filter}
\alias{combine_qc_filter}
\title{Combine Step 2 QC settings with Step 3 post-QC cell/well filtering settings}
\usage{
combine_qc_filter(qc = NULL, cell_filter = NULL)
}
\arguments{
\item{qc}{Optional applied QC settings from Quality Control.}
\item{cell_filter}{Optional post-QC well, metadata, and gene-expression filter settings.}
}
\value{
Combined QC/filter settings list suitable for downstream functions, or \code{NULL}.
}
\description{
Combine Step 2 QC settings with Step 3 post-QC cell/well filtering settings
}
