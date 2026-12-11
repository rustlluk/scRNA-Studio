\name{rename_count_cells}
\alias{rename_count_cells}
\title{Rename count matrix columns from a barcode label table}
\usage{rename_count_cells(sample, path)}
\arguments{
  \item{sample}{Imported count sample.}
  \item{path}{CSV or TSV with a barcode or Sequence column and a well, wellID,
  or cell label column. An optional sample column limits matches by sample.}
}
\value{The sample with renamed count columns and matching cell IDs in its
metadata. Raw barcodes are kept. Unlisted barcodes retain their existing IDs.}
\description{Match labels against raw barcodes and retain sample prefixes for
combined imports. Reject mappings that would produce duplicate cell IDs.}
