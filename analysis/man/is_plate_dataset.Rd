% Generated for scRNAStudio dataset layout detection
\name{is_plate_dataset}
\alias{is_plate_dataset}
\title{Detect whether an imported count sample uses plate coordinates}
\usage{
is_plate_dataset(sample)
}
\arguments{
\item{sample}{Imported count sample returned by \code{read_count_sample()} or \code{read_count_folder()}.}
}
\value{Logical scalar (\code{TRUE} when plate row/column coordinates or barcode-to-well mapping metadata are present; \code{FALSE} for standard droplet/barcode datasets).}
\description{Determine whether an imported single-cell count sample carries plate row/column well coordinates so the interface can adapt between plate-based and droplet-based workflows.}
