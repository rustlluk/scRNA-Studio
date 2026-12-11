% Generated from roxygen2 comments in R/
\name{read_count_folder}
\alias{read_count_folder}
\title{Read a 10x folder or combine its count subfolders}
\usage{
read_count_folder(folder)
}
\arguments{
\item{folder}{A 10x count folder or a parent containing 10x sample folders with matching features.}
}
\value{An imported count sample. For multiple samples, cell IDs include the source folder name.}
\description{Read a 10x folder or combine its count subfolders.}
