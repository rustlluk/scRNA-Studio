\name{save_count_project}
\alias{save_count_project}
\title{Save an scRNA Studio project checkpoint}
\usage{
save_count_project(
  path,
  sample,
  query = NULL,
  qc = NULL,
  clustering = NULL,
  population = NULL,
  bubble_plot = NULL,
  integration = NULL,
  qc_profiles = NULL,
  code = NULL,
  plot = NULL,
  cell_filter = NULL,
  plate_profiles = NULL
)
}
\arguments{
\item{path}{Destination RDS file.}
\item{sample}{Imported count sample with its cell annotations.}
\item{query, population, bubble_plot}{Optional exploratory query settings.}
\item{qc}{Optional applied QC settings.}
\item{clustering, integration}{Optional completed Seurat checkpoints and their settings.}
\item{qc_profiles}{Optional saved QC comparison profiles A and B.}
\item{code}{Optional R Code execution history and named Seurat checkpoints.}
\item{plot}{Optional general plot settings.}
\item{cell_filter}{Optional post-QC well, metadata, and gene-expression filter settings.}
\item{plate_profiles}{Optional saved Plate Designer sample profiles.}
}
\value{
The destination path, invisibly.
}
\description{
Save an scRNA Studio project checkpoint
}
