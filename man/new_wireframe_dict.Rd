\name{new_wireframe_dict}
\alias{new_wireframe_dict}
\title{Construct a canonical \code{wireframe_dict} object}
\usage{
new_wireframe_dict(x = tibble::tibble(), meta = list())
}
\arguments{
\item{x}{A data frame or tibble containing at least variable definitions.}
\item{meta}{Optional named list of table-level metadata.}
}
\value{
A \code{<wireframe_dict>} object (subclass of \code{tbl_df}).
}
\description{
Builds a \code{<wireframe_dict>} S3 object subclassing \code{tibble::tibble()}
with all canonical columns normalised and table-level metadata stored in the
\code{"meta"} attribute.
}
