\name{apply_labels}
\alias{apply_labels}
\title{Apply variable and value labels from a \code{wireframe_dict}}
\usage{
apply_labels(x, dict, lang = NULL)
}
\arguments{
\item{x}{A data frame or named list of data frames.}
\item{dict}{A \code{<wireframe_dict>} object.}
\item{lang}{Optional language code (e.g. \code{"en"}, \code{"fr"}).}
}
\value{
\code{x} with \code{"label"} and \code{"labels"} attributes applied.
}
\description{
Sets \code{haven}/\code{labelled}-compatible variable and value label
attributes using \code{label_<lang>} and \code{option_label_<lang>} when
available.
}
