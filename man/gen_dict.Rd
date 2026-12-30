\name{gen_dict}
\alias{gen_dict}
\alias{sanitise_dict}
\title{Infer and sanitise a \code{wireframe_dict} from data}
\usage{
gen_dict(
  x,
  max_choices = 20L,
  id_cols = NULL,
  clean = FALSE,
  constraints = TRUE,
  sanitise = FALSE,
  min_count = 5L,
  path = NULL,
  format = NULL,
  ...
)

sanitise_dict(
  dict,
  x = NULL,
  min_count = 5L,
  id_cols = NULL,
  bound_pad = 0.05,
  quiet = FALSE
)
}
\arguments{
\item{x}{A data frame or named list of data frames.}
\item{max_choices}{Maximum unique non-NA character values treated as
\code{select_one}.}
\item{id_cols}{Column names forced to unique \code{text} identifiers.}
\item{clean}{Convert variable names and choice codes to lower snake_case.}
\item{constraints}{Infer numeric/date bounds and basic sex-to-pregnancy skip
logic.}
\item{sanitise}{Apply \code{sanitise_dict()} before returning.}
\item{min_count}{Minimum category count retained when sanitising with raw data.}
\item{path}{Optional file path to write the dictionary via \code{write_dict()}.}
\item{format}{Dictionary format required when \code{path} is supplied for
\code{write_dict()}.}
\item{...}{Additional arguments passed to \code{write_dict()}.}
\item{dict}{A \code{<wireframe_dict>} object.}
\item{bound_pad}{Fraction by which numeric bounds are padded outward before
rounding.}
\item{quiet}{Suppress summary message when \code{TRUE}.}
}
\value{
A \code{<wireframe_dict>} object (invisibly from \code{gen_dict()} when
\code{path} is supplied).
}
\description{
\code{gen_dict()} infers a canonical dictionary from single or multi-table data
frames, reading \code{haven}/\code{labelled} attributes directly.
\code{sanitise_dict()} masks PII/identifier options, suppresses rare
categories, coarsens bounds, and attaches a privacy audit table.
}
