\name{gen_dict}
\alias{gen_dict}
\title{Infer a canonical \code{wireframe_dict} from a data frame}
\usage{
gen_dict(
  x,
  max_choices = 20L,
  id_cols = NULL,
  clean = FALSE,
  path = NULL,
  format = NULL,
  ...
)
}
\arguments{
\item{x}{A data frame or named list of data frames.}
\item{max_choices}{Maximum unique non-NA character values treated as
\code{select_one}.}
\item{id_cols}{Column names forced to unique \code{text} identifiers.}
\item{clean}{Convert variable names and choice codes to lower snake_case.}
\item{path}{Optional file path to write the dictionary via \code{write_dict()}.}
\item{format}{Dictionary format required when \code{path} is supplied for
\code{write_dict()}.}
\item{...}{Additional arguments passed to \code{write_dict()}.}
}
\value{
A \code{<wireframe_dict>} object (invisibly from \code{gen_dict()} when
\code{path} is supplied).
}
\description{
\code{gen_dict()} infers a canonical dictionary from single or multi-table data
frames, reading \code{haven}/\code{labelled} attributes directly. Bounds,
\code{relevant} skip logic, and \code{constraint} rules are not inferred
automatically; use \code{suggest_restrictions()} to review suggestions and
\code{apply_restrictions()} to add selected rules.
}
