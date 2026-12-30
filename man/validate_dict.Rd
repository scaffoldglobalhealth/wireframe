\name{validate_dict}
\alias{validate_dict}
\title{Validate a canonical \code{wireframe_dict}}
\usage{
validate_dict(dict, error = TRUE)
}
\arguments{
\item{dict}{A \code{<wireframe_dict>} object.}
\item{error}{Logical; if \code{TRUE} throws on failure, otherwise returns
\code{list(valid, errors)}.}
}
\value{
Invisibly \code{dict} when \code{error = TRUE}, or \code{list(valid, errors)}
when \code{error = FALSE}.
}
\description{
Checks required canonical columns, non-empty variable names, uniqueness of
\code{(table, name)}, valid \code{type} values, nested \code{options}
structure, \code{min}/\code{max} ordering, and mini-DSL syntax of
\code{relevant} and \code{constraint}.
}
