\name{read_dict}
\alias{read_dict}
\alias{write_dict}
\title{Read or write a data dictionary}
\usage{
read_dict(path, format = NULL, ...)

write_dict(dict, path, format = NULL, ...)
}
\arguments{
\item{path}{File path to read from or write to.}
\item{format}{Optional format override (\code{"odk"}, \code{"csv"}, or
\code{"xlsx"}). Auto-detected when \code{NULL}.}
\item{...}{Additional arguments passed to the format adapter.}
\item{dict}{A \code{<wireframe_dict>} object.}
}
\value{
\code{read_dict()} returns a \code{<wireframe_dict>}. \code{write_dict()}
returns \code{path} invisibly.
}
\description{
Facade functions dispatching to format-specific adapters for ODK XLSForm
(\code{.xlsx}), flat CSV, and two-sheet Excel (\code{variables}/\code{choices})
dictionaries.
}
