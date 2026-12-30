\name{as_flat}
\alias{as_flat}
\alias{as_split}
\title{Flatten or split a \code{wireframe_dict}}
\usage{
as_flat(dict, keep_empty = FALSE, include_ext = FALSE)

as_split(dict)
}
\arguments{
\item{dict}{A \code{<wireframe_dict>} object.}
\item{keep_empty}{Logical; include non-categorical variables with no options.}
\item{include_ext}{Logical; retain the \code{ext} list-column in
\code{as_flat()}.}
}
\value{
For \code{as_flat()}, a tibble with one row per variable-option pair. For
\code{as_split()}, a named list with elements \code{variables} and
\code{choices}.
}
\description{
\code{as_flat()} unnests the \code{options} list-column into a flat tibble
ready for \code{matchmaker::match_df()} (including multilingual translation via
\code{option_label_<lang>}). \code{as_split()} returns separate
\code{variables} and \code{choices} tibbles.
}
