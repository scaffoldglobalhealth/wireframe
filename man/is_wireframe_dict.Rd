\name{is_wireframe_dict}
\alias{is_wireframe_dict}
\alias{dict_meta}
\title{Inspect a \code{wireframe_dict} object}
\usage{
is_wireframe_dict(x)

dict_meta(x)
}
\arguments{
\item{x}{Object to test or inspect.}
}
\value{
\code{is_wireframe_dict()} returns a logical scalar; \code{dict_meta()} returns
a named list of dictionary-level metadata.
}
\description{
Helper functions to check whether an object inherits from \code{wireframe_dict}
and to access its \code{"meta"} attribute.
}
