\name{dplyr_reconstruct.wireframe_dict}
\alias{dplyr_reconstruct.wireframe_dict}
\alias{[.wireframe_dict}
\title{Preserve \code{wireframe_dict} class across \code{dplyr} and subsetting}
\usage{
\method{dplyr_reconstruct}{wireframe_dict}(data, template)

\method{[}{wireframe_dict}(x, i, j, drop = FALSE)
}
\arguments{
\item{data}{Reconstructed tibble from \code{dplyr}.}
\item{template}{Original \code{<wireframe_dict>}.}
\item{x}{A \code{<wireframe_dict>} object.}
\item{i, j}{Row and column indices.}
\item{drop}{Passed to underlying tibble subsetting.}
}
\value{
A \code{<wireframe_dict>} when all core columns remain, otherwise a plain
tibble.
}
\description{
S3 methods ensuring \code{dplyr} verbs and \code{[} subsetting retain the
\code{wireframe_dict} class and \code{meta} attribute when core columns remain,
and drop to a plain tibble otherwise.
}
