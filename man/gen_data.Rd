\name{gen_data}
\alias{gen_data}
\title{Generate schema-driven synthetic data from a \code{wireframe_dict}}
\usage{
gen_data(
  dict,
  n = 300L,
  assoc = NULL,
  seed = NULL,
  lang = NULL,
  missing_rate = 0.05,
  labelled = FALSE
)
}
\arguments{
\item{dict}{A \code{<wireframe_dict>} object.}
\item{n}{Number of rows to generate per table.}
\item{assoc}{Reserved for Phase 4 companion associations specs (must be
\code{NULL}).}
\item{seed}{Optional integer seed (caller RNG state is restored on exit).}
\item{lang}{Optional language code for categorical display values when
\code{labelled = FALSE}.}
\item{missing_rate}{Baseline missingness in \code{[0, 1)} for non-required,
non-unique columns.}
\item{labelled}{Attach variable and value label attributes via
\code{apply_labels()}.}
}
\value{
A tibble for single-table dictionaries, or a named list of tibbles for
multi-table dictionaries.
}
\description{
Simulates synthetic datasets strictly conforming to variable types, choice
sets, \code{min}/\code{max} bounds, \code{required}/\code{unique} flags,
\code{relevant} skip logic, cross-column \code{constraint} expressions, and
multi-table foreign-key relationships.
}
