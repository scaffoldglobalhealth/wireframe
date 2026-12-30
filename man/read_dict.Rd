\name{read_dict}
\alias{read_dict}
\alias{write_dict}
\title{Read or write a data dictionary}
\usage{
read_dict(path, format, ...)

write_dict(dict, path, format, ...)
}
\arguments{
\item{path}{File path to read from or write to.}
\item{format}{Dictionary format (\code{"odk"}, \code{"csv"},
\code{"xlsx"}, \code{"datadict"} / \code{"yaml"}, \code{"redcap"},
\code{"dhis2"}, \code{"godata"}, or \code{"cdisc"} / \code{"define_xml"}).}
\item{...}{Additional arguments passed to the format adapter (for example,
\code{sheet} for multi-form ODK or DHIS2 XLSX workbooks, or
\code{clean = TRUE} for \code{read_dict()}).}
\item{dict}{A \code{<wireframe_dict>} object.}
}
\value{
\code{read_dict()} returns a \code{<wireframe_dict>}. \code{write_dict()}
returns \code{path} invisibly.
}
\description{
Facade functions dispatching to format-specific adapters for ODK XLSForm
(\code{.xlsx}), flat CSV, two-sheet Excel (\code{variables}/\code{choices}),
\code{tidyverse/data-dict} YAML (\code{data-dict.yaml}), REDCap 18-column
CSV/XLSX, DHIS2 metadata JSON and \code{OptionCodes} XLSX, WHO Go.Data outbreak
template JSON, and CDISC Define-XML 1.0/2.0/2.1 dictionaries.
}
