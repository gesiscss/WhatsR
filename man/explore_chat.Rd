\name{explore_chat}
\alias{explore_chat}
\title{Explore a parsed WhatsApp chat in Shiny}
\usage{
explore_chat(data, view = c("auto", "anonymous", "raw"), launch = TRUE)
}
\arguments{
\item{data}{A data frame returned by \code{\link{parse_chat}}, including raw,
anonymized and combined output.}
\item{view}{Choose the initial view. \code{"auto"} uses the anonymized columns
when both views are available. With combined data the app can switch views.}
\item{launch}{If TRUE, run the app on localhost and open it in a browser.
If FALSE, return the Shiny app object.}
}
\description{Explore summary statistics, configurable plots and a searchable
record table for a parsed chat.}
\details{Sender, date and system-message filters apply across tabs. Reply
plots use the selected records. Word clouds, keyword dispersion and maps
require raw data. Anonymized views retain timestamps and aggregate features.
Map tiles in the raw location view are loaded from a map provider. Install the
optional shiny package to use this function.}
\value{Invisibly returns the result of \code{shiny::runApp()} when the app
stops, or a Shiny app object when \code{launch = FALSE}.}
