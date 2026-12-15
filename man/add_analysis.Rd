\name{add_analysis}
\alias{add_analysis}
\title{Add analysis results to a clinical object}
\description{
  This function appends the results of an analysis to a clinical object.
}
\usage{
add_analysis(ma, name, x, ...)
}
\arguments{
  \item{...}{Additional arguments forwarded to the selected analysis function,
  such as \code{simulate.p.value} and \code{B} for Fisher testing.}
  \item{ma}{A clinical object to which results will be attached.}
  \item{name}{The name (string) of the analysis.}
  \item{x}{A numeric, factor, character, or logical feature vector with one value per entry in the grouping variable. Character and logical vectors are treated as categorical.}
}
\details{
The result columns follow the grouping levels in \code{ma}, with an optional
Total column. Existing summary rows are aligned by column name before
appending. Missing group columns in an existing table are restored with
\code{NA}; unknown or duplicated columns produce an error rather than being
discarded. A feature observed in fewer than two groups has no comparison
p-value, but its summary can still be appended.
}
\value{
  Returns the updated clinical object with the new analysis appended.
}
\examples{
data(prostate)


ma=initialization(prostate[,"Hospital"])
ma=add_analysis(ma,"Gender",prostate[,"Gender"])
ma=add_analysis(ma,"Gleason score",prostate[,"Gleason score"])
ma=add_analysis(ma,"BMI",prostate[,"BMI"])
ma=add_analysis(ma,"Age",prostate[,"Age"])
ma
}
\author{Stefano Cacciatore}
