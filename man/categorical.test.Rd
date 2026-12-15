\name{categorical.test}

\alias{categorical.test}

\title{Categorical Information}

\description{Summarization of the categorical information.}

\usage{
categorical.test (name,x,y,total.column=FALSE,...)
}

\arguments{
  \item{name}{the name of the feature.}
  \item{x}{the information to summarize.}
  \item{y}{the classification of the cohort.}
  \item{total.column}{option to visualize the total (by default = "\code{FALSE}").}
    \item{...}{further arguments to be passed to the function.}

}

\details{
For unordered categories, Fisher's exact test is attempted first. If the default
exact calculation fails with a FEXACT computational error, the function warns
and retries using Monte Carlo simulation with \code{B = 100000} replicates.
Set a seed before calling for reproducibility. The smallest possible simulated
p-value is \code{1 / (B + 1)}; it is not an exact tail probability.

Arguments in \code{...} are forwarded to \code{fisher.test}, including
\code{workspace}, \code{B}, and \code{simulate.p.value}. An explicit
\code{simulate.p.value = FALSE} requests exact calculation without automatic
fallback. An explicit \code{simulate.p.value = TRUE} requests simulation
immediately. Unused factor levels remain in the displayed summaries but rows
and columns with zero margins are removed from the test table.
The \code{"test method"} attribute records the Fisher test method used.
}
\value{
    The function returns a table with the summarized information and The p-value computated using the Fisher's test.
  }

\author{Stefano Cacciatore}

  \seealso{\code{\link{correlation.test}},\code{\link{continuous.test}}, \code{\link{txtsummary}}}

\examples{

data(prostate)

hosp=prostate[,"Hospital"]
gender=prostate[,"Gender"]
GS=prostate[,"Gleason score"]
BMI=prostate[,"BMI"]
age=prostate[,"Age"]

A=categorical.test("Gender",gender,hosp)
B=categorical.test("Gleason score",GS,hosp)

C=continuous.test("BMI",BMI,hosp,digits=2)
D=continuous.test("Age",age,hosp,digits=1)

rbind(A,B,C,D)


}
\keyword{categorical.test}
