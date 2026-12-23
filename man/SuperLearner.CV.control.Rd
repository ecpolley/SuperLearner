\name{SuperLearner.CV.control}
\alias{SuperLearner.CV.control}

\title{
Control parameters for the cross validation steps in \code{SuperLearner}
}
\description{
Control parameters for the cross validation steps in \code{SuperLearner}
}
\usage{
SuperLearner.CV.control(V = 10L, stratifyCV = FALSE, shuffle = TRUE, 
  validRows = NULL)
}

\arguments{
  \item{V}{
Integer. Number of splits for the V-fold cross-validation step. The default is 10. In most cases, between 10 and 20 splits works well. When \code{validRows} is \code{NULL} and \code{stratifyCV = FALSE}, if \code{V} exceeds \code{nrow(X)} (when \code{id} is \code{NULL}), leave-one-out cross-validation is performed with \code{nrow(X)} folds; if \code{id} is provided and \code{V} exceeds \code{length(unique(id))}, \code{length(unique(id))} cluster folds are created. In \code{\link{CV.SuperLearner}}, \code{V} is reduced to that upper bound with a warning when \code{validRows} is \code{NULL}. When \code{stratifyCV = TRUE}, \code{\link{CVFolds}} errors if \code{id} is provided or if \code{V} exceeds the count of either binary outcome class.
}
  \item{stratifyCV}{
Logical. Should the data splits be stratified by a binary response? Attempts to maintain the same ratio in each training and validation sample.
}
  \item{shuffle}{
Logical. Should the rows of \code{X} be shuffled before creating the splits.
}
  \item{validRows}{
A List. Use this to pass pre-specified rows for the sample splits. The length of the list should be \code{V} and each entry in the list should contain a vector with the row numbers of the corresponding validation sample.
}
}

\value{
A list containing the control parameters
}

\keyword{utilities}