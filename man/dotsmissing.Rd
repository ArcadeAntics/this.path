%%
%% this.path : Get Executing Script's Path
%% Copyright (C) 2023-2025   Iris Simmons
%%


\name{dotsmissing}
\alias{dotsmissing}
\alias{...missing}
\alias{..missing}
\title{Does \dots have Values?}
\description{
  \code{...missing()} can be used to test whether a value was specified for
  each argument of \code{\dots}.

  \code{..missing(n)} can be used to test whether a value was specified for one
  specified argument of \code{\dots}. It is a functional way to get
  \code{missing(..\var{n})} and basically the same as
  \code{eval(sprintf("missing(..\%d)", n))}, just more elegant and efficient.
}
\usage{
...missing()
..missing(n)
}
\arguments{
  \item{n}{a positive integer.}
}
\examples{
f <- function(...) ...missing()
g <- function(...) ..missing(...length())


f(1, 2, , 4, 5, 6, )
g(1, 2, , 4, 5, 6, )
g(1, 2, , 4, 5, 6, 7)
}
