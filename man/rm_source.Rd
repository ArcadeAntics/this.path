%%
%% this.path : Get Executing Script's Path
%% Copyright (C) 2026   Iris Simmons
%%


\name{rm_source}
\alias{rm_source}
\alias{rm_source_subfun}
\title{Remove Stored Source from a Function or Language Object}
\description{
  \code{rm_source()} removes the copy of the original source code from a
  function.

  \code{rm_source_subfun()} removes the copies of the original source code only
  from the subfunctions of a function.
}
\usage{
rm_source(fn)
rm_source_subfun(fn)
}
\arguments{
  \item{fn}{a function or another language object from which to remove the
    source.}
}
\value{
  A copy of the \code{fn} object with the source removed.
}
\examples{
op <- options(keep.source = TRUE)
fn <- function(x) {
    x + 1  ## a comment, kept as part of the source
}
fn
names(attributes(fn))
names(attributes(body(fn)))
f2 <- rm_source(fn)
f2
is.null(attributes(f2))
is.null(attributes(body(f2)))

fn <- function(x) {
    function(y) x + y
}
f1 <- fn()
names(attributes(f1))
names(attributes(body(f1)))
f2 <- rm_source_subfun(fn)()
f2
is.null(attributes(f2))
is.null(attributes(body(f2)))
options(op)
}
