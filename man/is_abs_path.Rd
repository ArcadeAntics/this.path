%%
%% this.path : Get Executing Script's Path
%% Copyright (C) 2026   Iris Simmons
%%


\name{is_abs_path}
\alias{is_abs_path}
\title{Absolute File Paths}
\description{
  Determine if a file path is absolute.
}
\usage{
is_abs_path(path, expand = TRUE)
}
\arguments{
  \item{path}{character vector, containing path names.}

  \item{expand}{logical. Should tilde (see \codelink2{base}{path.expand}) be
    expanded?}
}
\details{
  \describe{
    \item{On Windows:}{

      a path is absolute if it starts with a drive such as \string{d:/} or a
      network share such as \string{//host/share}.
    }

    \item{Under Unix-alikes:}{

      a path is absolute if it starts with \string{/}.
    }
  }
}
\value{
  Logical vector of the same length as \code{path} comprised of \code{TRUE} and
  / / or \code{FALSE}.
}
\examples{
is_abs_path(c(
    "d:/path/to/file",
    "//host/share/path/to/file",
    "/path/to/file"
))

is_abs_path(c("path/to/file", ""))
}
