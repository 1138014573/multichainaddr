\name{is_valid_address}
\alias{is_valid_address}
\title{Check Whether a Cryptocurrency Address Is Valid}
\usage{
is_valid_address(chain, address, memo = NULL)
}
\arguments{
\item{chain}{Character scalar naming the blockchain.}

\item{address}{Character scalar containing the wallet address.}

\item{memo}{Optional character scalar containing a memo or destination tag.}
}
\value{
Logical scalar (\code{TRUE} or \code{FALSE}).
}
\description{
Convenience wrapper around \code{\link{inspect_address}} returning a single
logical scalar.
}
\examples{
is_valid_address("solana", "11111111111111111111111111111111")
}
