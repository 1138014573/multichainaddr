\name{inspect_address}
\alias{inspect_address}
\title{Inspect a Cryptocurrency Address and Optional Memo}
\usage{
inspect_address(chain, address, memo = NULL)
}
\arguments{
\item{chain}{Character scalar naming the blockchain (see \code{\link{list_supported_chains}}).}

\item{address}{Character scalar containing the wallet address.}

\item{memo}{Optional character scalar containing a memo or destination tag.}
}
\value{
A list with fields \code{valid}, \code{chain}, \code{address_type},
  \code{memo_policy}, and \code{reason}.
}
\description{
Performs deterministic format, checksum (for Bech32/Bech32m chains), and memo
policy validation for a given blockchain network.
}
\examples{
inspect_address("ethereum", "0x742d35Cc6634C0532925a3b844Bc454e4438f44e")
inspect_address("bitcoin", "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4")
}
