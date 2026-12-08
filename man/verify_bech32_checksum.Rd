\name{verify_bech32_checksum}
\alias{verify_bech32_checksum}
\title{Verify Bech32 or Bech32m Checksum}
\usage{
verify_bech32_checksum(address)
}
\arguments{
\item{address}{Character scalar containing the candidate Bech32/Bech32m string.}
}
\value{
A list with logical \code{valid}, character \code{hrp}, and
  character \code{encoding} (\code{"bech32"}, \code{"bech32m"}, or \code{NA_character_}).
}
\description{
Validates the BIP-173 (Bech32) or BIP-350 (Bech32m) polymod checksum of an
address string without external dependencies.
}
\examples{
verify_bech32_checksum("bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4")
}
