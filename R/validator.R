.BECH32_CHARSET <- "qpzry9x8gf2tvdw0s3jn54khce6mua7l"

.CHAIN_SPECS <- list(
  bitcoin = list(family = "utxo_btc", memo_policy = "none"),
  litecoin = list(family = "utxo_ltc", memo_policy = "none"),
  dogecoin = list(family = "utxo_doge", memo_policy = "none"),
  bitcoincash = list(family = "bch", memo_policy = "none"),
  ethereum = list(family = "evm", memo_policy = "none"),
  arbitrum = list(family = "evm", memo_policy = "none"),
  optimism = list(family = "evm", memo_policy = "none"),
  base = list(family = "evm", memo_policy = "none"),
  polygon = list(family = "evm", memo_policy = "none"),
  bsc = list(family = "evm", memo_policy = "none"),
  avalanche = list(family = "evm", memo_policy = "none"),
  fantom = list(family = "evm", memo_policy = "none"),
  linea = list(family = "evm", memo_policy = "none"),
  scroll = list(family = "evm", memo_policy = "none"),
  zksync = list(family = "evm", memo_policy = "none"),
  blast = list(family = "evm", memo_policy = "none"),
  mantle = list(family = "evm", memo_policy = "none"),
  celo = list(family = "evm", memo_policy = "none"),
  gnosis = list(family = "evm", memo_policy = "none"),
  cronos = list(family = "evm", memo_policy = "none"),
  sonic = list(family = "evm", memo_policy = "none"),
  berachain = list(family = "evm", memo_policy = "none"),
  hyperliquid = list(family = "evm", memo_policy = "none"),
  monad = list(family = "evm", memo_policy = "none"),
  solana = list(family = "base58_32_44", memo_policy = "optional"),
  tron = list(family = "tron", memo_policy = "none"),
  sui = list(family = "hex64_0x", memo_policy = "none"),
  aptos = list(family = "hex64_0x", memo_policy = "none"),
  starknet = list(family = "hex64_0x", memo_policy = "none"),
  ton = list(family = "ton", memo_policy = "optional"),
  ripple = list(family = "xrp", memo_policy = "optional_numeric"),
  stellar = list(family = "stellar", memo_policy = "optional"),
  cosmos = list(family = "bech32_cosmos", hrp = "cosmos", memo_policy = "optional"),
  osmosis = list(family = "bech32_cosmos", hrp = "osmo", memo_policy = "optional"),
  celestia = list(family = "bech32_cosmos", hrp = "celestia", memo_policy = "optional"),
  injective = list(family = "bech32_cosmos", hrp = "inj", memo_policy = "optional"),
  sei = list(family = "bech32_cosmos", hrp = "sei", memo_policy = "optional"),
  thorchain = list(family = "bech32_cosmos", hrp = "thor", memo_policy = "optional"),
  dydx = list(family = "bech32_cosmos", hrp = "dydx", memo_policy = "optional"),
  near = list(family = "near", memo_policy = "optional"),
  polkadot = list(family = "ss58", memo_policy = "none"),
  kusama = list(family = "ss58", memo_policy = "none"),
  cardano = list(family = "cardano", memo_policy = "none"),
  algorand = list(family = "algorand", memo_policy = "optional"),
  hedera = list(family = "hedera", memo_policy = "optional"),
  filecoin = list(family = "filecoin", memo_policy = "none")
)

.bech32_polymod <- function(values) {
  gen <- c(0x3b6a57b2L, 0x26508e6dL, 0x1ea119faL, 0x3d4233ddL, 0x2a1462b3L)
  chk <- 1L
  for (v in values) {
    b <- bitwShiftR(chk, 25L)
    chk <- bitwXor(bitwShiftL(bitwAnd(chk, 0x1ffffffL), 5L), as.integer(v))
    for (i in 0:4) {
      if (bitwAnd(bitwShiftR(b, i), 1L) != 0L) {
        chk <- bitwXor(chk, gen[i + 1L])
      }
    }
  }
  chk
}

.bech32_hrp_expand <- function(hrp) {
  chars <- utf8ToInt(hrp)
  c(bitwShiftR(chars, 5L), 0L, bitwAnd(chars, 31L))
}

#' Verify Bech32 or Bech32m Checksum
#'
#' Validates the BIP-173 (Bech32) or BIP-350 (Bech32m) polymod checksum of an
#' address string without external dependencies.
#'
#' @param address Character scalar containing the candidate Bech32/Bech32m string.
#' @return A list with logical \code{valid}, character \code{hrp}, and
#'   character \code{encoding} (\code{"bech32"}, \code{"bech32m"}, or \code{NA_character_}).
#' @export
#' @examples
#' verify_bech32_checksum("bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4")
verify_bech32_checksum <- function(address) {
  if (!is.character(address) || length(address) != 1L || is.na(address)) {
    return(list(valid = FALSE, hrp = NA_character_, encoding = NA_character_))
  }
  if (nchar(address) < 8L || nchar(address) > 108L) {
    return(list(valid = FALSE, hrp = NA_character_, encoding = NA_character_))
  }
  has_lower <- grepl("[a-z]", address)
  has_upper <- grepl("[A-Z]", address)
  if (has_lower && has_upper) {
    return(list(valid = FALSE, hrp = NA_character_, encoding = NA_character_))
  }
  lower <- tolower(address)
  pos <- regexpr("1[^1]*$", lower)
  if (pos < 2L) {
    return(list(valid = FALSE, hrp = NA_character_, encoding = NA_character_))
  }
  hrp <- substr(lower, 1L, pos - 1L)
  data_part <- substr(lower, pos + 1L, nchar(lower))
  if (nchar(data_part) < 6L) {
    return(list(valid = FALSE, hrp = NA_character_, encoding = NA_character_))
  }
  data_chars <- strsplit(data_part, "", fixed = TRUE)[[1L]]
  data_vals <- integer(length(data_chars))
  for (i in seq_along(data_chars)) {
    idx <- regexpr(data_chars[i], .BECH32_CHARSET, fixed = TRUE)
    if (idx < 1L) {
      return(list(valid = FALSE, hrp = NA_character_, encoding = NA_character_))
    }
    data_vals[i] <- as.integer(idx - 1L)
  }
  pm <- .bech32_polymod(c(.bech32_hrp_expand(hrp), data_vals))
  if (pm == 1L) {
    return(list(valid = TRUE, hrp = hrp, encoding = "bech32"))
  }
  if (pm == 0x2bc830a3L) {
    return(list(valid = TRUE, hrp = hrp, encoding = "bech32m"))
  }
  list(valid = FALSE, hrp = hrp, encoding = NA_character_)
}

#' List Supported Blockchain Networks
#'
#' Returns the vector of normalized chain identifiers supported by
#' \code{\link{inspect_address}} and \code{\link{is_valid_address}}.
#'
#' @return Character vector of supported chain names.
#' @export
#' @examples
#' list_supported_chains()
list_supported_chains <- function() {
  names(.CHAIN_SPECS)
}

.validate_memo <- function(memo, policy) {
  if (is.null(memo) || length(memo) == 0L || is.na(memo) || !nzchar(memo)) {
    return(list(valid = TRUE, reason = NA_character_))
  }
  if (policy == "none") {
    return(list(valid = FALSE, reason = "Chain does not support memo or destination tag"))
  }
  if (policy == "optional_numeric" && !grepl("^[0-9]{1,10}$", memo)) {
    return(list(valid = FALSE, reason = "Destination tag must be numeric (0-4294967295)"))
  }
  list(valid = TRUE, reason = NA_character_)
}

#' Inspect a Cryptocurrency Address and Optional Memo
#'
#' Performs deterministic format, checksum (for Bech32/Bech32m chains), and memo
#' policy validation for a given blockchain network.
#'
#' @param chain Character scalar naming the blockchain (see \code{\link{list_supported_chains}}).
#' @param address Character scalar containing the wallet address.
#' @param memo Optional character scalar containing a memo or destination tag.
#' @return A list with fields \code{valid}, \code{chain}, \code{address_type},
#'   \code{memo_policy}, and \code{reason}.
#' @export
#' @examples
#' inspect_address("ethereum", "0x742d35Cc6634C0532925a3b844Bc454e4438f44e")
#' inspect_address("bitcoin", "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4")
inspect_address <- function(chain, address, memo = NULL) {
  if (!is.character(chain) || length(chain) != 1L || is.na(chain)) {
    return(list(valid = FALSE, chain = NA_character_, address_type = NA_character_,
                memo_policy = NA_character_, reason = "Invalid chain argument"))
  }
  key <- tolower(trimws(chain))
  spec <- .CHAIN_SPECS[[key]]
  if (is.null(spec)) {
    return(list(valid = FALSE, chain = key, address_type = NA_character_,
                memo_policy = NA_character_, reason = "Unsupported chain"))
  }
  if (!is.character(address) || length(address) != 1L || is.na(address) || !nzchar(trimws(address))) {
    return(list(valid = FALSE, chain = key, address_type = NA_character_,
                memo_policy = spec$memo_policy, reason = "Empty or invalid address"))
  }
  addr <- trimws(address)
  addr_type <- NA_character_
  ok <- FALSE
  fam <- spec$family

  if (fam == "evm") {
    ok <- grepl("^0x[0-9a-fA-F]{40}$", addr)
    if (ok) addr_type <- "evm_hex"
  } else if (fam == "utxo_btc") {
    if (grepl("^(bc1|tb1)", tolower(addr))) {
      b <- verify_bech32_checksum(addr)
      ok <- b$valid && (b$hrp %in% c("bc", "tb"))
      if (ok) addr_type <- b$encoding
    } else {
      ok <- grepl("^[13][1-9A-HJ-NP-Za-km-z]{25,34}$", addr)
      if (ok) addr_type <- "base58"
    }
  } else if (fam == "utxo_ltc") {
    if (grepl("^ltc1", tolower(addr))) {
      b <- verify_bech32_checksum(addr)
      ok <- b$valid && identical(b$hrp, "ltc")
      if (ok) addr_type <- b$encoding
    } else {
      ok <- grepl("^[LM3][1-9A-HJ-NP-Za-km-z]{25,34}$", addr)
      if (ok) addr_type <- "base58"
    }
  } else if (fam == "utxo_doge") {
    ok <- grepl("^[DA9][1-9A-HJ-NP-Za-km-z]{25,34}$", addr)
    if (ok) addr_type <- "base58"
  } else if (fam == "bch") {
    ok <- grepl("^(bitcoincash:)?[qp][0-9a-z]{41}$", tolower(addr)) ||
      grepl("^[13][1-9A-HJ-NP-Za-km-z]{25,34}$", addr)
    if (ok) addr_type <- "cashaddr_or_legacy"
  } else if (fam == "base58_32_44") {
    ok <- grepl("^[1-9A-HJ-NP-Za-km-z]{32,44}$", addr)
    if (ok) addr_type <- "base58"
  } else if (fam == "tron") {
    ok <- grepl("^T[1-9A-HJ-NP-Za-km-z]{33}$", addr)
    if (ok) addr_type <- "base58check"
  } else if (fam == "hex64_0x") {
    ok <- grepl("^0x[0-9a-fA-F]{64}$", addr)
    if (ok) addr_type <- "hex64"
  } else if (fam == "ton") {
    ok <- grepl("^(EQ|UQ|kQ|0Q)[A-Za-z0-9_-]{46}$", addr) ||
      grepl("^-?[0-9]+:[0-9a-fA-F]{64}$", addr)
    if (ok) addr_type <- "ton_user_or_raw"
  } else if (fam == "xrp") {
    ok <- grepl("^r[1-9A-HJ-NP-Za-km-z]{24,34}$", addr) ||
      grepl("^[XT][1-9A-HJ-NP-Za-km-z]{46}$", addr)
    if (ok) addr_type <- "xrp_classic_or_x"
  } else if (fam == "stellar") {
    ok <- grepl("^[GM][A-Z2-7]{55}$", addr)
    if (ok) addr_type <- "strkey_base32"
  } else if (fam == "bech32_cosmos") {
    b <- verify_bech32_checksum(addr)
    ok <- b$valid && identical(b$hrp, spec$hrp)
    if (ok) addr_type <- b$encoding
  } else if (fam == "near") {
    ok <- grepl("^[0-9a-f]{64}$", addr) ||
      (nchar(addr) >= 2L && nchar(addr) <= 64L &&
       grepl("^([a-z0-9_-]+\\.)*[a-z0-9_-]+\\.(near|tg)$", addr))
    if (ok) addr_type <- "near_account"
  } else if (fam == "ss58") {
    ok <- grepl("^[1-9A-HJ-NP-Za-km-z]{46,48}$", addr)
    if (ok) addr_type <- "ss58"
  } else if (fam == "cardano") {
    b <- verify_bech32_checksum(addr)
    ok <- b$valid && (b$hrp %in% c("addr", "addr_test"))
    if (ok) addr_type <- b$encoding
  } else if (fam == "algorand") {
    ok <- grepl("^[A-Z2-7]{58}$", addr)
    if (ok) addr_type <- "algorand_base32"
  } else if (fam == "hedera") {
    ok <- grepl("^0\\.0\\.[1-9][0-9]*$", addr)
    if (ok) addr_type <- "hedera_entity_id"
  } else if (fam == "filecoin") {
    ok <- grepl("^f[0-4][a-z0-9]{1,84}$", addr)
    if (ok) addr_type <- "filecoin_f"
  }

  if (!ok) {
    return(list(valid = FALSE, chain = key, address_type = NA_character_,
                memo_policy = spec$memo_policy, reason = "Address format or checksum mismatch"))
  }

  m <- .validate_memo(memo, spec$memo_policy)
  if (!m$valid) {
    return(list(valid = FALSE, chain = key, address_type = addr_type,
                memo_policy = spec$memo_policy, reason = m$reason))
  }

  list(valid = TRUE, chain = key, address_type = addr_type,
       memo_policy = spec$memo_policy, reason = NA_character_)
}

#' Check Whether a Cryptocurrency Address Is Valid
#'
#' Convenience wrapper around \code{\link{inspect_address}} returning a single
#' logical scalar.
#'
#' @param chain Character scalar naming the blockchain.
#' @param address Character scalar containing the wallet address.
#' @param memo Optional character scalar containing a memo or destination tag.
#' @return Logical scalar (\code{TRUE} or \code{FALSE}).
#' @export
#' @examples
#' is_valid_address("solana", "11111111111111111111111111111111")
is_valid_address <- function(chain, address, memo = NULL) {
  isTRUE(inspect_address(chain, address, memo)$valid)
}
