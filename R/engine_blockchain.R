#' Simulate PoAH Blockchain Block Generation
#'
#' @param dynamic_ledger A list representing the current blockchain ledger
#' @param incoming_txs A list of verified vessel data payloads to combine into a block
#' @return An updated ledger list containing the new block
#' @export
simulate_poah_block <- function(dynamic_ledger, incoming_txs) {

  # If ledger is empty, initialize with a Genesis Block
  if (length(dynamic_ledger) == 0) {
    genesis_block <- list(
      block_height = 0,
      prev_hash = "0000000000000000000000000000000000000000000000000000000000000000",
      timestamp = Sys.time(),
      tx_count = 0,
      merkle_root = "0",
      poah_validator = "System_Genesis"
    )
    dynamic_ledger[[1]] <- genesis_block
  }

  current_height <- length(dynamic_ledger)
  prev_block <- dynamic_ledger[[current_height]]

  # Serialize previous block to generate its hash string
  prev_block_hash <- digest::digest(prev_block, algo = "sha256")

  # PoAH evaluation overhead simulation:
  # Validating trust/MAC metadata for each transaction takes nominal CPU time
  validator_check_time_ms <- length(incoming_txs) * 0.15

  # Calculate simple mock Merkle root of the transactions
  merkle_root <- digest::digest(incoming_txs, algo = "sha256")

  # Create the new authenticated block
  new_block <- list(
    block_height = current_height,
    prev_hash = prev_block_hash,
    timestamp = Sys.time(),
    tx_count = length(incoming_txs),
    merkle_root = merkle_root,
    poah_validator = "Control_Station_Alpha",
    poah_verification_overhead_ms = validator_check_time_ms
  )

  dynamic_ledger[[current_height + 1]] <- new_block
  return(dynamic_ledger)
}
