#' Simulate Cryptographic Processing Overhead
#'
#' @param data_size_kb Numeric. Size of the sensor telemetry data in Kilobytes.
#' @param operation Character. The step to simulate ("encrypt", "sign", "verify", "decrypt").
#' @return A list containing processing time (ms) and output data size (kb).
#' @export
simulate_crypto_ops <- function(data_size_kb, operation) {
  # Empirical baseline delays in milliseconds (adjustable for specific hardware targets)
  base_ecies_enc <- 1.2
  base_ecies_dec <- 1.8
  base_ecdsa_sign <- 0.8
  base_ecdsa_ver  <- 1.5
  base_sha256_per_kb <- 0.05

  # Structural overhead additions (e.g., signatures/hashes append fixed byte sizes)
  sha256_overhead_kb <- 0.032  # 256 bits
  ecdsa_overhead_kb  <- 0.064  # ~512 bits signature
  ecies_overhead_kb  <- 0.065  # ECIES public key wrapper overhead

  result <- list(time_ms = 0, size_kb = data_size_kb)

  switch(operation,
         "encrypt" = {
           # ECIES encryption + SHA256 hashing
           result$time_ms <- base_ecies_enc + (data_size_kb * base_sha256_per_kb)
           result$size_kb <- data_size_kb + ecies_overhead_kb + sha256_overhead_kb
         },
         "sign" = {
           # ECDSA Digital Signature generation
           result$time_ms <- base_ecdsa_sign
           result$size_kb <- data_size_kb + ecdsa_overhead_kb
         },
         "verify" = {
           # Signature and integrity checking
           result$time_ms <- base_ecdsa_ver + (data_size_kb * base_sha256_per_kb)
           result$size_kb <- data_size_kb
         },
         "decrypt" = {
           # ECIES decryption
           result$time_ms <- base_ecies_dec
           result$size_kb <- max(0.1, data_size_kb - ecies_overhead_kb - sha256_overhead_kb)
         }
  )

  # Add slight stochastic noise to simulate CPU scheduling variance
  result$time_ms <- max(0.01, result$time_ms + stats::rnorm(1, mean = 0, sd = result$time_ms * 0.1))
  return(result)
}
