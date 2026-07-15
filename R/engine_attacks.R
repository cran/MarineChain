#' Inject Malicious Attacks into Maritime Telemetry Streams
#'
#' @param clean_packet A list containing data, signature, and metadata from a vessel
#' @param attack_type Character. One of "None", "Replay", "Modification", "Impersonation"
#' @return A modified packet structure representing an intercepted/compromised transmission
#' @export
inject_attack <- function(clean_packet, attack_type) {

  # Deep copy the packet to avoid unintended reference tampering
  malicious_packet <- clean_packet
  malicious_packet$attack_injected <- attack_type
  malicious_packet$verification_status <- "Secure" # Baseline default

  switch(attack_type,
         "None" = {
           # Leave packet untouched
           return(malicious_packet)
         },

         "Replay" = {
           # Simulate an old captured session token/timestamp by altering the time metric
           # without matching the original signature validation window
           malicious_packet$timestamp <- format(Sys.time() - 3600, "%H:%M:%S") # 1 hour ago
           malicious_packet$verification_status <- "Compromised (Replay Detected)"
         },

         "Modification" = {
           # Alter the underlying environment payload data mid-transit
           # In a real scenario, this breaks data integrity
           malicious_packet$data_payload <- "CORRUPTED_MARITIME_DATA: latitude = 0.00, fuel = 0%"

           # Crucially, we do NOT update the ECDSA digital signature.
           # When the Control Station hashes this new payload, it won't match the original signature.
           malicious_packet$verification_status <- "Compromised (Integrity Breach / Signature Failure)"
         },

         "Impersonation" = {
           # The attacker attempts to forge an identity by using an unauthorized sender ID
           malicious_packet$vessel_id <- "Malicious_Rogue_Vessel_X"
           # Give it a completely garbage signature vector
           malicious_packet$ecdsa_signature <- "FAKED_ECDSA_HASH_STRING_999"
           malicious_packet$verification_status <- "Compromised (Authentication Failure)"
         }
  )

  return(malicious_packet)
}
