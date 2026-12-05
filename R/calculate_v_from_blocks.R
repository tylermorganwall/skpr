#'@title Calculate V from Blocks
#'
#'@description Calculates the V matrix from the block structure
#'@param nrow_design The number of runs in the design
#'@param blockgroups List indicating the size of each block for each layer
#'@param blockstructure Matrix indicating the block structure from the rownames
#'@return Variance-Covariance Matrix
#'@keywords internal
calculate_v_from_blocks = function(
  nrow_design,
  blockgroups,
  blockstructure,
  varianceratios
) {
  V = diag(nrow_design)
  for (i in seq_len(length(blockgroups) - 1L)) {
    block_rows = blockstructure[, i]
    for (block_name in names(blockgroups[[i]])) {
      in_block = which(block_rows == block_name)
      V[in_block, in_block] = V[in_block, in_block, drop = FALSE] +
        varianceratios[i]
    }
  }
  return(V)
}
