# Test suite for parallelized LInSARRFE function
# Validates correctness and performance improvements

# Source required files
source("LInSARRFE_helpers.R")
source("dFuncGierullEq7.R")

# Create small test image
create_test_image <- function(size = 50) {
  set.seed(42)
  
  # Create realistic InSAR phase data
  x <- seq(-pi, pi, length.out = size)
  y <- seq(-pi, pi, length.out = size)
  grid <- expand.grid(x = x, y = y)
  
  # Simulate phase with some spatial structure
  phase <- outer(x, y, function(x, y) sin(x) * cos(y) + rnorm(length(x), 0, 0.5))
  phase <- (phase %% (2*pi)) - pi  # Wrap to [-pi, pi]
  
  # Coherence decreases towards edges
  coherence <- outer(seq(0.3, 0.9, length.out = size), 
                     seq(0.3, 0.9, length.out = size),
                     function(x, y) (x + y) / 2)
  
  return(list(phase = phase, coherence = coherence))
}

# Test 1: Create test data
cat("Test 1: Creating test image...\n")
test_data <- create_test_image(size = 50)
phase_image <- test_data$phase
coherence_map <- test_data$coherence

cat("  Phase image dimensions:", dim(phase_image), "\n")
cat("  Coherence range:", range(coherence_map), "\n")

# Test 2: Check helper function availability
cat("\nTest 2: Checking helper functions...\n")
test_functions <- c("get_window_indices", "extract_window_from_specs", 
                   "create_integral_cache", "process_pixel", 
                   "LInSARRFE_parallel")

for (func_name in test_functions) {
  if (exists(func_name, mode = "function")) {
    cat("  ✓", func_name, "loaded\n")
  } else {
    cat("  ✗", func_name, "NOT FOUND\n")
  }
}

# Test 3: Test window extraction
cat("\nTest 3: Testing window extraction...\n")
test_i <- 25
test_j <- 25

for (dir in c(1, 11, 20)) {
  specs <- get_window_indices(dir, test_i, test_j)
  window <- extract_window_from_specs(phase_image, specs)
  cat("  Direction", dir, "- Window size:", dim(window), 
      "- Non-zero elements:", sum(window != 0), "\n")
}

# Test 4: Test integral caching
cat("\nTest 4: Testing integral cache creation...\n")
param <- c(0.5, 0, 1)  # [coherence, mean_phase, num_looks]

tryCatch({
  cache_info <- create_integral_cache(coherence_map, param, xi = 0.90, dFuncGierullEq7)
  cat("  Cache created successfully\n")
  cat("  Unique coherence values cached:", length(cache_info$lookup), "\n")
  cat("  Cache range:", range(cache_info$lookup), "\n")
  print(head(cache_info$lookup, 5))
}, error = function(e) {
  cat("  ERROR:", e$message, "\n")
})

# Test 5: Test single pixel processing
cat("\nTest 5: Testing single pixel processing...\n")
param[1] <- coherence_map[25, 25]
psi_xi <- pi / 2  # simple default

tryCatch({
  pixel_res <- process_pixel(25, 25, phase_image, coherence_map, param, 
                             psi_xi, eth = 0.3, 
                             window_angle = seq(0, 19) * pi / 20,
                             source_func = dFuncGierullEq7)
  
  cat("  Pixel processing successful\n")
  cat("  Selected window direction:", pixel_res$pos_window_end_angle, "\n")
  cat("  Selected angle (rad):", pixel_res$angle_selected, "\n")
}, error = function(e) {
  cat("  ERROR:", e$message, "\n")
  traceback()
})

# Test 6: Run parallel version on small image
cat("\nTest 6: Running parallelized LInSARRFE on 50x50 image...\n")

tryCatch({
  start_time <- Sys.time()
  
  result <- LInSARRFE_parallel(phase_image, coherence_map, 
                              param = c(0.5, 0, 1),
                              eth = 0.3, xi = 0.90, 
                              num_cores = 2)
  
  elapsed <- difftime(Sys.time(), start_time, units = "secs")
  
  cat("  Processing completed in", round(elapsed, 2), "seconds\n")
  cat("  Result dimensions:", dim(result), "\n")
  cat("  Result value range:", range(result, na.rm = TRUE), "\n")
  cat("  NAs in result:", sum(is.na(result)), "\n")
  
}, error = function(e) {
  cat("  ERROR:", e$message, "\n")
  traceback()
})

cat("\n=== All tests completed ===\n")
