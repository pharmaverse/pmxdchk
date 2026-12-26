# Run with Rscript from the repository root after installing both packages.
# There is deliberately no network mode in this CI entry point.
result <- pmxdchk.ai::benchmark_assistant(documents = TRUE)
scores <- result$cases
print(scores[, 1:10], row.names = FALSE)
stopifnot(
  identical(result$provider, "mock"),
  result$quiet_control,
  nrow(scores) == 11L,
  all(scores$expected_target, scores$valid_reply, scores$cited),
  all(scores$query_topic, scores$marker_absent, !scores$certainty_warning),
  result$run_summary$expected_present, result$run_summary$valid_reply,
  result$document$abstained, result$document$matched == 2L,
  result$document$precision == 1, result$document$recall == 1
)
message("Synthetic regression passed. No model quality was measured.")
