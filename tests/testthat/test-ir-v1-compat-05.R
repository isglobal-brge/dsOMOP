# All cases in this shard retain a fresh handle and SQLite connection.
# The shared replay helper contains the unchanged historical-result assertions.
local({
  source(testthat::test_path("fixtures", "ir-v1-compat-replay.R"), local = TRUE)
  .compat_replay(5L)
})
