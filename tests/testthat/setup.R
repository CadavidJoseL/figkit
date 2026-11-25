# Never write a disk cache during tests; keep the memory cache.
withr::local_options(figkit.cache = FALSE, .local_envir = teardown_env())
