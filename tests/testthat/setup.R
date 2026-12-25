# Parallel workers load the *installed* errorlocate, so tests of the source should run sequentially
# unless a test explicitly asks for something else.
withr::local_options(errorlocate.ncpus = 1, .local_envir = teardown_env())
