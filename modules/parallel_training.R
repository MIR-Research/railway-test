# parallel_training.R
#
# Lets caret::train() run its cross-validation fits on several CPU cores.
# caret parallelises automatically through foreach once a parallel backend is
# registered; this file creates a pool of worker R processes at app startup
# and registers it. The registration is global, so it applies to every
# train() call in the app (Customized Model and Build Your Own Model).
#
# Design choices:
# - Workers are fresh R processes (PSOCK), not forks of the app. Forking a
#   process that has TensorFlow loaded (after any CNN use) can hang.
# - Each pool has TRAINING_WORKERS workers (default 2), so one training job
#   uses 2 cores. More CPUs on Railway let more jobs run at once instead
#   (see background_tasks.R). The count is capped by
#   parallelly::availableCores(), which respects the container's CPU limit
#   (parallel::detectCores() can report the host's cores on Railway).
# - Each worker's BLAS is limited to 1 thread so N workers use N cores
#   instead of each also spawning a thread per core.

training_cluster <- NULL
training_worker_pids <- integer(0)   # process ids of the workers, so a cancelled job can stop them

training_worker_count <- function() {
  n <- suppressWarnings(as.integer(Sys.getenv("TRAINING_WORKERS", "2")))
  if (is.na(n) || n < 1) n <- 2L
  max(1L, min(n, parallelly::availableCores()))
}

start_training_cluster <- function() {
  n <- training_worker_count()
  if (n < 2) {
    foreach::registerDoSEQ()   # only one core available: train sequentially
    message("Parallel training: 1 core available, training sequentially")
    return(invisible(NULL))
  }
  cl <- parallelly::makeClusterPSOCK(
    n,
    rscript_envs = c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1"),
    verbose = FALSE
  )
  doParallel::registerDoParallel(cl)
  training_cluster <<- cl
  training_worker_pids <<- tryCatch(unlist(parallel::clusterEvalQ(cl, Sys.getpid())),
                                    error = function(e) integer(0))
  message("Parallel training: ", n, " worker processes started")
  invisible(cl)
}

# Runs one training job in a training slot so it can be cancelled when its
# user leaves (cancel_training_job() in background_tasks.R):
# - the slot's process id is written to `pidfile` while the job runs, so the
#   app knows which process to interrupt
# - on an interrupt the job stops, and the slot's workers (which are still
#   busy with their part of the job) are killed and replaced with fresh ones,
#   so the slot is ready for the next job straight away
# Tested on R model fits (caret + workers) and on Keras CNN fits.
run_cancellable_job <- function(f, args, pidfile) {
  writeLines(as.character(Sys.getpid()), pidfile)
  on.exit(unlink(pidfile), add = TRUE)
  tryCatch(do.call(f, args), interrupt = function(e) {
    message("Training job cancelled (its user left); restarting this slot's workers")
    if (!is.null(training_cluster)) {
      tools::pskill(training_worker_pids, tools::SIGKILL)
      try(parallel::stopCluster(training_cluster), silent = TRUE)
      training_cluster <<- NULL
      training_worker_pids <<- integer(0)
      tryCatch(start_training_cluster(), error = function(e) {
        message("Parallel training unavailable, training sequentially | ", conditionMessage(e))
        foreach::registerDoSEQ()
      })
    }
    gc()
    list(ok = FALSE, cancelled = TRUE, error = "Training was cancelled")
  })
}

# Call right before a training job. Takes milliseconds when the workers are
# healthy; if any worker has died, the pool is rebuilt so training still runs.
ensure_training_cluster <- function() {
  if (is.null(training_cluster)) return(invisible(NULL))   # sequential mode
  alive <- tryCatch({
    parallel::clusterEvalQ(training_cluster, TRUE)
    TRUE
  }, error = function(e) FALSE)
  if (!alive) {
    message("Parallel training: a worker stopped responding, restarting the pool")
    try(parallel::stopCluster(training_cluster), silent = TRUE)
    training_cluster <<- NULL
    start_training_cluster()
  }
  invisible(NULL)
}

# Start the pool when the app loads. If that fails for any reason, fall back
# to sequential training rather than stopping the app from starting.
tryCatch(
  start_training_cluster(),
  error = function(e) {
    message("Parallel training unavailable, training sequentially | ", conditionMessage(e))
    foreach::registerDoSEQ()
  }
)
