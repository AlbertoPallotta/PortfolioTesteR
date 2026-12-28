.pt_seed <- function(seed) {
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 0 || seed != floor(seed) || seed >= .Machine$integer.max)
    stop("seed must be an integer from 0 to 2147483646.")
  as.integer(seed)
}

.pt_offset_seed <- function(seed, offset) {
  as.integer((as.double(seed) + offset) %% .Machine$integer.max)
}

.pt_rng_restore <- function() {
  previous <- get0(".Random.seed", envir=.GlobalEnv, inherits=FALSE)
  force(previous)
  function() {
    if (!is.null(previous)) assign(".Random.seed", previous, envir=.GlobalEnv)
    else if (exists(".Random.seed", envir=.GlobalEnv, inherits=FALSE))
      rm(".Random.seed", envir=.GlobalEnv)
  }
}

.pt_grid_pool <- function(size) {
  pool <- parallel::makePSOCKcluster(size)
  ready <- FALSE
  on.exit(if (!ready) parallel::stopCluster(pool))
  # Bootstrap in base R so a worker finds even an isolated library before
  # it tries to deserialize a function from this package's namespace.
  init <- function(paths, version) {
    .libPaths(paths)
    library("PortfolioTesteR",character.only=TRUE)
    if (!identical(as.character(getNamespaceVersion("PortfolioTesteR")),version))
      stop("The worker and calling session have different PortfolioTesteR versions.")
    data.table::setDTthreads(1L)
    TRUE
  }
  environment(init) <- baseenv()
  parallel::clusterCall(pool,init,.libPaths(),as.character(getNamespaceVersion("PortfolioTesteR")))
  ready <- TRUE
  pool
}

.pt_grid_row <- function(i, job) {
  params <- utils::modifyList(as.list(job$grid[i,,drop=FALSE]),job$fixed)
  if (!is.null(job$seed)) {
    restore_rng <- .pt_rng_restore()
    on.exit(restore_rng())
    set.seed(.pt_offset_seed(job$seed,i-1L))
  }
  if (job$verbose) cat("Testing",i,"of",nrow(job$grid),"\n")
  tryCatch({
    weights <- do.call(job$builder,c(list(job$prices,params),job$builder_args))
    if (is.null(weights) || !nrow(weights))
      return(list(params=params,score=NA_real_,backtest=NULL))
    weights <- .pt_validate_weights(job$prices,weights,
                                    context=sprintf("grid[%d]",i), allow_sparse=TRUE)
    args <- list(prices=job$prices,weights=weights,initial_capital=100000,
                 name=paste0(job$name_prefix,"_",i),verbose=FALSE)
    if (job$light_mode && job$rb_has_track) args$track_transactions <- FALSE
    bt <- do.call(run_backtest,args)
    score <- job$metric(bt)
    if (length(score)!=1L || (!is.numeric(score) && !identical(score,NA)))
      stop("A metric must return one numeric score.")
    list(params=params, score=as.numeric(score), backtest=bt)
  },error=function(e) {
    if (job$verbose) cat("Grid row",i,"failed:",conditionMessage(e),"\n")
    list(params=params,score=NA_real_,error=conditionMessage(e))
  })
}
