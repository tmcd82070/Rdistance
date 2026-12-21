#' @title Perform bootstrap iterations 
#' 
#' @description
#' Performs bootstrap resampling iterations, either in parallel across 
#' CPU cores or in serial on a single core. 
#' 
#' @inheritParams dE.single
#' 
#' @inheritParams abundEstim
#' 
#' @inheritParams oneBsIter
#' 
#' @param parallel Logical scalar. TRUE if we are running iterations 
#' in parallel across CPU cores.  Number of cores specified in `cores`.
#' 
#' @param cores Integer scalar.  The number of CPU cores to use during 
#' parallel operations, if requested.  Ignored if `parallel == FALSE`.
#' 
#' @return A data frame containing density, abundance,  
#' and other relevant statistics for every bootstrap iteration.
#' Number of rows is `R`.  If the model from one iteration failed 
#' for any reason (e.g., non-convergence), the entire row except the ID column
#' is missing.
#' 
#' @seealso [abundEstim()]; [oneBsIter()]
#' 
#' @export
bootstrap <- function(
                      object
                    , area 
                    , propUnitSurveyed 
                    , R 
                    , plot.bs 
                    , plotCovValues
                    , showProgress 
                    , parallel
                    , cores
                    ){
  
  if( object$convergence != 0 ){
    # No sense setting up a cluster for non-convergent model
    parallel <- FALSE
  }
  
  if( parallel ){
    showProgress <- FALSE # no output in parallel mode.
    plot.bs <- FALSE
    verbo <- options("Rdistance_verbosity" = -1)
  } else {
    verbo <- getOption("Rdistance_verbosity")
    verbo <- options(Rdistance_verbosity = verbo - 0.5)
  }
  
  nDigits <- ceiling(log10(R + 0.1))
  id <- 1:R
  bsData <-  data.frame(
    id = paste0("Bootstrap_",
                formatC(id
                        , format = "f"
                        , digits = 0
                        , width = nDigits
                        , flag = "0"))
  ) |> 
    dplyr::group_by(id) 
  
  # set up progress bar if called for
  if(showProgress){
    pb <- progress::progress_bar$new(
      format = paste0(R, " Bootstraps: [:bar] ETA: :eta")
      , total = R
      , clear = FALSE
    )
  } else {
    pb <- list(tick = function(){})
  }

  # start a timer
  strtTime <- Sys.time()  
  
  # Create cluster if called for
  if( parallel ){
    cat(paste0("Creating CPU cluster with "
               , colorize(cores)
               , " cores..."))
    
    cl <- multidplyr::new_cluster(cores)  
    bsData <- bsData |> 
      multidplyr::partition(cl)
    
    cat("done.\n")
    
    cat("Copying data to cores...")
    multidplyr::cluster_library(cl, "Rdistance")
    multidplyr::cluster_copy(cl, "object")
    multidplyr::cluster_copy(cl, "area")
    multidplyr::cluster_copy(cl, "propUnitSurveyed")
    multidplyr::cluster_copy(cl, "pb") # known NULL b/c showprogress known F
    multidplyr::cluster_copy(cl, "plot.bs")  # known F
    cat("done.\n")
    
    if(!is.null(object$runTime)){
      fudgeFactor <- 0.943 + 0.099*cores  # could be quadratic
      estTime <- object$runTime * R * fudgeFactor / cores
      cat(paste0(colorize(R), 
                 " bootstrap iterations estimated run time ~",
                 colorize(format(round(estTime, 3))), 
                 ". Standby..."))
    } else {
      cat(paste0(R, " bootstrap iterations initiated. Standby..."))
    }
    strtTime <- Sys.time()
  } 
  
  # --- Check we have a RdistDf inside object ----
  if(!is.RdistDf(object$data)){
    stop(paste("Input 'object$data' must be an RdistDf."
             , "Check that 'object' is a valid Rdistance fitted"
             ,"distance function."))
  }
  
  # --- Apply estimation to each ID group ----
  if (object$convergence == 0){
    B <- bsData |> 
      dplyr::summarise(
        oneBsIter(  object = object
                  , area = area
                  , propUnitSurveyed = propUnitSurveyed
                  , pb = pb
                  , plot.bs = plot.bs
                  , plotCovValues = plotCovValues
                  , warn = FALSE
                  , asymptoticSE = FALSE
        )
      )
  } else {
    # if we are here, the original model did not converge
    # Not reporting SE estimates is safest result, even though some bootstraps
    # might converge if we ran them.
    warning("Original model did not converge. No bootstraping occurred. ")
    Coefs <- data.frame(matrix(stats::coef(object), nrow = 1))
    names(Coefs) <- names(stats::coef(object))
    NAUnit <- setUnits(NA_real_, object$outputUnits)
    NAOverOne <- 1 / NAUnit^2  # to get 1/m^2 units
    eff <- Rdistance::effort(object) 
    totSurveyedUnits <- sum(eff, na.rm = TRUE) # na.rm CRITICAL here: remove transects with NA length
    B <- tibble::tibble(
      id = "Bootstrap_NotRun"
      , Coefs
      , density = NAOverOne
      , abundance = NA_real_
      , nGroups = NA_real_
      , nSeen = NA_real_
      , avgGroupSize = NA_real_
      , area = area
      , surveyedUnits = totSurveyedUnits
      , propUnitSurveyed = propUnitSurveyed
      , w = object$w.hi - object$w.lo
      , avgEffDistance = NAUnit
    )
  }
  
  if( parallel ){
    B <- B |> 
      dplyr::collect()
  }

  # compute run time    
  runTime <- as.numeric(difftime(Sys.time(), strtTime, units = "s"))
  runTime <- setUnits(runTime, "seconds")
  if(runTime > setUnits(1, "minutes")){
    runTime <- setUnits(runTime, "minutes")
  }
  if(runTime > setUnits(1, "hour")){
    runTime <- setUnits(runTime, "hours")
  }
  cat(paste0("Actual run time: ", colorize(format(round(runTime,3))), "\n"))

  
  if(showProgress){
    pb$terminate()
  }
  options(verbo)

  B
  
}
