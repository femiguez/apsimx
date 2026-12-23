#'
#' It is possible to provide a list of soil profiles for replacement in the simulations. In this
#' case, the parameter path can be simply \sQuote{soil.profile} or \sQuote{soil_profile} if there
#' is one single simulation. It can also be the path to \sQuote{Soil}. In this case, the path should
#' be something such as \sQuote{Simulations.SimulationName.Soil}. \sQuote{SimulationName} should
#' be replaced with the appropriate string.
#'
#' In the grid, the column with name \sQuote{soil.profile} should contain integers that will be used to
#' pick from the list of provided soil profiles. In this case it is possible to re-use them.
#' For example, the values could be 1, 2, 3, etc. to select the corresponding soil profiles from
#' the \sQuote{soil.profiles} list.
#'
#' If the \sQuote{cores} argument is greater than 1, then the package \CRANpkg{future} is required.
#' It will first search for a future plan under options and if nothing is found it will chose an OS-appropriate plan
#' (\sQuote{multisession}) and it uses the chosen number of cores for execution. Errors, messages and warnings are normally 
#' suppressed during parallel execution, so it is important to ensure that the simulations are constructed properly.
#' In testing, cloud services (Box, Dropbox, etc.) do not work well as they seem to interfere with the syncing
#' of apsim database files. It is suggested that they are turned off when running simulations.
#' 
#' In version 2.8.0 and earlier the original file was changed after it was edited by the function.
#' In newer versions, the function creates a backup file and then restores it after the code is
#' executed, if there are no errors.
#'
#' Suggested reading on the topic of sensitivity analysis:
#'
#' Pianosa et al (2016). Sensitivity analysis of environmental models: A systematic review with practical workflow.
#' \doi{10.1016/j.envsoft.2016.02.008}
#'
#' Saltelli et al. . Global Sensitivity Analysis.
#'
#' @title Sensitivity Analysis for APSIM Next Generation simulation
#' @name sens_apsimx
#' @rdname sens_apsimx
#' @description It is a wrapper for running APSIM-X and evaluating different parameters values
#' @param file file name to be run (the extension .apsimx is optional)
#' @param src.dir directory containing the .apsimx file to be run (defaults to the current directory)
#' @param parm.paths absolute or relative paths of the coefficients to be evaluated.
#'             It is recommended that you use \code{\link{inspect_apsimx}} for this
#' @param convert (logical) This argument is needed if there is a need to pass a vector instead of a single value.
#' The vector can be passed as a character string (separated by spaces) and it will be converted to a
#' numeric vector. It should be either TRUE or FALSE for each parameter.
#' @param replacement TRUE or FALSE for each parameter. Indicating whether it is part of
#' the \sQuote{replacement} component. Its length should be equal to the length or \sQuote{parm.paths}.
#' @param grid grid of parameter values for the evaluation. It can be a data.frame.
#' @param soil.profiles list with soil profiles for replacement (see details.)
#' @param summary function name to use to summarize the output to be a sinlge row (default is the mean).
#' @param root root argument for \code{\link{edit_apsimx_replacement}}
#' @param verbose whether to print progress in percent and elapsed time.
#' @param cores number of cores to use for parallel evaluation
#' @param save whether to save intermediate results. By default they will be saved as a
#' \sQuote{csv} file using the name of the apsim file. This will replace \sQuote{apsimx} with \sQuote{csv}.
#' It is also possible to provide the file name here (for example: \sQuote{Some_results.csv}).
#' @param ... additional arguments.
#' @note The summary function is stored as an attribute of the data frame \sQuote{grid.sims}.
#' @return object of class \sQuote{sens_apsim}, but really just a list with results from the evaluations.
#' @export
#' @examples
#' \donttest{
#' ## See the vignette for examples
#' }
#'

sens_apsimx <- function(file, 
                        src.dir,
                        parm.paths,
                        convert,
                        replacement,
                        grid,
                        soil.profiles = NULL,
                        summary = c("mean", "max", "var", "sd", "none"),
                        root,
                        verbose = TRUE,
                        cores = 1L,
                        save = FALSE,
                        ...){

  #### beginning of sens_apsimx function ----
  if(missing(file))
    stop("file is missing with no default", call. = FALSE)
  
  if(missing(src.dir)) src.dir <- dirname(file)
  file <- basename(file)

  if(isFALSE(get("allow.path.spaces", apsimx::apsimx.options))){
    .check_apsim_name(file)
    .check_apsim_name(normalizePath(src.dir))
  }

  ### Make a backup copy of the file, since it will be modified later
  file.backup.name <- paste0(tools::file_path_sans_ext(file), "-backup.apsimx")
  file.copy(from = file.path(src.dir, file), 
            to = file.path(src.dir, file.backup.name))
  if(verbose > 1L)
    message("Created backup copy of original file")
  
  if(cores > 1L){

    if(!requireNamespace("future", quietly = TRUE)){
      warning("The 'future' package is required for this option")
      return(NULL)
    }

    if(cores > (nrow(grid) - 1))
       stop("'cores' should be an integer smaller than the number of simulations minus one", call. = FALSE)
    ### detect.cores <- parallel::detectCores()
    ### Suggestion by Henrik Bengtsson to use parallely instead of parallel (github issue #191)
    ### Also, the code below might be unnecessary (or redundant) - I will keep it for now
    detect.cores <- parallelly::availableCores()
    if(cores > detect.cores)
      stop("'cores' argument should not be higher than the number of available cores", call. = FALSE)

    ## This code was contributed by Henrik Bengtsson
    cplan <- future::plan() ## This is the current plan
    if (inherits(cplan, "sequential")) {
      oplan <- future::plan(strategy = future::multisession, workers = cores)
    } else {
      oplan <- future::plan(cplan, workers = cores) 
    }
    on.exit(future::plan(oplan), add = TRUE) 
    
  }

  ## This might offer suggestions in case there is a typo in 'file'
  file.names <- dir(path = src.dir, pattern = ".apsimx$", ignore.case = TRUE)

  if(length(file.names) == 0){
    stop("There are no .apsimx files in the specified directory to run.", call. = FALSE)
  }

  file <- match.arg(file, file.names)

  summary <- match.arg(summary)

  if(missing(convert)){
    convert <- rep(FALSE, length(parm.paths))
  }else{
    if(length(convert) != length(parm.paths))
      stop("convert should have length equal to parm.paths", call. = FALSE)
    if(!is.logical(convert))
      stop("convert should be logical", call. = FALSE)
  }

  if(missing(replacement)) replacement <- rep(FALSE, length(parm.paths))

  if(missing(grid))
    stop("grid argument is missing", call. = FALSE)

  grid <- as.data.frame(grid)

  if(ncol(grid) != length(parm.paths))
      stop("Number of columns in grid should be equal to the number of parameters", call. = FALSE)

  ## When verbose this is more compact than previous behavior
  pb <- utils::txtProgressBar(min = 1, max = nrow(grid), style = 3)

  ## Check that the name in the grid appears somewhere in the parameter path
  for(.ii in seq_along(parm.paths)){
    is.dot.present <- grepl(".", names(grid)[.ii], fixed = TRUE)
    is.soil <- grepl("soil.profile|^Soil$", names(grid)[.ii]) ## This should be of length one

    if(is.dot.present && !is.soil){
      ## The first element should match simulation names
      fspe <- strsplit(names(grid)[.ii], ".", fixed = TRUE)[[1]]
      ## First and second parameter elements
      apsimx_json <- jsonlite::read_json(file.path(src.dir, file))
      simulation.names <- sapply(apsimx_json$Children, FUN = function(x) x$Name)
      ippgn1 <- grepl(fspe[1], parm.paths[.ii], ignore.case = TRUE)
      if(!ippgn1){
        cat("Name in first elelment grid name:", fspe[1], "\n")
        cat("parameter name", parm.paths[.ii], "\n")
        warning("names in first element of grid object name do not match parameter path name")
      }
      ippgn2 <- grepl(fspe[2], parm.paths[.ii], ignore.case = TRUE)
      if(!ippgn2){
        cat("Name in second element grid names:", fspe[2], "\n")
        cat("parameter name", parm.paths[.ii], "\n")
        warning("names in second element of grid object name do not match parameter path name")
      }
    }else{
      ### If the intention is to replace soil profiles
      ### Then 'parm.path' can only be either 'soil.profile' or 'Soil'
      if(grepl("soil.profile|^Soil$", parm.paths[.ii])){
       ### Check that there is a column in grid that corresponds to soils
        isn <- grepl("soil.profile|^Soil$", names(grid)[.ii], ignore.case = TRUE)
        if(isFALSE(isn)){
          cat("Name in grid:", names(grid)[.ii], "\n")
          cat("parameter name", parm.paths[.ii], "\n")
          warning("soil.profile is in the parameter paths but not found in the grid")
        }
      }else{
        ippgn <- grepl(names(grid)[.ii], parm.paths[.ii], ignore.case = TRUE)
        if(!ippgn){
          cat("Name in grid:", names(grid)[.ii], "\n")
          cat("parameter name", parm.paths[.ii], "\n")
          warning("names in grid object do not match parameter path name")
        }
      }
    }
  }

  col.sim <- NULL
  start <- Sys.time()

  original.cores <- cores
  cores.last.round <- 0
  core.counter <- 1L
  sim.list <- vector("list", length = cores)

  for(.i in 1:dim(grid)[1]){

    ## Need to edit the parameters in the simulation file or replacement
    for(.j in seq_along(parm.paths)){
      ## Edit the specific parameters with the corresponding values
      if(convert[.j] <= 0){
        par.val <- grid[.i, .j]
      }else{
        ## Converting from character to numeric. Values need to be separated by spaces.
        par.val <- as.numeric(strsplit(grid[.i, .j], " ")[[1]])
      }

      if(replacement[.j]){
        pp0 <- strsplit(parm.paths[.j], ".", fixed = TRUE)[[1]]
        mpp <- paste0(pp0[-length(pp0)], collapse = ".")
        if(missing(root)){
          edit_apsimx_replacement(file = file,
                                  src.dir = src.dir,
                                  wrt.dir = src.dir,
                                  node.string = mpp,
                                  overwrite = TRUE,
                                  parm = pp0[length(pp0)],
                                  value = par.val,
                                  verbose = FALSE)
        }else{
          edit_apsimx_replacement(file = file,
                                  src.dir = src.dir,
                                  wrt.dir = src.dir,
                                  node.string = mpp,
                                  overwrite = TRUE,
                                  parm = pp0[length(pp0)],
                                  value = par.val,
                                  root = root,
                                  verbose = FALSE)
        }
      }else{
        ## cat("parameter path", parm.paths[.j], "\n")
        if(!grepl("soil.profile|Soil$", parm.paths[.j])){
          if(missing(root)){
            edit_apsimx(file = file,
                        src.dir = src.dir,
                        wrt.dir = src.dir,
                        node = "Other",
                        parm.path = parm.paths[.j],
                        overwrite = TRUE,
                        value = par.val,
                        verbose = FALSE)
          }else{
            edit_apsimx(file = file,
                        src.dir = src.dir,
                        wrt.dir = src.dir,
                        node = "Other",
                        parm.path = parm.paths[.j],
                        overwrite = TRUE,
                        value = par.val,
                        root = root,
                        verbose = FALSE)
          }
        }else{
         if(verbose > 1L) cat("Replacing the soil profile in simulation", .i, "\n")
         wspc <- grep("soil.profile|Soil$", names(grid)) ## Which one is the soil profile column

         if(length(wspc) == 0){
           cat("Result of wspc:", wspc, "\n")
           stop("'soil.profile' column not found in grid", call. = FALSE)
         }

         ## There can be more than one column with soils that need to be replaced
         for(.k in seq_along(wspc)){
           if(grepl("Soil$", names(grid)[wspc[.k]])){
             ## In this case there is a 'root'
             soil.node.name <- parse_root(names(grid)[wspc[.k]])
             if(soil.node.name[1] == "Simulations"){
               root <- soil.node.name[2]
             }else{
               root <- soil.node.name[1]
             }
           }
           soil.profile.index <- grid[.i, wspc[.k]]

           if(missing(root)){
             edit_apsimx_replace_soil_profile(file = file,
                                              src.dir = src.dir,
                                              wrt.dir = src.dir,
                                              soil.profile = soil.profiles[[soil.profile.index]],
                                              overwrite = TRUE,
                                              verbose = FALSE)
           }else{
             edit_apsimx_replace_soil_profile(file = file,
                                              src.dir = src.dir,
                                              wrt.dir = src.dir,
                                              soil.profile = soil.profiles[[soil.profile.index]],
                                              overwrite = TRUE,
                                              verbose = FALSE,
                                              root = root)
           }
         }
        }
      }
    }

    ## Run simulation
    ## The first simulation should not be parallelized
    if(cores == 1L || .i == 1){
      sim <- try(apsimx(file = file, src.dir = src.dir,
                        silent = TRUE, cleanup = TRUE, value = "report"),
                 silent = TRUE)

      if(inherits(sim, "try-error") && .i == 1){
        stop("Simulation failed for initial parameter combination")
      }

      ## Extract basic information from sim
      if(.i == 1){
        col.class.numeric <- which(sapply(sim, class) == "numeric") ## Which columns are numeric
        nms.sim <- names(sim[, col.class.numeric, drop = FALSE]) ## Names of the columns
        ncol.class.numeric <- ncol(sim[, col.class.numeric, drop = FALSE])
      }

      if(inherits(sim, "try-error") && .i > 1){
        ## This will skip to the next iteration
        ## If summary is not equal to none, then we need just one row
        ## If summary is equal to none we fill it with an empty data.frame
        ## with number of rows equal to the number in sim
        if(summary != "none"){
          mat <- matrix(ncol = ncol.class.numeric)
        }else{
          mat <- matrix(nrow = nrow(sim), ncol = ncol.class.numeric)
        }
        sim.sd <- as.data.frame(mat)
        names(sim.sd) <- nms.sim
        col.sim <- rbind(col.sim, sim.sd)
        next
      }
      sim.sd <- sens_summary(sim, summary = summary, grid = grid, i.index = .i, col.class.numeric = col.class.numeric)
    }

    if(original.cores > 1L && .i > 1){
      ## The first simulation will not be parallelized
      ## How many simulations are remaining?
      ## If the number of simulations remaining are less than the number of cores change a few things
      num.sim.rem <- dim(grid)[1] - .i

      if(verbose > 1){
        cat("Iteration:", .i, "\n")
        cat("Number of simulations remaining:", num.sim.rem, "\n")
      }

      while(core.counter <= cores){
        ## Maybe I should edit the file and then delete it
        ## to prevent conflicts with the file below
        file.to.run <- file.path(src.dir, paste0(tools::file_path_sans_ext(file),"-", core.counter, ".apsimx"))

        fcs <- file.copy(from = file.path(src.dir, file), to = file.to.run)
        if(isFALSE(fcs)){
          message("Iteration:", .i)
          message("Core counter:", core.counter)
          message("File to run": file.to.run)
          stop("Failed to copy file", call. = FALSE)
        }
          
        sim.list[[core.counter]] <- future::future(try(apsimx(file = paste0(tools::file_path_sans_ext(file), "-", core.counter, ".apsimx"),
                                                                src.dir = src.dir,
                                                                silent = TRUE,
                                                                cleanup = TRUE, value = "report"), silent = TRUE),
                                                   conditions = character(0))
        break
      }
      if(core.counter < cores){
        if(verbose > 1) cat("Core counter :", core.counter, "\n")
        core.counter <- core.counter + 1
        next
      }

      if(core.counter >= cores){
        if(verbose > 1) cat("Core counter :", core.counter, "\n")
        core.counter <- core.counter + 1
      }

      if(verbose > 1){
        print(sapply(sim.list, class))
        cat("Length sim.list:", length(sim.list), "\n")
        cat("Number of simulations remaining:", num.sim.rem, "\n")
      }

      simc <- future::value(sim.list)
      core.counter <- 1L

      if(num.sim.rem < cores && cores.last.round < 1){
        cores <- num.sim.rem
        sim.list <- vector("list", length = cores)
        cores.last.round <- 2
      }

      ## Identify which simulations failed
      sim.class <- sapply(simc, class)

      if(any(sim.class == "try-error")){
        if(verbose > 1) cat("Simulations which failed:", which(sim.class == "try-error"), "\n")
        ## How can I handle it if some simulations failed?
        sims.lst <- vector("list", length = length(simc))
        for(j in seq_len(length(simc))){
          if(inherits(simc[[j]], "try-error")){
            if(summary != "none"){
              mat <- matrix(ncol = ncol.class.numeric)
            }else{
              mat <- matrix(nrow = nrow(sim), ncol = ncol.class.numeric)
            }
            sim.sd.na <- as.data.frame(mat)
            names(sim.sd.na) <- nms.sim
            sims.lst[[j]] <- sim.sd.na
          }else{
            i2 <- .i - (length(simc) - j)
            sims.lst[[j]] <- sens_summary(simc[[j]], summary = summary, grid = grid, i.index = i2, col.class.numeric = col.class.numeric)
          }
        }
        sim.sd <- do.call(rbind, sims.lst)
      }

      ## If all simulations are successful
      if(all(sim.class != "try-error")){
        ## Before they are merged both should be data.frames
        sims.lst <- vector("list", length = length(simc))
        for(j in seq_len(length(simc))){
          i2 <- .i - (length(simc) - j)
          sims.lst[[j]] <- sens_summary(simc[[j]], summary = summary, grid = grid, i.index = i2, col.class.numeric = col.class.numeric)
        }
        sim.sd <- do.call(rbind, sims.lst)
      }

      for(j in seq_len(length(simc))){
        frs <- file.remove(file.path(src.dir, paste0(tools::file_path_sans_ext(file), "-", j, ".apsimx")))
        if(isFALSE(frs)){
          message("Iteration:", .i)
          message("Core counter:", core.counter)
          stop("Failed to remove file", call. = FALSE)
        }
      }
    }

    ## This combines the simulations regardless of cores argument
    col.sim <- rbind(col.sim, sim.sd)

    if(save != FALSE){
      if(isTRUE(save)){
        save.file.name <- paste0(tools::file_path_sans_ext(file), ".csv")
        utils::write.csv(col.sim,
                         file = save.file.name,
                         row.names = FALSE)
      }else{
        if(!is.character(save))
          stop("'save' argument should be a character", call. = FALSE)
        if(tools::file_ext(save) != "csv")
          stop("'save' only accepts 'csv' as an extension", call. = FALSE)
        save.file.name <- save
        utils::write.csv(col.sim,
                         file = save.file.name,
                         row.names = FALSE)
      }
    }

    if(isTRUE(verbose)){
      utils::setTxtProgressBar(pb, .i)
    }else{
      if(verbose >= 1L){
        nrow.grid <- nrow(grid)
        old.prev.div <- 0

        if(nrow.grid <= 10){
          dftm <- difftime(Sys.time(), start)
          cat("Progress:", round((.i/nrow.grid) * 100), "%. Time elapsed:", round(dftm, 2), units(dftm)," \n")
        }else{
          progress.step <- ifelse(nrow.grid <= 20, 10, 5)

          prev.div <- round((.i/nrow.grid) * 100) %/% progress.step

          if(prev.div > old.prev.div){
            dftm <- difftime(Sys.time(), start)
            cat("Progress:", round((.i/nrow(grid)) * 100), "%. Time elapsed:", round(dftm, 2), units(dftm)," \n")
            old.prev.div <- prev.div
          }
        }
      } ## End of verbose chunk
    }
  } ## End of big for loop

  close(pb)

  if(verbose && !isFALSE(save))
    cat("Saved results as:", save.file.name, "\n")

  if(summary != "none"){
    cdat <- cbind(grid, col.sim)
  }else{
    cdat <- col.sim
  }

  ### If there are no errors, which usually happen earlier
  file.remove(file.path(src.dir, file)) ## Remove the modified file
  file.rename(from = file.path(src.dir, file.backup.name),
            to = file.path(src.dir, file))
  if(verbose > 1L){
    message("Restoring the original file from backup")
  }
  
  attr(cdat, "summary") <- summary

  ans <- structure(list(grid.sims = cdat, grid = grid, parm.paths = parm.paths),
                   class = "sens_apsim")

  return(ans)
}

## Function to apply summary
sens_summary <- function(sim, 
                         summary = c("mean", "max", "var", "sd", "none"),
                         grid, 
                         i.index,
                         col.class.numeric){

  summary <- match.arg(summary)

  if(summary == "mean"){
    sim.s <- colMeans(sim[, col.class.numeric, drop = FALSE], na.rm = TRUE)
    sim.sd <- as.data.frame(t(sim.s))
  }

  if(summary == "max"){
    sim.s <- apply(sim[, col.class.numeric, drop = FALSE], 2, max, na.rm = TRUE)
    sim.sd <- as.data.frame(t(sim.s))
  }

  if(summary == "var"){
    sim.s <- apply(sim[, col.class.numeric, drop = FALSE], 2, var, na.rm = TRUE)
    sim.sd <- as.data.frame(t(sim.s))
  }

  if(summary == "sd"){
    sim.s <- apply(sim[, col.class.numeric, drop = FALSE], 2, sd, na.rm = TRUE)
    sim.sd <- as.data.frame(t(sim.s))
  }

  if(summary == "none"){
    sim.sd <- cbind(grid[i.index, , drop = FALSE], sim, row.names = NULL)
  }

  return(sim.sd)
}

#' The argument \sQuote{formula} can be as in \code{\link{lm}}. The response
#' can be omitted.
#' 
#' Variables which have zero variance or are not numeric are dropped from the analysis. 
#'
#' @rdname sens_apsimx
#' @description Summary computes variance-based sensitivity indexes from an object of class \sQuote{sens_apsim}
#' @param object object of class \sQuote{sens_apsim}
#' @param ... additional arguments (none used at the moment)
#' @param formula formula to be passed to analysis of variance. See \code{\link{formula}}.
#' @param scale if all inputs are numeric it is better to scale them. The
#' default is FALSE as some inputs might be characters or factors. In this
#' case all inputs will be treated as factors in the sum of squares decomposition.
#' @param select option for selecting specific variables in the APSIM output. It will be treated as a regular expression
#' @param warning whether to issue a warning when applying this function to an object which has not been summarized
#' @param verbose whether to print to console results of summary
#' @return prints to console if verbose and returns a data frame
#' @export
#'
summary.sens_apsim <- function(object, ..., formula, scale = FALSE, select = "all", warning = TRUE, verbose = TRUE){

  ## It probably does not make sense to compute this summary if the data were
  ## not previously summarized
  smmry <- attr(object$grid.sims, "summary")
  if(smmry == "none" && warning)
    warning("It is unlikey that running 'summary' will be useful on a
    sensitivity analysis output which was not previously summarized.")
  ## Here I compute sensitivity indexes based on the grid.sims object
  ## There are potentially many variables for which sensitivity analysis is relevant
  nms.resp.var <- setdiff(names(object$grid.sims), names(object$grid))

  l.nms.resp.var <- length(nms.resp.var)
  .j <- 0

  if(any(select == "all")){
    select <- nms.resp.var
  }else{
    gsel.col <- NULL
    for(i in seq_along(select)){
      gsel <- grep(select[i], nms.resp.var)
      if(length(gsel) == 0){
        cat("selection:", select[i], "\n")
        stop("not present in simulation object", call. = FALSE)
      }
      gsel.col <- c(gsel.col, gsel)
    }
    select <- nms.resp.var[unique(gsel.col)]
  }

  X <- object$grid.sims[, names(object$grid), drop = FALSE]
  object$grid.sims <- subset(object$grid.sims, select = select)

  num.resp.var <- ncol(object$grid.sims) - ncol(object$grid)
  nms.resp.var <- setdiff(names(object$grid.sims), names(object$grid))
  wrn <- NULL

  for(.i in seq_along(nms.resp.var)){
    
    y <- object$grid.sims[[nms.resp.var[.i]]]
    
    if(suppressWarnings(var(y, na.rm = TRUE) == 0) || is.character(y[1]) || !is.numeric(y) || all(is.na(y))) next

    if(scale){
      if(any(sapply(object$grid, function(x) is.character(x) || is.factor(x))))
        stop("Scale can only be applied to numeric inputs", call. = FALSE)
      dat <- data.frame(y = y, scale(X))
    }else{
      dat <- data.frame(y = y, as.data.frame(sapply(X, function(x) as.factor(as.character(x)))))
    }

    if(missing(formula) || formula == 1L){
      frml <- paste("y ~", paste(names(X), collapse = "+"))
    }else{
      if(is.numeric(formula)){
        frml0 <- paste(names(X), collapse = "+")
        if(formula == 2L){
          frml <- paste("y ~ (", paste(names(X), collapse = "+"), ")^2")
        }
        if(formula == 3L){
          frml <- paste("y ~ (", paste(names(X), collapse = "+"), ")^3")
        }
        if(formula == 4L){
          frml <- paste("y ~ (", paste(names(X), collapse = "+"), ")^4")
        }
        if(formula != 2L && formula != 3L && formula != 4L)
          stop("When 'formula' is a number it needs to be either 2, 3 or 4", call. = FALSE)
      }else{
        if(attr(stats::terms(formula), "response") == 0){
          tt <- stats::terms(formula)
          frml <- stats::reformulate(attr(tt, "term.labels"), response = "y")
        }else{
          frml <- formula
        }
      }
    }

    fit <- stats::lm(formula = frml, data = dat, na.action = "na.omit")
    if(inherits(fit, "try-error")) next
    w <- fit$weights
    ssr <- sum(if (is.null(w)) fit$residuals^2 else w * fit$residuals^2)
    mss <- sum(if (is.null(w)) fit$fitted.values^2 else w * fit$fitted.values^2)
    if(ssr < 1e-10 * mss){
      cat("Variable:", nms.resp.var[.i], "\n")
      warning("ANOVA F-tests on an essentially perfect fit are unreliable",
              immediate. = TRUE)
    }
    sfit <- as.matrix(stats::anova(fit, ...))
    wrn <- warnings()
    kable.caption <- paste("Variable:", nms.resp.var[.i])
    pmat <- matrix(ncol = 2, nrow = length(labels(fit)) + 1)
    row.names(pmat) <- row.names(sfit)
    pmat[,1] <- sfit[,2]
    pmat[,2] <- sfit[,2] / sum(sfit[,2]) * 100
    colnames(pmat) <- c("SS", "SI (%)")
    pmatd <- as.data.frame(pmat)
    pmatd <- pmatd[order(pmatd$SS, decreasing = TRUE),]
    if(verbose){
      print(knitr::kable(pmatd, caption = kable.caption, digits = 0))
      cat("\n")
    }

    ansi <- data.frame(input = row.names(pmatd), SI = round(pmatd[, "SI (%)"], 1))
    names(ansi) <- c("input", paste(nms.resp.var[.i], "SI (%)"))
    if(.j == 0){
      ans <- ansi
    }else{
      ans <- merge(ans, ansi)
    }

    .j <- .j + 1
  }
  if(.j == 0) return("No variables reported. Are they all constant?")

  ## Need to reorder (on average)
  rmns <- rowMeans(ans[, -1, drop = FALSE])
  ans <- ans[order(rmns, decreasing = TRUE), ]
  invisible(ans)
}

#' @rdname sens_apsimx
#' @description Print method for an object of class \sQuote{sens_apsim}
#' @param x object of class \sQuote{sens_apsim}
#' @param ... additional arguments (none used at the moment)
#' @param variables whether to print APSIM output variables (default is FALSE)
#' @param summary whether to print the full summary of the grid simulations (default is FALSE)
#' @return compact printing
#' @export
#'
print.sens_apsim <- function(x, ..., variables = FALSE, summary = FALSE){

  ### Print parameters in grid
  cat("Grid dimensions (rows columns):", dim(x$grid), "\n")
  ### Grid names
  cat("Grid names:", names(x$grid), "\n")
  ### Print APSIM output variables
  output.variables <- setdiff(names(x$grid.sims), names(x$grid))
  cat("Number of output variables:", length(output.variables), "\n")
  ### Summary function
  sfun <- attr(x$grid.sims, "summary")
  cat("Applied summary function:", sfun, "\n")
  cat("Objects:", names(x), "\n")
  if(variables) print(output.variables)
  ### Print data.frame summary
  if(summary) print(summary(x$grid.sims))

}

#' Aggregation of results from sensitivity analysis
#' 
#' argument \sQuote{by} should be used with caution. It will
#' try to aggregate results according to additional variables,
#' but this also creates a new grid. The main reason for wanting to 
#' do this might be to compute a subsequent sensitivity analysis 
#' considering, for example, the \sQuote{year} or \sQuote{SimulationName}
#'  
#' @name aggregate.sens_apsim
#' @param x object of class \sQuote{sens_apsim}
#' @param by perform aggregation by a variable in the simulation grid 
#' @param FUN scalar function as used in \code{\link{aggregate}}
#' @param ... additional arguments passed to other functions
#' @param subset select specific rows as in \code{\link{subset}}
#' @param select select specific columns as in \code{\link{subset}}
#' @param na.rm whether missing data should be removed. Default is FALSE.
#' @returns an object of class \sQuote{sens_apsim}, but aggregated by some scalar function.
#' If argument \sQuote{by} is present, a new \sQuote{grid} will be created
#' @export
#' @examples
#' ## An example for this function would require running
#' ## function sens_apsimx first with summary = "none" 
#' ## and then applying it. After that, use summary. 
aggregate.sens_apsim <- function(x, by, FUN, ..., subset = NULL, select = NULL, na.rm = FALSE){
  
   subset <- substitute(subset)
   
   subset.names <- NA
   
   chkDots(...) ### Apparently this is needed?
  
  if(attr(x$grid.sims, "summary") != "none")
    stop("aggregate should be applied to an object which has not been summarized", call. = FALSE)
  
  if(is.null(x$grid.sims$Date)){
    if(is.null(x$grid.sims$Clock.Today)){
      stop("'Clock.Today' not found in 'grid.sims'")
    }else{
      tdate <- try(as.Date(sapply(x$grid.sims$Clock.Today, function(x) strsplit(x, "")[[1]][1])), silent = TRUE)
      if(inherits(tdate, 'try-error')){
        stop("Could not find 'Date' column in 'grid.sims' and failed to create 'Date' column", call. = FALSE)
      }else{
       x$grid.sims$Date <- tdate 
      }
    }
  }
  
  ### Fix names
  names(x$grid.sims) <- make.names(names(x$grid.sims), unique = TRUE)

  if(!is.null(select) && is.null(subset)){
    ## select columns should not be in 'names(x$grid)'
    ggn <- unlist(lapply(select, FUN = grep, x = names(x$grid)))
    if(length(ggn) > 0)
      stop("'select' elements should not be in the 'grid' names", call. = FALSE)
    resp.sel <- unique(unlist(lapply(select, FUN = grep, x = names(x$grid.sims), value = TRUE)))
    col.sel <- c(names(x$grid), resp.sel)
    x$grid.sims <- subset(x$grid.sims, select = col.sel)  
  }

  if(!is.null(subset) && is.null(select)){
    x$grid.sims <- subset(x$grid.sims, subset = eval(subset, x$grid.sims))
    if(nrow(x$grid.sims) == 0)
      stop("'subset' resulted in zero rows", call. = FALSE)
    subset.names <- all.vars(subset)
  }
  
  if(!is.null(subset) && !is.null(select))
    stop("This is not implemented yet", call. = FALSE)
  
  # dots <- list(...)
  # 
  # ### I need an option if subset gets passed as dots
  # if(length(dots) > 0 && is.null(subset)){
  #   edots <- eval(substitute(dots), x, parent.frame())
  #   x$grid.sims <- subset(x$grid.sims, subset = edots)
  #   if(nrow(x$grid.sims) == 0)
  #     stop("'subset' resulted in zero rows", call. = FALSE)
  # }
  ncol.orig <- ncol(x$grid.sims)
  x.names.orig <- names(x$grid.sims)
  
  if(isFALSE(na.rm)){
    if(any(is.na(x$grid.sims)))
      stop("missing data in x$grid.sims", call. = FALSE)      
  }else{
    x$grid.sims <- x$grid.sims[, colSums(!is.na(x$grid.sims)) > 0, drop = FALSE]      
    
    ncol.all <- ncol(x$grid.sims)
    x.names.all <- names(x$grid.sims)
    
    if(ncol(x$grid.sims) < ncol.orig){
      message("removed columns with all missing data")
      cat("columns removed:", setdiff(x.names.orig, names(x$grid.sims)), "\n")
    }
    
    x$grid.sims <- x$grid.sims[, colSums(is.na(x$grid.sims)) == 0, drop = FALSE]      
    
    if(ncol(x$grid.sims) < ncol.all){
      message("removed columns with some missing data")
      cat("columns removed:", setdiff(x.names.all, names(x$grid.sims)))
    }
    
    if(nrow(x$grid.sims) == 0)
      stop("all data were removed because of missing values", call. = FALSE)
  }

  wnv <- sapply(x$grid.sims, is.numeric)
  wnvn0 <- names(x$grid.sims)[wnv]
  wnvn <- union(names(x$grid), wnvn0) ### Do not drop characters or factors from grid

  if(!all(is.na(subset.names))){
    for(i in subset.names){
      if(i %in% names(x$grid))
        stop("subset variables cannot be in grid names")
      if(!is.numeric(x$grid.sims[[i]])){
        x$grid.sims[[i]] <- NULL
        cat("'subset' : ", i," column was dropped from grid.sims because it is not 'numeric'" ,"\n") 
      }else{
        wnvn <- union(i, wnvn)
      }
    }
  }
  
  if(missing(by)){

    x$grid.sims <- subset(x$grid.sims, select = wnvn)

    nms.resp.var <- setdiff(names(x$grid.sims), names(x$grid))
    rhs <- paste(names(x$grid), collapse = "+")
    lhs <- paste0("cbind(", paste(nms.resp.var, collapse = ","), ")")
    frm <- stats::as.formula(paste(lhs, "~", rhs))
    x$grid.sims <- aggregate(frm, data = x$grid.sims, FUN = FUN)  
    
    if(nrow(x$grid) != nrow(x$grid.sims))
        stop("'aggregate' did not result in the correct number of rows")      

  }else{

    if(inherits(by, "formula")){
      by <- all.vars(by)
    } 

    if(!is.character(by))
      stop("'by' should be a character or formula")
    
    yr <- grep("year", by, value = TRUE, ignore.case = TRUE)
    
    if(length(yr) != 0){
      if(yr %in% names(x$grid.sims)){
        warning(paste(yr, "is already present in simulation grid"))
      }else{
        tyr <- try(as.numeric(format(x$grid.sims$Date, "%Y")), silent = TRUE)
        if(inherits(tyr, 'try-error')){
          stop("Failed to create year column in simulation grid")
        }else{
          x$grid.sims[[yr]] <- tyr           
        }
      }
    }
    
    if(!all(by %in% names(x$grid.sims)))
        stop("'by' is not present in simulation grid")
    
    x$grid.sims <- subset(x$grid.sims, select = c(wnvn, by))

    nms.resp.var <- setdiff(names(x$grid.sims), c(names(x$grid), by))
    rhs <- paste(c(names(x$grid), by), collapse = "+")
    lhs <- paste0("cbind(", paste(nms.resp.var, collapse = ","), ")")

    frm <- stats::as.formula(paste(lhs, "~", rhs))
    x$grid.sims <- aggregate(frm, data = x$grid.sims, FUN = FUN, na.rm = TRUE)  
    x$grid <- subset(x$grid.sims, select = c(names(x$grid), by))
  }

  if(is.character(FUN)){
    attr(x$grid.sims, "summary") <- FUN    
  }else{
    attr(x$grid.sims, "summary") <- deparse(substitute(FUN))
  }

  return(x) 
}
