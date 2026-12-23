#' 
#'  Some of the conversions use pedotrasnfer equations from Saxton and Rawls.
#'  Soil Water Characteristic Estimates by Texture and Organic Matter for Hydrologic Solutions.
#'  Soil Sci. Soc. Am. J. 70:1569–1578 (2006). 
#'  
#'  For the van Bemmelen factor see Precocious 19th century soil carbon science by Minasny et al.
#'  Geoderma Regional. Sep 2020
#'  
#'  A critical review of the conventional SOC to SOM conversion factor. Douglas W. Pribyl.
#'  Geoderma. 2010
#'  
#' 
#' @title Take in \acronym{SSURGO} csv files and create a soil profile
#' @name ssurgo2sp
#' @description Utility function to convert \acronym{SSURGO} data to soil profile
#' @param mapunit mapunit \acronym{SSURGO} file
#' @param component component \acronym{SSURGO} file
#' @param chorizon chorizon \acronym{SSURGO} file
#' @param mapunit.shp mapunit shapefile for creating metadata
#' @param nmapunit number of mapunits to select
#' @param nsoil number of soil components (within a mapunit) to consider
#' @param xout vector for interpolation and extrapolation (see example)
#' @param soil.bottom bottom of the soil profile
#' @param method method used for interpolation (see \code{\link{approx}})
#' @param nlayers number of soil layers to generate
#' @param carbon.to.om conversion factor from carbon to organic matter (default is 1.724). This is known as the \sQuote{van Bemmelen factor}. 
#' @param pedotransfer.method \sQuote{Saxton-Rawls} or \sQuote{Tian-Horton}.
#' @param force.pedotransfer.method whether to force the use of pedotransfer functions (default is FALSE).
#' @param verbose whether to print details of the process
#' @return a list with soil profile matrices with length equal to nsoil
#' @details Download the data from \acronym{SSURGO} \cr
#' This will generate csv files \sQuote{chorizon}, \sQuote{component} and \sQuote{mapunit}, \cr
#' but also many other files which are not needed for creating a soil profile.
#' @export
#' @examples 
#' \donttest{
#' require(ggplot2)
#' require(sf)
#' extd.dir <- system.file("extdata", package = "apsimx")
#' 
#' chorizon <- read.csv(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_chorizon.csv"))
#' component <- read.csv(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_component.csv"))
#' mapunit <- read.csv(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_mapunit.csv"))
#' mapunit.shp <- st_read(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_Mapunits.shp"), quiet = TRUE)
#' 
#' ## Using default 'constant' method
#' sp.c <- ssurgo2sp(mapunit = mapunit, 
#'                  component = component, 
#'                  chorizon = chorizon, 
#'                  mapunit.shp = mapunit.shp)
#' 
#' sp.c <- sp.c[[1]]
#' 
#' ggplot(data = sp.c, aes(y = -Depth, x = Carbon)) + 
#' geom_point() + 
#'   geom_path() + 
#'   ylab("Soil Depth (cm)") + xlab("Organic Matter (percent)") +
#'   ggtitle("method = constant")
#'   
#'   
#' ## Using 'linear' method
#' sp.l <- ssurgo2sp(mapunit = mapunit, 
#'                  component = component, 
#'                  chorizon = chorizon, 
#'                  mapunit.shp = mapunit.shp,
#'                  method = "linear")
#'                  
#' sp.l <- sp.l[[1]]
#'                  
#' ggplot(data = sp.l, aes(y = -Depth, x = Carbon)) + 
#' geom_point() + 
#'   geom_path() + 
#'   ylab("Soil Depth (cm)") + xlab("Organic Matter (percent)") +
#'   ggtitle("Method linear")
#' 
#' # One simple way of creating the 'xout' vector for 15 layers
#' xout <- cumsum(rep(10, 15))
#' 
#' sp.x <- ssurgo2sp(mapunit = mapunit, 
#'                  component = component, 
#'                  chorizon = chorizon, 
#'                  mapunit.shp = mapunit.shp,
#'                  method = "linear",
#'                  xout = xout, 
#'                  nlayers = 15)
#' }
#' 
#' \dontrun{
#' ## Method using get_ssurgo_tables
#' 
#' require(soilDB)
#' require(sp)
#' require(sf)
#' require(spData)
#' ## retrieve data from lon -93, lat = 42
#' stbls <- get_ssurgo_tables(lonlat = c(-93, 42))
#' 
#' sp2.c <- ssurgo2sp(mapunit = stbls$mapunit, 
#'                  component = stbls$component, 
#'                  chorizon = stbls$chorizon, 
#'                  mapunit.shp = stbls$mapunit.shp)  
#' names(sp2.c)
#' 
#' metadata <- attributes(sp2.c[[1]])
#' metadata$names <- NULL; metadata$class <- NULL; metadata$row.names <- NULL
#' 
#' ## Convert to an APSIM soil profile
#' asp2.c <- apsimx_soil_profile(nlayers = 10,
#'                               Thickness = sp2.c[[1]]$Thickness * 10,
#'                               BD = sp2.c[[1]]$BD,
#'                               AirDry = sp2.c[[1]]$AirDry,
#'                               LL15 = sp2.c[[1]]$LL15,
#'                               DUL = sp2.c[[1]]$DUL,
#'                               SAT = sp2.c[[1]]$SAT,
#'                               KS = sp2.c[[1]]$KS,
#'                               Carbon = sp2.c[[1]]$Carbon,
#'                               PH = sp2.c[[1]]$PH,
#'                               ParticleSizeClay = sp2.c[[1]]$ParticleSizeClay,
#'                               ParticleSizeSilt = sp2.c[[1]]$ParticleSizeSilt,
#'                               ParticleSizeSand = sp2.c[[1]]$ParticleSizeSand,
#'                               metadata = metadata)
#'                               
#' plot(asp2.c)
#' plot(asp2.c, property = "water")
#' 
#' }

ssurgo2sp <- function(mapunit = NULL, 
                      component = NULL, 
                      chorizon = NULL, 
                      mapunit.shp = NULL,
                      nmapunit = 1, 
                      nsoil = 1,
                      xout = NULL, 
                      soil.bottom = 200,
                      method = c("constant","linear"),
                      nlayers = 10,
                      carbon.to.om = 1.724,
                      pedotransfer.method = c("Saxton-Rawls", "Tian-Horton"),
                      force.pedotransfer.method = FALSE,
                      verbose = FALSE){
  
  if(!requireNamespace("sf", quietly = TRUE)){
    warning("sf package is required for this function")
    return(NULL)
  }
  
  if(!is.null(xout)){
    if(length(xout) != nlayers)
      stop("length of 'xout' should equal the number of layers")   
    if(any(diff(xout) <= 0))
      stop("'xout' should be strictly increasing")
    if(any(xout == 0))
      stop("zero values are not allowed in 'xout'")
    if(verbose)
      message("when 'xout' is used soil.bottom is ignored")
  }

  DUL.method <- "ssurgo"
  LL15.method <- "ssurgo"
  SAT.method <- "ssurgo"
  KS.method <- "ssurgo"
  BD.method <- "ssurgo"
  
  pedotransfer.method <- match.arg(pedotransfer.method)
  
  ## Select important variables from mapunit
  mapunit2 <- subset(mapunit, 
                     select = c("musym", "muname", "muacres", "farmlndcl", 
                                "lkey", "mukey"))
  ## Calculate acres percent and number of mapunits to consider
  ## In decreasing order of number of acres
  mapunit2$muacres.percent <- mapunit2$muacres/sum(mapunit2$muacres) * 100
  mapunit2 <- mapunit2[order(mapunit2$muacres, decreasing = TRUE),]
  if(nmapunit < 1 || is.na(nmapunit)){
    mapunit3 <- mapunit2
  }else{
    if(nmapunit > nrow(mapunit2))
      stop(paste("There are", nrow(mapunit2), "mapunits available and ", nmapunit, "are requested"), call. = FALSE)
    mapunit3 <- mapunit2[seq_len(nmapunit),]    
  }

  ## Process component
  component2 <- subset(component, 
                       select = c("compname", "comppct.r",
                                  "slope.r", "drainagecl",
                                  "elev.r", "taxsubgrp", 
                                  "taxpartsize", "taxclname", "geomdesc",
                                  "mukey", "cokey"))
  
  if(any(grepl("state", names(component)))) component2$state <- component$state
    
  component5 <- NULL
  for(i in mapunit3$mukey){
    component3 <- component2[component2$mukey == i,]
    component4 <- component3[order(component3$comppct.r, decreasing = TRUE),]
    ## This calculates the percent of the total acres in the area of interest
    component4$acres.proportion <- mapunit3[mapunit3$mukey == i,]$muacres.percent/100 * component4$comppct.r/100
    component4$compname.mukey <- as.factor(component4$compname):as.factor(component4$mukey)
    
    if(inherits(mapunit.shp, "sf")){
      lonlat <- colMeans(sf::st_coordinates(mapunit.shp["MUKEY" == i]))  
      mapunit.shp.d <- as.data.frame(mapunit.shp)
      if(any(grepl("AREASYMBOL", names(mapunit.shp.d)))){
        component4$state <- rep(unique(strtrim(as.character(mapunit.shp.d[mapunit.shp.d$MUKEY == i,"AREASYMBOL"]),2)),nrow(component4))
      }
    }else{
      stop("mapunit.shp should be of class sf")
    }

    component4$longitude <- lonlat[1]
    component4$latitude <- lonlat[2]
    if(nsoil < 1 || is.na(nsoil)){
      component5 <- rbind(component5, component4)      
    }else{
      if(nsoil > nrow(component4)){
        stop(paste("There are", nrow(component4), "components (soils) available and", nsoil, "are requested"), call. = FALSE)
      }
      component5 <- rbind(component5, component4[seq_len(nsoil),])      
    }
  }
  
  ## Process chorizon
  chorizon2 <- chorizon[chorizon$cokey %in% component5$cokey,]
  if(nrow(chorizon2) < 1){
    stop("component horizon does not match component cokey")
  }

  chorizon3 <- subset(chorizon2, 
                      select = c("hzname", "hzdept.r", "hzdepb.r", 
                                 "hzthk.r", "sandtotal.r", "silttotal.r",
                                 "claytotal.r", "om.r", "partdensity", 
                                 "ksat.r", "awc.r", "dbthirdbar.r",
                                 "wthirdbar.r", "wfifteenbar.r",
                                 "wsatiated.r", "ph1to1h2o.r", "caco3.r",
                                 "cokey", "chkey"))

  ### This takes the middle point! Important to remember!  
  chorizon3$hzdepa.r <- (chorizon3$hzdept.r + chorizon3$hzdepb.r) / 2
  
  ## Rename to match APSIM
  chorizon3$Depth <- chorizon3$hzdepa.r
  
  if(any(is.na(chorizon3$hzthk.r))){
    chorizon3$Thickness <- chorizon3$hzdepb.r - chorizon3$hzdept.r
  }else{
    chorizon3$Thickness <- chorizon3$hzthk.r  
  }
  
  ## Use Saxton and Rawls to generate these based on texture
  if(any(is.na(chorizon3$wthirdbar.r)) || force.pedotransfer.method){
    if(verbose && isFALSE(force.pedotransfer.method)) 
      message("'wthirdbar.r' is missing. Using 'Saxton-Rawls' to estimate it.")
    if(pedotransfer.method == "Saxton-Rawls"){
      DUL.method <- "Saxton-Rawls"
      chorizon3$DUL <- sr_dul(chorizon3$claytotal.r, chorizon3$sandtotal.r, chorizon3$om.r)      
    }
    if(pedotransfer.method == "Tian-Horton"){
      DUL.method <- "Tian-Horton"
      oc.r <- chorizon3$om.r / carbon.to.om
      chorizon3$DUL <- th_ptf(chorizon3$dbthirdbar.r, chorizon3$claytotal.r, 
                              chorizon3$sandtotal.r, oc.r,
                              ph = 330)
    }
  }else{
    chorizon3$DUL <- chorizon3$wthirdbar.r * 1e-2 ## convert to fraction  
  }
  
  if(any(is.na(chorizon3$wfifteenbar.r)) || force.pedotransfer.method){
    if(verbose && isFALSE(force.pedotransfer.method)) 
      message("'wfifteenbar.r' is missing. Using 'Saxton-Rawls' to estimate it.")
    if(pedotransfer.method == "Saxton-Rawls"){
      LL15.method <- "Saxton-Rawls"
      chorizon3$LL15 <- sr_ll(chorizon3$claytotal.r, chorizon3$sandtotal.r, chorizon3$om.r)
    }
    if(pedotransfer.method == "Tian-Horton"){
      LL15.method <- "Tian-Horton"
      oc.r <- chorizon3$om.r / carbon.to.om
      chorizon3$LL15 <- th_ptf(chorizon3$dbthirdbar.r, chorizon3$claytotal.r, 
                              chorizon3$sandtotal.r, oc.r,
                              ph = 15000)
    }
  }else{
    chorizon3$LL15 <- chorizon3$wfifteenbar.r * 1e-2 ## convert to fraction  
  }
  
  if(any(is.na(chorizon3$wsatiated.r)) || force.pedotransfer.method){
    if(verbose && isFALSE(force.pedotransfer.method)) 
      message("'wsatiated.r' is missing. Using 'Saxton-Rawls' to estimate it.")
    if(pedotransfer.method == "Saxton-Rawls"){
      SAT.method <- "Saxton-Rawls"
      DUL_S <- sr_dul_s(chorizon3$claytotal.r, chorizon3$sandtotal.r, chorizon3$om.r)
      chorizon3$SAT <- sr_sat(chorizon3$sandtotal.r, chorizon3$DUL, DUL_S)
    }
    if(pedotransfer.method == "Tian-Horton"){
      SAT.method <- "Tian-Horton"
      oc.r <- chorizon3$om.r / carbon.to.om
      chorizon3$SAT <- th_ptf(chorizon3$dbthirdbar.r, chorizon3$claytotal.r, 
                              chorizon3$sandtotal.r, oc.r,
                              ph = 0)
    }
  }else{
    chorizon3$SAT <- chorizon3$wsatiated.r * 1e-2 ## convert to fraction  
  }
  
  ## Convert micro meters per second to mm/day
  if(all(is.na(chorizon3$ksat.r))){
    if(verbose) message("'ksat.r' is missing. Need to estimate it?")
  }else{
    if(any(is.na(chorizon3$ksat.r)))
      if(verbose) message("'ksat.r' is partially missing. Need to estimate it?")
    chorizon3$KS <- chorizon3$ksat.r * 1e-6 * (60 * 60 * 24) * 1e3 
  }
  
  if(all(is.na(chorizon3$ph1to1h2o.r))){
    if(verbose) message("'ph1to1h2o.r' is missing. Need to estimate it?")    
  }else{
    if(any(is.na(chorizon$ph1to1h2o.r))){
      if(verbose) message("'ph1to1h2o.r' is partially missing. Need to estimate it?")    
    }
    chorizon3$PH <- chorizon3$ph1to1h2o.r
  }
  
  if(all(is.na(chorizon3$caco3.r))){
    if(verbose) message("'caco3.r' is missing. Need to estimate it?")    
  }else{
    if(any(is.na(chorizon$caco3.r))){
      if(verbose) message("'caco3.r' is partially missing. Need to estimate it?")    
    }
    chorizon3$CACO3 <- chorizon3$caco3.r
  }
  
  chorizon3$BD <- chorizon3$dbthirdbar.r
  if(any(is.na(chorizon3$BD)) || (force.pedotransfer.method && pedotransfer.method == "Saxton-Rawls")){
    BD.method <- "Saxton-Rawls"
    chorizon3$BD <- (1 - chorizon3$SAT) * ifelse(is.na(chorizon3$partdensity), 2.65, chorizon3$partdensity)
  }
  
  ## Convert to fraction
  chorizon3$AirDry <- chorizon3$LL15 * ifelse(chorizon3$hzdept.r == 0, 0.5, 1)
  
  ## Soil Carbon
  ## SOM contains approximately 58% C; therefore, a factor of
  ## 1.72 can be used to convert OC to SOM.
  ## This is known as the 'von Bemmelen' factor, but it is known
  ## that it is not constant. A value of 2 might be better.
  ## Douglas W. Pribyl,
  ## A critical review of the conventional SOC to SOM conversion factor,
  ## Geoderma, Volume 156, Issues 3–4, 2010, Pages 75-83, ISSN 0016-7061,
  ## https://doi.org/10.1016/j.geoderma.2010.02.003.
  if(all(is.na(chorizon3$om.r))){
    if(verbose) message("'om.r' is missing. Need to estimate it?")    
  }else{
    if(any(is.na(chorizon$om.r))){
      if(verbose) message("'om.r' is partially missing. Need to estimate it?")    
    }
    chorizon3$Carbon <- chorizon3$om.r * (1/carbon.to.om)
  }
  
  ### Adding texture
  if(any(is.na(chorizon3$ParticleSizeClay))){
    if(verbose) message("'ParticleSizeClay' is missing. Need to estimate it?")    
  }
  if(any(is.na(chorizon3$ParticleSizeSilt))){
    if(verbose) message("'ParticleSizeSilt' is missing. Need to estimate it?")    
  }
  if(any(is.na(chorizon3$ParticleSizeSand))){
    if(verbose) message("'ParticleSizeSand' is missing. Need to estimate it?")    
  }

  chorizon3$ParticleSizeClay <- chorizon3$claytotal.r
  chorizon3$ParticleSizeSilt <- chorizon3$silttotal.r
  chorizon3$ParticleSizeSand <- chorizon3$sandtotal.r
  
  ## Soil names
  soil.names <- component5$compname.mukey
  soil.list <- vector(mode = "list", length = length(soil.names))
  names(soil.list) <- soil.names
  
  ### Should I add carbonates here? Are they available sometimes?
  vars <- c("Depth", "Thickness", "BD", "AirDry", "LL15", "DUL", "SAT", "KS", 
            "Carbon", "PH", "CACO3", "ParticleSizeClay", "ParticleSizeSilt", "ParticleSizeSand")
  
  for(sz in 1:length(soil.names)){
    
    one.soil <- chorizon3[chorizon3$cokey == component5$cokey[sz],]
    
    if(is.na(soil.bottom)) soil.bottom <- max(one.soil$hzdepb.r)
    
    if(nrow(one.soil) < 1){
      stop("There is no soil horizon for this component")
    }
  
    soil.mat <- matrix(nrow = nlayers, ncol = length(vars))
  
    nlayers0 <- nlayers
    nlayers1 <- nlayers + 1
  
    for(i in 2:length(vars)){

      if(is.na(match(vars[i], names(one.soil)))){
        message(paste(names(one.soil), collapse = " "))
        stop(paste("soil variable:", vars[i], "not found in soil table"))
      }
      tmp <- one.soil[,c("Depth",vars[i])]
    
      nlayers <- ifelse(vars[i] == "Thickness", nlayers1, nlayers0)
    
      if(verbose) cat("Processing variable:", vars[i], "\n")
      
      sva <- try(approx_soil_variable(tmp, 
                                      xout = xout, 
                                      soil.bottom = soil.bottom,
                                      method = method, 
                                      nlayers = nlayers), silent = TRUE)
      
      if(inherits(sva, "try-error")){
        print(one.soil)
        print(tmp)
        stop("interpolation did not work. Possibly due to missing values.")
      }

      if(vars[i] == "Thickness"){
        if(is.null(xout)){
          soil.mat[,i] <- diff(sva$x)  
        }else{
          soil.mat[,i] <- diff(c(0, sva$x))
        }
      }else{
        soil.mat[,i] <- sva$y
      }
    }
    soil.mat[,1] <- sva$x
    soil.d <- as.data.frame(soil.mat)

    ## Attributes will be modeled after APSIM metadata
    attr(soil.d, which = "SoilType") <- as.character(soil.names[sz])
    attr(soil.d, which = "State") <- component5$state[sz]
    attr(soil.d, which = "Country") <- "USA"
    attr(soil.d, which = "Longitude") <- component5$longitude[1]
    attr(soil.d, which = "Latitude") <- component5$latitude[1]
    attr(soil.d, which = "DataSource") <- paste("R package apsimx function ssurgo2sp. Timestamp", Sys.time())
    attr(soil.d, which = "Comments") <- paste("cokey =", component5$cokey[sz],
                                              "- acres percent =", component5$acres.proportion[sz] * 100,
                                              "- component percent =", component5$comppct.r[sz],
                                              "- taxonomic classification name =", as.character(component5$taxclname)[sz],
                                              "- drainage class =", as.character(component5$drainagecl)[sz],
                                              "- elevation =", component5$elev.r[sz],
                                              "- slope =", component5$slope.r[sz],
                                              "- geomdesc =", as.character(component5$geomdesc)[sz],
                                              "- DUL.method =", DUL.method,
                                              "- LL15.method =", LL15.method,
                                              "- SAT.method =", SAT.method,
                                              "- KS.method =", KS.method,
                                              "- BD.method =", BD.method)
    names(soil.d) <- vars
    ## Store in list
    soil.list[[sz]] <- soil.d
  }

  return(soil.list)
}

#' Interpolate a soil variable using 'approx' and return a data.frame
#' @name approx_soil_variable
#' @description interpolate a soil variable over a range of values
#' @param x input vector
#' @param xout output vector (see stats::approx)
#' @param soil.bottom bottom of the soil layer in cm
#' @param method either 'constant' or 'linear' as used in 'stats::approx'
#' @param nlayers number of soil layers
#' @return interpolated numeric vector as a data frame.
#' @noRd
#' 
approx_soil_variable <- function(x, xout = NULL, soil.bottom = 200, 
                                 method = c("constant", "linear"),
                                 nlayers = 10){
  
  xd <- as.data.frame(x)
  method <- match.arg(method)
  if(is.null(xout)){
    xout <- seq(0, soil.bottom, length.out = nlayers)
  }else{

  } 
  
  ans <- stats::approx(x = xd[[1]], y = xd[[2]], method = method, xout = xout, rule = 2)
  
  ansd <- data.frame(x = ans$x, y = ans$y)
  return(ansd)
}

#' Tian et al. pedotransfer functions. Title: New pedotransfer functions for soil water retention curves that better
#' account for bulk density effects. https://doi.org/10.1016/j.still.2020.104812
#'
#' @name th_ptf
#' @param bd bulk density in (g/cm3) it should be between 0.5 and 2.65
#' @param clay soil clay content (percent)
#' @param sand soil sand content (percent)
#' @param oc organic carbon (percent)
#' @param ph pressure head. Default values are 0, 330 and 15000 hectopascal
#' @returns a matrix of water content for the pressure head values and inputs
#' @export
#' @examples
#' ans <- th_ptf(1.4, 20, 20, 1)
th_ptf <- function(bd, clay, sand, oc, eq = c("oc", "bd"), ph = c(0, 330, 15000)){
  
  eq <- match.arg(eq)
  
  #check data and send error messages if needed
  if(anyNA(bd) || any (bd < 0.5 | bd > 2.65)) {
    stop ("Bulk density is missing or outside the range of reasonable values") 
  }
  
  if(eq == "oc"){
    if(anyNA(oc) || any (oc < 0 | oc > 100)) {
      stop ("Organic carbon is missing or outside the range of reasonable values") 
    }
    oc.length <- length(oc)
    bd.length <- length(bd)
    clay.length <- length(clay)
    sand.length <- length(sand)
    
    if(!all.equal(bd.length, clay.length, sand.length, oc.length))
      stop("Inputs should be of equal length")
  }else{
    bd.length <- length(bd)
    clay.length <- length(clay)
    sand.length <- length(sand)
    
    if(!all.equal(bd.length, clay.length, sand.length))
      stop("Inputs should be of equal length")
  }
  
  if(eq == "oc"){
    #calculate water parameters from soil data
    theta_s <- th_theta_s(clay, bd)
    theta_r <- th_theta_r(clay, bd)
    alpha   <- th_alpha(clay, bd, sand, oc)
    n       <- th_n(clay, bd, sand, oc)
  }else{
    theta_s <- th_theta_s_bd(clay, bd)
    theta_r <- th_theta_r_bd(clay, bd)
    alpha   <- th_alpha_bd(clay, bd, sand)
    n       <- th_n_bd(clay, bd, sand)
  }
  
  m <- 1 - (1/n)
  
  ans <- matrix(nrow = length(bd), ncol = length(ph))
  
  ### https://en.wikipedia.org/wiki/Water_retention_curve
  for(i in seq_len(bd.length)){
    ans[i, ] <- theta_r[i] + ((theta_s[i] - theta_r[i]) / (1 + (alpha[i] * (ph))^n[i])^m[i])
  }
  
  colnames(ans) <- paste("ph", ph, sep = "_")
  return(ans)
  
}

th_theta_s <- function(clay, bd, a = 0.8945, b = 0.0005, c = -0.3334){
  ans <- a + b * clay + c * bd
  ans
}

th_theta_s_bd <- function(clay, bd, a = 0.8916, b = 0.0005, c = -0.3311){
  ans <- a + b * clay + c * bd
  ans
}

th_theta_r <- function(clay, bd, a = 0.0115, b = 0.7489){
  ans <- a * bd * clay^b
  ans
}

th_theta_r_bd <- function(clay, bd, a = 0.0112, b = 0.7550){
  ans <- a * bd * clay^b
  ans
}

th_alpha <- function(clay, bd, sand, oc, 
                     a = 0.0012,
                     b = 0.0001,
                     c = 0.0089,
                     d = 0.0101,
                     e = -2.5325){
  ans <- (a * sand + b * clay + c * oc + d) * bd^e
  ans
}

th_alpha_bd <- function(clay, bd, sand, 
                        a = 0.0014,
                        b = 0.0001,
                        d = 0.0159,
                        e = -2.8834){
  ans <- (a * sand + b * clay + d) * bd^e
  ans
}

th_n <- function(clay, bd, sand, oc,
                 a = -0.0034,
                 b = -0.0186,
                 c = -0.0351,
                 d = 1.1477,
                 e = 0.0068,
                 f = 0.0217,
                 g = 0.0047,
                 h = 0.0080){
  ans <- ((a * sand + b * clay + c * oc + d) * bd) + (e * sand + f * clay + g * oc + h)
  ans
}

th_n_bd <- function(clay, bd, sand,
                    a = -0.0046,
                    b = -0.0212,
                    d = 1.3398,
                    e = 0.0079,
                    f = 0.0250,
                    h = -0.2617){
  ans <- ((a * sand + b * clay + d) * bd) + (e * sand + f * clay + h)
  ans
}