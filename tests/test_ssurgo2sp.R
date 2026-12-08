## Testing the essence of the ssurgo workflow
require(apsimx)
require(sf)
apsimx_options(warn.versions = FALSE)

extd.dir <- system.file("extdata", package = "apsimx")

run.test.ssurgo.workflow <- get(".run.local.tests", envir = apsimx.options)

tmp.dir <- tempdir()

if(run.test.ssurgo.workflow){

  ## Read the main files
  chorizon <- read.csv(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_chorizon.csv"))
  component <- read.csv(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_component.csv"))
  mapunit <- read.csv(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_mapunit.csv"))
  mapunit.shp <- sf::st_read(paste0(extd.dir,"/ISUAG/SSURGO/ISUAG_SSURGO_Mapunits.shp"), quiet = TRUE)
  
  ## Get tables from SSURGO
  srgtbls <- get_ssurgo_tables(lonlat = c(-93, 42))
  chorizon <- srgtbls$chorizon
  component <- srgtbls$component
  mapunit <- srgtbls$mapunit
  mapunit.shp <- srgtbls$mapunit.shp
  
  sp <- ssurgo2sp(mapunit = mapunit, 
                  component = component, 
                  chorizon = chorizon,
                  mapunit.shp = mapunit.shp,
                  nlayers = 20)
  
  ## For first soil
  metadata <- attributes(sp[[1]])
  metadata$names <- NULL; metadata$class <- NULL; metadata$row.names <- NULL;
  
  asp <- apsimx_soil_profile(nlayers = 20,
                            Thickness = sp[[1]]$Thickness * 10,
                            BD = sp[[1]]$BD,
                            AirDry = sp[[1]]$AirDry,
                            LL15 = sp[[1]]$LL15,
                            DUL = sp[[1]]$DUL,
                            SAT = sp[[1]]$SAT,
                            KS = sp[[1]]$KS,
                            Carbon = sp[[1]]$Carbon,
                            crop.LL = sp[[1]]$LL15,
                            soil.bottom = 200,
                            metadata = metadata)
  
  check_apsimx_soil_profile(asp)

  edit_apsimx_replace_soil_profile("WheatRye.apsimx",
                                   src.dir = extd.dir,
                                   wrt.dir = tmp.dir,
                                   soil.profile = asp,
                                   edit.tag = "-sp")
  
  inspect_apsimx("WheatRye-sp.apsimx", src.dir = tmp.dir, node = "Soil")
  
  inspect_apsimx("WheatRye-sp.apsimx", src.dir = tmp.dir, 
                 node = "Soil", soil.child = "Physical")
  
  ## If I want to actually run the model
  file.copy(paste0(extd.dir,"/Ames.met"),tmp.dir)
  
  inspect_apsimx("WheatRye-sp.apsimx", src.dir = tmp.dir, node = "Clock")
  
  sim <- apsimx("WheatRye-sp.apsimx", src.dir = tmp.dir, value = "report")
  
}

if(run.test.ssurgo.workflow){
  
  ## Testing the shift feature
  stbls <- get_ssurgo_tables(lonlat = c(-82.97, 40.739), shift = 300)
  stbls$mapunit$mukey  
  
  sp0 <- ssurgo2sp(mapunit = stbls$mapunit, component = stbls$component,
                   chorizon = stbls$chorizon, mapunit.shp = stbls$mapunit.shp)
  
  stbls.sp <- get_ssurgo_soil_profile(lonlat = c(-82.97, 40.739),
                                      nsoil = NA,
                                      shift = 300)
  
  xout <- cumsum(rep(10, 15))
  
  sp1 <- ssurgo2sp(mapunit = stbls$mapunit, 
                   component = stbls$component,
                   chorizon = stbls$chorizon, 
                   mapunit.shp = stbls$mapunit.shp,
                   xout = xout,
                   nlayers = 15)
  
  # length(stbls.sp)
  # sapply(stbls.sp, \(x) x$metadata$SoilType)
  # 
  # cmp <- compare_apsim_soil_profile(stbls.sp[[1]], stbls.sp[[2]], stbls.sp[[3]],
  #                                   labels = c("Pewamo", "Condit", "Bennington"))
  # 
  # plot(cmp, soil.var = "DUL")
  # plot(cmp, soil.var = "LL")
  # plot(cmp, soil.var = "SAT")

}

#### Testing pedotransfer functions ----

if(run.test.ssurgo.workflow){
  
  sp0 <- get_ssurgo_soil_profile(c(-93, 42), fix = TRUE)
  
  plot(sp0[[1]], property = "water")

  sp1 <- get_ssurgo_soil_profile(c(-93, 42), fix = TRUE, 
                                 xargs = list(force.pedotransfer.method = TRUE))

  available_water_content(sp0[[1]])  
  available_water_content(sp1[[1]])
  
  cmp <- compare_apsim_soil_profile(sp0[[1]], sp1[[1]], labels = c("ssurgo", "SR"))

  plot(cmp, soil.var = c("BD"))  
  plot(cmp, soil.var = c("DUL"))
  plot(cmp, soil.var = c("LL15"))
  plot(cmp, soil.var = c("SAT"))

  sp2 <- get_ssurgo_soil_profile(c(-93, 42), fix = FALSE, 
                                 xargs = list(pedotransfer.method = "Tian-Horton", 
                                              force.pedotransfer.method = TRUE))

  cmp <- compare_apsim_soil_profile(sp0[[1]], sp1[[1]], sp2[[1]],
                                    labels = c("ssurgo", "SR", "TH"))

  plot(cmp, soil.var = c("BD"))  
  plot(cmp, soil.var = c("DUL"))
  plot(cmp, soil.var = c("LL15"))
  plot(cmp, soil.var = c("SAT"))
  
}
