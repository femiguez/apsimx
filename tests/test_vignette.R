## These are tests that I will run to reproduce the part of the vignette
## That depends on APSIM-X. In this way the vignette can be build independently
## of APSIM-X, but the testing side-effect of the vignette is still present
require(apsimx)
apsimx_options(warn.versions = FALSE)

extd.dir <- system.file("extdata", package = "apsimx")

run.vignette <- get(".run.local.tests", envir = apsimx.options)

tmp.dir <- tempdir()

#### Optional copy files for Maize and Wheat and update them ----
if(run.vignette){

  ## Copy 'Maize.apsimx' to 'tmp.dir'
  ex.dir <- auto_detect_apsimx_examples()
  file.copy(from = paste0(ex.dir,"/","Maize.apsimx"),
            to = tmp.dir, copy.mode = FALSE)
  maize <- apsimx("Maize.apsimx", src.dir = tmp.dir)

  ## Running 'Wheat' example
  file.copy(from = paste0(ex.dir,"/","Wheat.apsimx"),
            to = tmp.dir, copy.mode = FALSE)
  wheat <- apsimx("Wheat.apsimx", src.dir = tmp.dir)

  ## Running 'MaizeSoybean' example
  file.copy(from = paste0(extd.dir,"/","Ames.met"),
            to = tmp.dir)
  file.copy(from = paste0(extd.dir,"/","MaizeSoybean.apsimx"),
            to = tmp.dir)
  maize.soy <- apsimx("MaizeSoybean.apsimx", src.dir = tmp.dir)

  ## The code below should only be run from my laptop and only when a new
  ## version of APSIM-X is released
  ## This updates the 'Wheat' and 'Maize' example files in case they have
  ## changed

  aiu <- apsim_version(which = "inuse", verbose = FALSE)

  ## Need to change this for new versions of APSIM-X

  my.laptop <- grepl("fernandomiguez", Sys.info()[["user"]])
  ## This is only for my laptop
  if(my.laptop && FALSE){
    my.extd <- "~/Dropbox/apsimx/inst/extdata"
    file.copy(from = paste0(ex.dir,"/","Maize.apsimx"),
              to = my.extd, copy.mode = FALSE, 
              overwrite = TRUE)
    file.copy(from = paste0(ex.dir,"/","Wheat.apsimx"),
              to = my.extd, copy.mode = FALSE,
              overwrite = TRUE)
  }
}

#### Full apsimx vignette code ----
if(run.vignette){
  
  require(ggplot2)  
  ava <- apsim_version(verbose = FALSE)
  aiu <- apsim_version(which = "inuse")
  
  ## tmp.dir <- tempdir()
  
  maize <- apsimx_example("Maize")
  
  ## extd.dir <- system.file("extdata", package = "apsimx")
  ## maize <- read_apsimx("Maize.db", src.dir = extd.dir)
  maize <- read.csv(paste0(extd.dir, "/Maize.csv"))
  maize$Date <- as.Date(maize$Date)  
  
  summary(maize)
  ## Simple data plotting
  ggplot(data = maize , aes(x = Date, y = Maize.AboveGround.Wt)) + 
    geom_point()
  
  ## extd.dir <- system.file("extdata", package = "apsimx")
  inspect_apsimx("Maize.apsimx", src.dir = extd.dir, node = "Weather")
  
  inspect_apsimx("Maize.apsimx", src.dir = extd.dir, 
                 node = "Soil", soil.child = "Organic")
  
  ocs <- c(1.5, 1.4, 1.3, 1.2, 1.1, 1.0, 0.9)
  edit_apsimx("Maize.apsimx", 
              src.dir = extd.dir,
              wrt.dir = tmp.dir,
              node = "Soil",
              soil.child = "Organic", 
              parm = "Carbon", value = ocs)
  
  inspect_apsimx("Maize-edited.apsimx", src.dir = tmp.dir, 
                 node = "Soil", soil.child = "Organic")
  
  file.copy(file.path(extd.dir, "Wheat.apsimx"), tmp.dir)
  
  sim <- apsimx("Wheat.apsimx", src.dir = tmp.dir, value = "report")
  
  sim <- read.csv(paste0(extd.dir, "/Wheat.csv"))
  sim$Date <- as.Date(sim$Date)
  
  ## Calculate summary statistics on all variables
  summary(sim)
  ## Plot data
  ggplot(data = sim, aes(x = Date, y = Yield)) + geom_point()
  ## Inspect the Wheat .apsimx file
  inspect_apsimx("Wheat.apsimx", src.dir = extd.dir, node = "Crop")
  ## This only displays the available 'Manager' components
  inspect_apsimx("Wheat.apsimx", src.dir = extd.dir, node = "Manager")
  ## Looking more in-depth into 'SowingRule1'
  inspect_apsimx("Wheat.apsimx", src.dir = extd.dir, 
                 node = "Manager", parm = list("SowingRule1", NA))
  
  inspect_apsimx("Wheat.apsimx", src.dir = extd.dir, 
                 node = "Manager", parm = list("SowingRule1", 6))
  ## We can print and store the path to this parameter
  pp <- inspect_apsimx("Wheat.apsimx", src.dir = extd.dir, 
                       node = "Manager", parm = list("SowingRule1", 6),
                       print.path = TRUE)
  
  inspect_apsim("Millet.apsim", src.dir = extd.dir, node  = "Manager")
  
  inspect_apsim("Millet.apsim", src.dir = extd.dir, node  = "Manager",
                parm = list("Sow on a fixed date", NA))
  
  inspect_apsim("Millet.apsim", src.dir = extd.dir, node  = "Manager",
                parm = list("Sow on a fixed date",5), print.path = TRUE)
  ## Or store it in an object for later editing
  pp <- inspect_apsim("Millet.apsim", src.dir = extd.dir, node = "Manager",
                      parm = list("Sow on a fixed date", 5), print.path = TRUE)
  
  edit_apsim("Millet.apsim", src.dir = extd.dir, wrt.dir = tmp.dir,
             node = "Other", parm.path = pp, value = 8, 
             edit.tag = "-pp")
  
  inspect_apsim("Millet-pp.apsim", src.dir = tmp.dir,
                node = "Manager",
                parm = list("Sow on a fixed date", NA))
  
  file.remove(paste0(tmp.dir, "/Millet-pp.apsim"))
  
  #### Advanced examples ----
  file.copy(file.path(extd.dir, "MaizeSoybean.apsimx"), tmp.dir)
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Maize", 
                             display.available = TRUE)
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Maize", 
                             node.child = "Phenology",
                             display.available = TRUE)
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Maize", 
                             node.child = "Phenology",
                             node.subchild = "ThermalTime",
                             display.available = TRUE)
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Maize", 
                             node.child = "Phenology",
                             node.subchild = "ThermalTime", 
                             node.subsubchild = "BaseThermalTime",
                             display.available = TRUE) 
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Maize", 
                             node.child = "Phenology",
                             node.subchild = "ThermalTime", 
                             node.subsubchild = "BaseThermalTime",
                             node.sub3child = "Response") 
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Maize", 
                             node.child = "Phenology",
                             node.subchild = "ThermalTime", 
                             node.subsubchild = "BaseThermalTime",
                             node.sub3child = "Response",
                             parm = "Y") 
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Soybean", 
                             display.available = TRUE)
  
  inspect_apsimx_replacement("MaizeSoybean.apsimx", 
                             src.dir = tmp.dir,
                             node = "Soybean", 
                             node.child = "Cultivars",
                             node.subchild = "USA",
                             node.subsubchild = "PioneerP22T61_MG22",
                             display.available = FALSE) 
  
  edit_apsimx_replacement("MaizeSoybean.apsimx", 
                          src.dir = tmp.dir, 
                          wrt.dir = tmp.dir,
                          node = "Maize", 
                          node.child = "Phenology",
                          node.subchild = "ThermalTime", 
                          node.subsubchild = "BaseThermalTime",
                          node.sub3child = "Response",
                          parm = "Y", value = c(0, 12, 20, 28, 0))
  
  inspect_apsimx_replacement("MaizeSoybean-edited.apsimx", 
                             src.dir = tmp.dir,
                             node = "Maize", 
                             node.child = "Phenology",
                             node.subchild = "ThermalTime", 
                             node.subsubchild = "BaseThermalTime",
                             node.sub3child = "Response",
                             parm = "Y") 
  
  #### Factorial example ----
  file.copy(file.path(extd.dir, "Factorial.apsimx"), tmp.dir)
  
  #### Using inspect_apsimx...
  inspect_apsimx("Factorial.apsimx", 
                 src.dir = tmp.dir,
                 node = "Other",
                 parm = list(1, 0))

  #### Exploring the object  
  inspect_apsimx("Factorial.apsimx", 
                 src.dir = tmp.dir,
                 node = "Other",
                 parm = list(1, 1, 2, 4, 4, 1, 0))
  
  edit_apsimx("Factorial.apsimx", 
              src.dir = tmp.dir, 
              wrt.dir = tmp.dir,
              root = c("RangeExperiment", "Base2"),
              node = "Weather", 
              value = "Ames.met")

  inspect_apsimx_replacement("Factorial", 
                             src.dir = tmp.dir,
                             root = list("Experiment", NA),
                             verbose = FALSE)
  
  ## There are multiple 'Experiments' so we need to pick one
  inspect_apsimx_replacement("Factorial", src.dir = extd.dir,
                             root = list("Experiment", 1),
                             verbose = TRUE)
  ## We need to provide a node
  inspect_apsimx_replacement("Factorial", 
                             src.dir = extd.dir,
                             root = list("Experiment", 1), 
                             node = "Base", 
                             display.available = TRUE,
                             verbose = FALSE)
  ## We need to provide a node child
  inspect_apsimx_replacement("Factorial", 
                             src.dir = extd.dir,
                             root = list("Experiment", 1), 
                             node = "Base", 
                             node.child = "Clock",
                             display.available = TRUE,
                             verbose = FALSE)
}
