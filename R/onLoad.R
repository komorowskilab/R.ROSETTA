libdir <- character()


.onLoad <- function(libname, pkgname) {
  rJava::.jpackage(pkgname, lib.loc = libname)
  libdir <<- file.path(libname, pkgname)
}


.onAttach <- function(libname, pkgname) {
  packageStartupMessage("
  #######################
  #     R.ROSETTA       #
  #######################
  R.ROSETTA is free for non-commercial use only. 
  If used please cite the following paper: 
  Garbulowski et al. (2021), 
  R.ROSETTA: an interpretable machine learning framework,
  BMC Bioinformatics, doi.org/10.1186/s12859-021-04049-z", 
                        domain = NULL, appendLF = TRUE)
}