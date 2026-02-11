#install.packages('rlang')
#install.packages('zoo')
install.packages('purrr')
install.packages('did')
install.packages('rgl')
install.packages('abind')
install.packages('mvtnorm')
install.packages('GGally')
install.packages('gridExtra')
install.packages('grid')
install.packages('doRNG')
install.packages('future')
install.packages('MASS')
install.packages('rJava')
install.packages('DIDmultiplegtDYN') # XQuartz may be needed
install.packages('fixest')
install.packages('readstata13')
install.packages('readxl')
install.packages('patchwork')
install.packages('bacondecomp')
install.packages('doParallel')
install.packages('doSNOW')
install.packages('foreach')
install.packages('ggplot2')
install.packages('dplyr')
install.packages('devtools')
install.packages('panelView')
install.packages("kableExtra")
install.packages("MatchIt")

# install a specific version of PanelMatch v.2.2.0
# Note: on MacOS, installing this package may require C++ compiler
# In order for R to find the compiler, you may need to install Xcode Command Line Tools
# 
installed_pkgs <- installed.packages()[, "Package"]
if ("PanelMatch" %in% installed_pkgs) {
  remove.packages("PanelMatch")
}
devtools::install_version("PanelMatch", version = "2.2.0", repos = "http://cran.us.r-project.org")

# install these packages from Github
devtools::install_github("xuyiqing/fect")
devtools::install_github("asheshrambachan/HonestDiD")
devtools::install_github('lzy318/HonestDiDFEct')


