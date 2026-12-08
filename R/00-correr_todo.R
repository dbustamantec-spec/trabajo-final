library(forecast); library(tidyverse); library(readxl)
library(ggfortify); library(patchwork); library(tibble)
library(urca); library(TSA); library(tseries); library(here)
library(lubridate); library(kableExtra); library(fable);
library(tsibble)

# El siguiente código solo funciona si se corre en informe.qmd
source("../R/01-limpieza.R")
source("../R/02-tabla_comparativa_literatura.R")
source("../R/03-graficas.R")
source("../R/04-transformacion.R")
source("../R/05-diferenciacion.R")
source("../R/06-intercepto.R")
source("../R/07-candidatos.R")
source("../R/08-diagnosticos.R")
source("../R/09-origen_movil.R")
source("../R/10-entrenamiento.R")