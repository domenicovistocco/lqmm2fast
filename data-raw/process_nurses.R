## Script per processare il dataset Nurses
library(haven)

# Leggi il file SPSS
nurses <- read_sav("data-raw/Nurses.sav")

# Converti in data frame e processa
nurses <- as.data.frame(nurses)

# Salva come dataset interno del package
usethis::use_data(nurses, overwrite = TRUE)
