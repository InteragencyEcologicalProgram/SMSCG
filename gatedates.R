#quick check on gate duratiosn

library(tidyverse)
library(readxl)

gates = read_excel("Data/gate dates.xlsx")
gates$Datetime[1]- gates$Datetime[2]
gates$Datetime[3]- gates$Datetime[4]
gates$Datetime[5]- gates$Datetime[6]
