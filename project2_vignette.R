## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(PROJECT2OCCIL)

## -----------------------------------------------------------------------------
# loading and previewing data
dowsing <- read.csv("C:/Users/jeanr/Downloads/DOWSING.csv")  


## -----------------------------------------------------------------------------
mod_dowsing <- lm(PIPE ~ GUESS, data = dowsing)
myciplot(mod_dowsing)


## -----------------------------------------------------------------------------
coeff(10, 18, data = spruce.df)


## -----------------------------------------------------------------------------
myknot(x_k = 17, x = spruce.df$BHDiameter, y = spruce.df$Height)


