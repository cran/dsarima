## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7.5, fig.height = 3.8,
                      out.width = "100%", dpi = 96)

## ----data, message = FALSE, fig.height = 5------------------------------------
library(dsarima)
library(ggplot2)
seasonal_strength(elec_vic, transform = "log")
autoplot(seasonal_strength(elec_vic, transform = "log"))

## ----identify, fig.height = 4.6-----------------------------------------------
idf <- ds_identify(log(elec_vic), d = 1, D = c(1, 1), lag.max = 400, plot = FALSE)
idf
autoplot(idf)

## ----theory-------------------------------------------------------------------
r <- ds_acf_theory(period = c(24, 168), ma = -0.4, sma = list(-0.6, -0.5),
                   lag.max = 200, plot = FALSE)
round(r[c(1, 23, 24, 25, 143, 144, 145, 168, 192, 193)], 3)

## ----fit----------------------------------------------------------------------
fit <- dsarima(elec_vic, order = c(0, 1, 1),
               seasonal = list(c(0, 1, 1), c(0, 1, 1)), transform = "log")
fit

## ----equation-----------------------------------------------------------------
fit$equation

## ----classic------------------------------------------------------------------
summary(fit, style = "classic")

## ----latex--------------------------------------------------------------------
summary(fit, style = "latex")

## ----check--------------------------------------------------------------------
ds_check(fit)

## ----overfit------------------------------------------------------------------
overfit(fit)[, c("added", "estimate", "t.value", "p.value", "dSBC")]

## ----auto---------------------------------------------------------------------
system.time(fit2 <- auto.dsarima(elec_vic, transform = "log"))
fit2
head(fit2$selection[, c("model", "k", "SBC", "n.insig", "LB.p")])

## ----check2, fig.height = 5---------------------------------------------------
ds_check(fit2)$verdict
tidy(fit2)
autoplot(fit2)

## ----forecast-----------------------------------------------------------------
fc <- forecast(fit2, h = 48)
autoplot(fc, n.history = 336)
tidy(fc)

## ----ggplot-------------------------------------------------------------------
autoplot(fc, n.history = 168) +
  labs(title = "Electricity demand in Victoria, next two days") +
  theme_dsarima(base_size = 12)

