## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup, include=FALSE-----------------------------------------------------
library(LongitudinalEvalue)
library(yuima)
data("ESRALI", package = "LongitudinalEvalue")

## ----qmlefitting, eval=FALSE--------------------------------------------------
#  Delta<-1/228
#  drift<-"adiff"
#  diffusion<-"sigmadiff"
#  mod<-setModel(drift=drift, diffusion=diffusion, state.var="ATE_observed", time.var = "Duration", solve.var = "ATE_observed",xinit = 0.05)
#  model<-setYuima(model=mod, data=setData(zoo(ESRALI$ATE_observed, order.by = ESRALI$Duration),delta=Delta))
#  fit<-qmle(model, start=list(adiff=0.0,sigmadiff=0.07),lower=list(adiff=-0.03,sigmadiff=-1),upper=list(adiff=0.03,sigmadiff=1))

## ----simulated values of the confounder, eval=FALSE---------------------------
#  U_t<-SDEconfounderYuima1d(fit, ATE=-1, EFXU=1.47, EFUY=0.77,time=ESRALI$Duration)

## ----plot, eval=FALSE---------------------------------------------------------
#  plot(U_t)

## ----plot_true_para, eval=TRUE,include=FALSE----------------------------------
ESRALI$ATE_observed<-ESRALI$rTAPP-ESRALI$TAPP
ESRALI$ATE_true<--1
Delta<-1/228
drift<-"adiff"
diffusion<-"sigmadiff"
mod<-setModel(drift=drift, diffusion=diffusion, state.var="ATE_observed", time.var = "Duration", solve.var = "ATE_observed",xinit = 0.05)
model<-setYuima(model=mod, data=setData(zoo(ESRALI$ATE_observed, order.by = ESRALI$Duration),delta=Delta))
fit<-qmle(model, start=list(adiff=0.0,sigmadiff=0.07),lower=list(adiff=-0.03,sigmadiff=-1),upper=list(adiff=0.03,sigmadiff=1))
U_t<-SDEconfounderYuima1d(fit, ATE=-1, EFXU=1.47, EFUY=0.77,time=ESRALI$Duration)
plot(U_t)

