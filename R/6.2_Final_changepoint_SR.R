#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para estimar puntos de quiebre     # 
# para el parámetro SR                                   #
#                                                        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# dependencies -------------------------------------------------------------
# remotes::install_github("qselmer/r4fish", force = T)

#remotes::install_github("twitter/BreakoutDetection")
require(lubridate)  ; require(readxl)    ; require(TropFishR)
require(strucchange); require(rpart)     ; require(rpart.plot); require(Rbeast)
require(mcp)        ; library(writexl)   ; library(tidyr)     ; library(dplyr)  
library(ggplot2)    ; library(tidyselect); library(tree)

source("R/functions.R")

# Directory -------------------------------------------------------------------------
sp    <- "anchoveta"
stock <- "nc"

cin_int   <- "output/data/"
cout_data <- "output/data/"
cout_fig  <- "output/figures/"
file_par  <- "R4_pars_selec_anc_temporada_logistic.xlsx"

grid    <- F
iniTime <- 1985
finTime <- 2024.75

# code --------------------------------------------------------------------

datos <- read_excel(paste0(cin_int, file_par))

datos <- datos[datos$fit_comment == "OK",]
datos <- datos[datos$Year >= 1996,]

datos$Year <- ifelse(datos$Temp == "I", 
                     datos$Year + 0.25, 
                     datos$Year + 0.75)

ivar <- 2
cat(c(rep(names(ts)[ivar], 10), rep("...", 10)))

#  init plot -------------------------------------------------------------------------
opar <- par(mfcol = c(2,2), mar = c(1,1,2,1.5), oma = c(2,1,1,1))
xcol <- c("red", "blue", "darkgreen")

x <- datos$SR
t_x <- datos$Year

listOut <- list();
ylim <- range(x)

## strucchange ------------------------------------------------------------------------

####  breakpoints~1-----------------------------------------------
bp_x <- breakpoints(x~t_x)
bp_x_RSS <- summary(bp_x)$RSS

breaks <- as.numeric(colnames(bp_x_RSS))
RSS <- bp_x_RSS["RSS", ]; BIC <- bp_x_RSS["BIC", ]
bpts_sum <- summary(bp_x)
opt_brks <- opt_bpts(BIC)
opt_brks <- 1
ci_x <- confint(bp_x, breaks = opt_brks)
plot(x, lwd = 2, las = 2, xaxt = "n", yaxt = "n", type = "p",  pch = 16, 
     cex = 0.75, ylim = ylim)
if(grid) abline(h = seq(0, max(x), 4), v = seq(1996, 2025, 5), lty = 1, col = "gray90", lwd = 0.75)
fun.axis(iniTime = iniTime, finTime = finTime)
box(); points(x, lwd = 2,  pch = 16, cex = 0.75)
lines(ci_x , length = 0.1, lwd = 1, col = xcol[3], lty = 1)
lines(bp_x, col = xcol[3], lty =1, lwd  = 2)

txt.t <- t_x[ci_x$confint[, 2]]

fm0 <- lm(x ~ 1); coef(fm0); 
fac <- breakfactor(bp_x, breaks = opt_brks)

fm1 <- lm(x ~ fac - 1); coef(fm1)
tsfm <- fitted(fm1)
# lines(ts(fitted(fm0), start = 1960), col = "red4", lwd = 2)
lines(t_x, col = "1",  lwd = 2, lty = 1); #plot(bp_x)
timesVar <- t_x[ci_x$confint[,2]]

##> listOut
dat = cbind(data.frame(time = t_x), tsfm)
names(dat) <- c("time", "breakpoints") 
listOut$breakpoints <- list(dat = dat, time = txt.t)

grouped_txt <- sapply(seq(1, length(txt.t), by = 2), function(i) {
  paste(txt.t[i:min(i+1, length(txt.t))], collapse = " ")
})

txt.t <- paste(grouped_txt, collapse = "\n")
mtext(text = txt.t, side = 3, adj = 0.95, line = -3, cex = 1,
      font = 1, col = xcol[1])
mtext(text = "1)", side = 3, line = -1.5, adj = 0.02)

## Rbeast ----------------------------------------------------------------------
out = beast(x, time= t_x, season='harmonic', deltat = "0.5y",
            deseasonalize = T, detrend = F,
            torder.minmax = c(0, 1),
            tcp.minmax = c(3, 10),
            tseg.min= NULL,
            mcmc.burnin = 500,
            mcmc.chains = 10,
            mcmc.thin = 5,
            mcmc.samples = 8000,
            mcmc.seed = 123,
            ci = T)

# función de interpolación
beast_idx_to_year <- function(idx, t_x) {
  idx_low  <- floor(idx)
  idx_high <- ceiling(idx)
  frac     <- idx - idx_low
  idx_low  <- pmax(1, pmin(idx_low,  length(t_x)))
  idx_high <- pmax(1, pmin(idx_high, length(t_x)))
  t_x[idx_low] + frac * (t_x[idx_high] - t_x[idx_low])
}

plot(t_x, x, lwd = 2, las = 2, xaxt = "n", yaxt = "n", type = "p",
     pch = 16, cex = 0.75, ylim = ylim)
fun.axis(iniTime = iniTime, finTime = finTime)
box(); lines(t_x, out$trend$Y, lwd = 2, pch = 16, cex = 0.75)
mtext(text = "2)", side = 3, line = -1.5, adj = 0.02)

par(new = T)
plot(t_x, out$trend$cpOccPr, type = "l", lwd = 1, lty = 3,
     axes = F, xlab = "", ylab = "", col = xcol[3], ylim = c(1, 0))
axis(4, las = 2, col = xcol[3], col.axis = xcol[3], labels = F)

# usar picos de cpOccPr como changepoints (probabilidad marginal posterior)
prob_thresh <- 0.14  # ajusta según criterio
prob_df <- data.frame(year = t_x, prob = out$trend$cpOccPr)

# detectar picos locales sobre el umbral
is_peak <- function(v) {
  n <- length(v)
  peaks <- rep(FALSE, n)
  for(i in 2:(n-1)){
    if(v[i] > v[i-1] & v[i] > v[i+1] & v[i] >= prob_thresh) peaks[i] <- TRUE
  }
  peaks
}
prob_df$is_peak <- is_peak(prob_df$prob)
txt.t <- prob_df$year[prob_df$is_peak] - 0.5

abline(v = txt.t, lty = 1, col = xcol[3], lwd = 2)

##> listOut
dat = cbind(data.frame(time = t_x), out$trend$Y)
names(dat) <- c("time", "Rbeast")
listOut$Rbeast <- list(dat = dat, time = txt.t)

if(length(txt.t) > 0){
  txt.t <- txt.t[!is.na(txt.t)]
  txt.t <- txt.t[order(txt.t)]
  grouped_txt <- sapply(seq(1, length(txt.t), by = 2), function(i) {
    paste(txt.t[i:min(i+1, length(txt.t))], collapse = " ")
  })
  txt.t <- paste(grouped_txt, collapse = "\n")
  mtext(text = txt.t, side = 3, adj = 0.95, line = -3, cex = 1, font = 1, col = xcol[1])
}

# mcp ---------------------------------------------------------------------
set.seed(42)
df = data.frame(time = t_x, y = x)
model = list(y ~ 1, 
             ~ 1)
fit = mcp(model, data = df, par_x = "time", iter = 10000, adapt = 5000,
          sample = "both")
sumFit <- summary(fit)
mccmPost <- fit$mcmc_post

plot(t_x, x, lwd = 2, las = 2, xaxt = "n",
     yaxt = "n", type = "p", pch = 16, cex = 0.75, ylim = ylim)
if(grid) abline(h = seq(0, max(x), 4), v = seq(1996, 2025, 5), lty = 1, col = "gray90", lwd = 0.75)
fun.axis(iniTime = iniTime, finTime = finTime)
mtext(text = "3)", side = 3, line = -1.5, adj = 0.02)

for(u in 1:100){
  ulines = fit$simulate(
    t_x,
    cp_1    = sumFit$mean[1],
    int_1   = sumFit$mean[2],
    int_2   = sumFit$mean[3],
    sigma_1 = sumFit$mean[4])
  lines(t_x, as.vector(ulines), type = "l", col = "gray70")
}
points(t_x, x, pch = 16, cex = 0.75)

tb <- sumFit[grepl(x = sumFit$name, pattern = "cp"), ]
txt.t <- sumFit$mean[grepl(x = sumFit$name, pattern = "cp")]
(txt.t)

abline(v = txt.t, col = xcol[3], lty = 1, lwd = 2)

for(u in 1:nrow(tb)){
  segments(x0 = tb$lower[u], y0 = 0.01, x1 = tb$upper[u], y1 = 0.01, col = xcol[3], lwd = 2)
  segments(x0 = tb$lower[u], y0 = -2,   x1 = tb$lower[u], y1 = 0.05, col = xcol[3], lwd = 2)
  segments(x0 = tb$upper[u], y0 = -2,   x1 = tb$upper[u], y1 = 0.05, col = xcol[3], lwd = 2)
}; box()

txt.t_num <- t_x[which.min(abs(t_x - sumFit$mean[grepl(x = sumFit$name, pattern = "cp")]))] - 0.5
timecpm  <- c(txt.t_num, t_x[length(t_x)])
timecpm2 <- c(t_x[1],    txt.t_num + 0.5)
umat <- cbind(timecpm2, timecpm)

ts_u <- NULL
for(u in 1:nrow(umat)){
  tmp   <- x[t_x >= umat[u,1] & t_x <= umat[u,2]]
  tmp_u <- rep(mean(tmp), length(tmp))
  ts_u  <- c(ts_u, tmp_u)
}
lines(t_x, ts_u, col = "1", lwd = 3)

###listOut
dat = cbind(data.frame(time = t_x), ts_u)
names(dat) <- c("time", "mcp")
listOut$mcp <- list(dat = dat, time = txt.t_num)  # guardar antes del paste

if(length(txt.t_num) > 0){
  txt.t <- txt.t_num[!is.na(txt.t_num)]
  txt.t <- txt.t[order(txt.t)]
  grouped_txt <- sapply(seq(1, length(txt.t), by = 2), function(i) {
    paste(txt.t[i:min(i+1, length(txt.t))], collapse = " ")
  })
  txt.t <- paste(grouped_txt, collapse = "\n")
  mtext(text = txt.t, side = 3, adj = 0.95, line = -3, cex = 1, font = 1, col = xcol[1])
}


## tree -------------------------------------------------------------------------
df <- data.frame(x = as.numeric(x), Year = t_x)
tree <- tree(x ~ Year, data = df)
tree_model <- rpart(x ~ Year, data = df)

plot(tree_model, compress = F, margin = 0.2, branch.col = "1",
     branch.lty = 1, branch.lwd = 1.5, uniform = T,
     ylim = c(-.60, 1.8), xlim = c(0, 7))
grid(lty = 1, col = "gray90", lwd = 0.75)
par(new = T)
plot(tree_model, compress = F, margin = 0.2, branch.col = "1",
     branch.lty = 1, branch.lwd = 1.5, uniform = T,
     ylim = c(-.60, 1.8), xlim = c(0, 7))
tree_model$frame$yval <- round(tree_model$frame$yval, 2)
text(tree_model, cex = 1.2, font = 1, col = "darkgreen", use.n = T)
mtext(text = "4)", side = 3, line = -1.5, adj = 0.02)
axis(2, at = seq(-0.5, 1.5, 0.5), labels = c(NA, seq(0, 1, 0.5), NA), tcl = -0.2)
axis(1, at = seq(0, 5, 1), labels = T, tcl = -0.4, cex.axis = 1.00)
box()
splits_raw <- sort(unique(tree_model$splits[, "index"]))

txt.t_num <- sapply(splits_raw, function(s) {
  candidatos <- t_x[t_x < s]
  candidatos[which.min(abs(candidatos - s))]
})
txt.t_num <- unique(txt.t_num)
cat("txt.t_num:", txt.t_num, "\n")
# deberia dar: 2001.75 2006.25 2016.75
timecpm  <- c(txt.t_num, t_x[length(t_x)])
timecpm2 <- c(t_x[1],    txt.t_num + 0.5)
umat <- cbind(timecpm2, timecpm)

ts_u <- NULL
for(u in 1:nrow(umat)){
  if(u == 1){
    tmp <- x[t_x >= umat[u,1] & t_x <  umat[u+1,1]]
  } else if(u == nrow(umat)){
    tmp <- x[t_x >= umat[u,1] & t_x <= umat[u,2]]
  } else {
    tmp <- x[t_x >= umat[u,1] & t_x <  umat[u+1,1]]
  }
  ts_u <- c(ts_u, rep(mean(tmp), length(tmp)))
}
cat("length t_x:", length(t_x), "| length ts_u:", length(ts_u), "\n")

###listOut
dat = cbind(data.frame(time = t_x), ts_u)
names(dat) <- c("time", "tree")
listOut$tree <- list(dat = dat, time = txt.t_num)

if(length(txt.t_num) > 0){
  txt.t <- txt.t_num[!is.na(txt.t_num)]
  txt.t <- txt.t[order(txt.t)]
  grouped_txt <- sapply(seq(1, length(txt.t), by = 2), function(i) {
    paste(txt.t[i:min(i+1, length(txt.t))], collapse = " ")
  })
  txt.t <- paste(grouped_txt, collapse = "\n")
  # mtext(text = txt.t, side = 3, adj = 0.95, line = -3, cex = 1, font = 1, col = xcol[1])
}
today <- lubridate::today()
mtext(text = txt.t, side = 3, adj = 0.95, line = -3, cex = 1, font = 1, col = xcol[1])

fileName = paste("ts-ChangePoints_SR", names(ts)[ivar], sep = "")
dev.copy(png, filename = file.path(cout_fig, paste0(fileName,".png")),
         width = 2500, height = 2000, res = 200)
dev.off()

# ============================================================
# EXPORTAR RESULTADOS PARA SCRIPT DE CHOW
# ============================================================

# 1. Serie ajustada de cada método (mismo largo que t_x)
df_fitted <- data.frame(
  time         = t_x,
  SR           = x,
  breakpoints  = listOut$breakpoints$dat$breakpoints,
  Rbeast       = listOut$Rbeast$dat$Rbeast,
  mcp          = listOut$mcp$dat$mcp,
  tree         = listOut$tree$dat$tree
)

# 2. Años de quiebre detectados por cada método
# (largo variable por método, se rellena con NA)
max_len <- 20  # suficiente para cualquier cantidad de breakpoints

pad <- function(v, n = max_len) c(v, rep(NA, n - length(v)))

df_breakpoints <- data.frame(
  cp_year             = pad(sort(unique(c(
    listOut$breakpoints$time,
    listOut$Rbeast$time,
    listOut$mcp$time,
    listOut$tree$time
  )))),
  bp_breakpoints      = pad(sort(listOut$breakpoints$time)),
  bp_Rbeast           = pad(sort(listOut$Rbeast$time)),
  bp_mcp              = pad(sort(listOut$mcp$time)),
  bp_tree             = pad(sort(listOut$tree$time))
)

# 3. Guardar
write_xlsx(
  list(
    fitted      = df_fitted,
    breakpoints = df_breakpoints
  ),
  file.path(cout_data, "resultados_changepoints_SR.xlsx")
)
message("Guardado: resultados_changepoints_SR.xlsx")
