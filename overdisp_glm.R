overdisp <- function(mod){
  Disp_par <- with(mod, deviance/df.residual)
  cat("Dispersion parameter is taken to be 1. The value for your model is", Disp_par)
}