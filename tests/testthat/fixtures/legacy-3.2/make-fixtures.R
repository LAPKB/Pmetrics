library(Pmetrics, lib.loc = Sys.getenv("LIB32"))
cat("Pmetrics", as.character(packageVersion("Pmetrics", lib.loc = Sys.getenv("LIB32"))), "\n")
out <- Sys.getenv("OUT")

dsl_num <- "
name = legacy_num
kind = ode
params = k, v
states = central
outputs = outeq_1
dx(central) = infusion(input_1) - k * central
out(outeq_1) = central / v ~ continuous()
"
m_dsl <- PM_model$from_dsl(dsl_num, pri = list(k = ab(0.01, 2), v = ab(1, 100)),
  err = list(proportional(1, c(0.1, 0, 0, 0), outeq = 1)), quiet = TRUE)
saveRDS(m_dsl, file.path(out, "dsl_model.rds"))

m_r <- PM_model$new(
  pri = list(k = ab(0.01, 2), v = ab(1, 100)),
  eqn = function() { dx[1] <- rateiv[1] - k * x[1] },
  out = function() { y[1] <- x[1] / v },
  err = list(proportional(1, c(0.1, 0, 0, 0))),
  quiet = TRUE
)
cat("R model dsl has prefix:", grepl("outeq_1", m_r$dsl), "\n")
saveRDS(m_r, file.path(out, "r_model.rds"))

dsl_named <- "
name = legacy_named
kind = ode
params = k, v
states = central
outputs = cp
dx(central) = infusion(input_1) - k * central
out(cp) = central / v ~ continuous()
"
m_named <- PM_model$from_dsl(dsl_named, pri = list(k = ab(0.01, 2), v = ab(1, 100)),
  err = list(cp = proportional(1, c(0.1, 0, 0, 0))), quiet = TRUE)
dat <- PM_data$new(data.frame(
  id = "1", time = c(0, 1, 2), evid = c(1L, 0L, 0L), dose = c(100, NA, NA),
  dur = c(1, NA, NA), input = c(1, NA, NA), out = c(NA, -1, -1), outeq = c(NA, "cp", "cp")
), quiet = TRUE)
sim <- PM_sim$new(poppar = data.frame(k = 0.5, v = 10), model = m_named, data = dat, quiet = TRUE)
cat("sim outeq class:", class(sim$data$obs$outeq), unique(sim$data$obs$outeq), "\n")
cat("sim data class:", class(sim$data), " has model:", inherits(sim$data$model, "PM_model"), "\n")
saveRDS(sim, file.path(out, "sim_named.rds"))
