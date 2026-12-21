## Synthetic single-dose oral data (1-compartment) with nominal times, in
## NONMEM-style format. `modify` can be used to change the PK data of a subject.
make_check_nca_data <- function(n = 3, times = c(0, 0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6, 8, 12, 16, 24)) {
  ka <- 2
  k <- c(0.25, 0.3, 0.35, 0.28, 0.32)[seq_len(n)]
  conc <- do.call(rbind, lapply(seq_len(n), function(i) {
    dv <- 100 / 20 * ka / (ka - k[i]) * (exp(-k[i] * times) - exp(-ka * times))
    data.frame(ID = i, TIME = times, NTIME = times, DV = dv, AMT = 0, EVID = 0)
  }))
  dose <- data.frame(ID = seq_len(n), TIME = 0, NTIME = 0, DV = 0, AMT = 100, EVID = 1)
  d <- rbind(dose, conc)
  d[order(d$ID, d$TIME, -d$EVID), ]
}
dict_check_nca <- list(
  subject_id = "ID", time = "TIME", conc = "DV", dose = "AMT", time_nominal = "NTIME"
)
