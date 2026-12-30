# Run with Rscript --vanilla analysis/fit_subject_215.R from MW_project_code.
root <- getwd()
out <- file.path(root, "subject_215_DDM")
dir.create(out, showWarnings = FALSE)
setwd("../SART_GNG")
source("dmc/dmc.R")
load_model("DDM", "ddm_gng.R")

# Reuse only the model and prior definitions in the supplied notebook.
doc <- readLines("GNG_Model_Louisa_DEFInE_data.Rmd", warn = FALSE)
start <- grep("^model <- model.dmc", doc)
stopifnot(length(start) == 1)
end <- min(which(seq_along(doc) > start & trimws(doc) == "```"))
eval(parse(text = doc[start:(end - 1)]))

id <- "subject_215"
raw <- read.csv(file.path(root, "data/MW_r2.csv"))
raw <- subset(raw, participant == id & (is.na(RT) | RT >= .2))
cases <- c("before_on_task", "after_on_task", "after_off_task_exploratory")
fit_one <- function(i) {
  key <- cases[i]
  phase <- if (i == 1) "before" else "after"
  z <- subset(raw, intervention == phase & MW_label == as.integer(i == 3))
  d <- data.frame(s=z$participant, S=ifelse(z$condition=="space", "go", "ng"),
                  R=ifelse(is.na(z$RT), "TO", "RESP"), RT=round(z$RT, 3))
  if (i <= 2) {
    actual <- subset(read.csv(paste0("sart_", key, "_stats.csv")), s == id)
    rownames(actual) <- NULL
    stopifnot(identical(actual, d))
    d <- actual
  }
  stopifnot(nrow(d)==c(221,194,43)[i], all(d$s==id))
  cat("\n", key, nrow(d), "trials\n")
  print(table(d$S,d$R))
  d$S <- factor(d$S, levels=c("ng","go"))
  d$R <- factor(d$R, levels=c("TO","RESP"))
  dm <- data.model.dmc(d[c("S","R","RT")], model)
  set.seed(21500+i)
  initial <- samples.dmc(nmc=120, p.prior=p.prior, data=dm, thin=5)
  warm <- run.unstuck.dmc(initial, p.migrate=.05, report=100)
  fit <- run.converge.dmc(samples.dmc(nmc=100, samples=warm, thin=5),
                          nmc=100, report=100, verbose=TRUE)
  saveRDS(fit, file.path(out, paste0(key, ".rds")))
  diag <- gelman.diag.dmc(fit)
  est <- summary.dmc(fit)
  nm <- c("a","v.go","v.ng","z","t0","st0")
  stats <- data.frame(subject=id, phase=phase, state=if (i==3) "off-task" else "on-task",
                      trials=nrow(d), go=sum(d$S=="go"), no_go=sum(d$S=="ng"),
                      parameter=nm, mean=est$statistics[nm,"Mean"],
                      lower=est$quantiles[nm,1], upper=est$quantiles[nm,5],
                      Rhat=diag$psrf[nm,1], ESS=effectiveSize.dmc(fit)[nm],
                      MPSRF=diag$mpsrf)
  print(stats)
  write.csv(stats, file.path(out,paste0(key,"_diagnostics.csv")),row.names=FALSE)
  if (!is.finite(diag$mpsrf) || diag$mpsrf > 1.1) stop("Check convergence: ",key)
  row <- data.frame(subject=id, t(setNames(stats$mean,nm)))
  write.csv(row, file.path(out,paste0(key,"_subject_215.csv")),row.names=FALSE)
  stats
}
results <- parallel::mclapply(seq_along(cases), fit_one, mc.cores=3)
stopifnot(all(vapply(results,is.data.frame,logical(1))))
write.csv(do.call(rbind,results), file.path(out,"subject_215_diagnostics.csv"), row.names=FALSE)
