# Wrapper to run Bischof_Wagner_2019.R standalone
setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")

# Capture output
sink("bischof_output.txt", split = TRUE)

cat("=== Starting Bischof & Wagner 2019 Replication ===\n\n")

set.seed(1346)

# Source helper functions
cat("Loading helper functions...\n")
source("code/supp_functions.R")
source("code/supp_bacon.R")

# Load data
cat("\n=== Loading Data ===\n")
df <- readRDS("rawdata//Bischof_Wagner_2019_AJPS.rds")
cat("Data dimensions:", dim(df), "\n")
cat("Column names:", paste(names(df), collapse=", "), "\n")

y <- "polarization"
d <- "rtreatment"
unit <- "country"
time <- "year"
f_paper <- c("country","decade")
f <- c("country", "year")
clust <- "country"
controls <- c()

df[[unit]] <- as.numeric(as.factor(as.character(df[[unit]])))
df[[f[2]]] <- as.numeric(as.factor(df[[f[2]]]))

cat("\nNumber of units:", length(unique(df[[unit]])), "\n")
cat("Number of time periods:", length(unique(df[[f[2]]])), "\n")
cat("Treatment variable summary:\n")
print(table(df[[d]]))

# ---- TWFE regression (main reported result) ----
cat("\n=== TWFE Regression (feols) ===\n")
sol <- feols(polarization ~ rtreatment | country + decade, data = df, cluster = "country")
print(summary(sol))

est <- sol$coeftable[1,]
est.out <- matrix(NA, nrow=1, ncol=7)
est.out[1,1] <- est[1]
est.out[1,2] <- est[2]
est.out[1,3] <- est[1] - 1.96*est[2]
est.out[1,4] <- est[1] + 1.96*est[2]
est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
report.est <- est.out

cat("\n=== Reported Estimate ===\n")
print(report.est)

# ---- Pre-process data ----
cat("\n=== Pre-processing Data ===\n")
data.use <- data.preprocess(data=df, Y=y, D=d, X=controls, index=f, cluster=f[1])

# ---- Point estimates from different estimators ----
cat("\n=== TWFE Point Estimate (original data) ===\n")
twfe.point.est <- tryCatch(twfe.point.coef(data=df, Y=y, D=d, X=controls, index=f, cluster=f[1]),
                            error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
print(twfe.point.est)

cat("\n=== TWFE Point Estimate (pre-processed data) ===\n")
twfe.point.est.2 <- tryCatch(twfe.point.coef(data=data.use, Y=y, D=d, X=controls, index=f, cluster=f[1]),
                              error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
print(twfe.point.est.2)

cat("\n=== Sun & Abraham Point Estimate ===\n")
sa.point.est <- tryCatch(sa.point.coef(data=data.use, Y=y, D=d, X=controls, index=f, cluster=f[1]),
                          error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
print(sa.point.est)

cat("\n=== Stacked DID Point Estimate ===\n")
stack.point.est <- tryCatch(stack.point.coef(data=data.use, Y=y, D=d, X=controls, index=f, cluster=f[1]),
                             error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
print(stack.point.est)

cat("\n=== Callaway & Sant'anna (Not Yet Treated) ===\n")
cs.point.notyet.est <- tryCatch(cs.point.coef(data=data.use, Y=y, D=d, X=controls, index=f,
                                      cluster=f[1], control_group='notyettreated', boot=FALSE),
                                error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
print(cs.point.notyet.est)

cat("\n=== Callaway & Sant'anna (Never Treated) ===\n")
cs.point.nevertreat.est <- tryCatch(cs.point.coef(data=data.use, Y=y, D=d, X=controls, index=f,
                                          cluster=f[1], control_group='nevertreated', boot=FALSE),
                                    error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
print(cs.point.nevertreat.est)

cat("\n=== DID_M Point Estimate ===\n")
didm.est <- tryCatch(get.didm.boot.results(data=data.use, Y=y, D=d, placebo=0, nboots=200,
                                   X=controls, id=f[1], time=f[2]),
                     error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
didm.point.est <- if(!is.null(didm.est)) didm.est$point else NULL
print(didm.point.est)

cat("\n=== FEct Point Estimate ===\n")
fect.point.est.full <- tryCatch(fect.coef(data=data.use, Y=y, D=d, X=controls, index=f),
                                error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
fect.point.est <- if(!is.null(fect.point.est.full)) fect.point.est.full$point else NULL
print(fect.point.est)

# ---- Summary comparison ----
cat("\n=== COMPARISON OF ALL POINT ESTIMATES ===\n")
output_list <- list(report.est, twfe.point.est, twfe.point.est.2, sa.point.est,
                    stack.point.est, cs.point.notyet.est, cs.point.nevertreat.est,
                    didm.point.est, fect.point.est)
name_list <- c("Reported","Replicated","TWFE","Sun&Abraham","Stacked DID",
               "CS (NotYet)","CS (Never)","DID_M","FEct")

for(i in seq_along(output_list)) {
  cat(sprintf("\n--- %s ---\n", name_list[i]))
  print(output_list[[i]])
}

# ---- Dynamic/Event-study estimates ----
cat("\n=== Dynamic TWFE ===\n")
twfe.result <- tryCatch(twfe.dynamic.coef(data=data.use, Y=y, D=d, X=controls, index=f, cluster=f[1]),
                        error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(twfe.result)) { cat("Coefficients:\n"); print(head(twfe.result, 10)) }

cat("\n=== Dynamic Sun & Abraham ===\n")
sa.result <- tryCatch(sa.dynamic.coef(data=data.use, Y=y, D=d, X=controls, index=f, cluster=f[1]),
                      error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(sa.result)) { cat("Coefficients:\n"); print(head(sa.result, 10)) }

cat("\n=== Dynamic Stacked DID ===\n")
stack.result <- tryCatch(stack.dynamic.coef(data=data.use, Y=y, D=d, X=controls, index=f, cluster=f[1]),
                         error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(stack.result)) { cat("Coefficients:\n"); print(head(stack.result, 10)) }

cat("\n=== Dynamic CS (Not Yet Treated) ===\n")
cs.result.1 <- tryCatch(cs.dynamic.coef(data=data.use, Y=y, D=d, X=controls, index=f,
                                cluster=f[1], control_group='notyettreated',
                                base_period='universal', boot=FALSE),
                        error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(cs.result.1)) { cat("Coefficients:\n"); print(head(cs.result.1, 10)) }

cat("\n=== Dynamic CS (Never Treated) ===\n")
cs.result.2 <- tryCatch(cs.dynamic.coef(data=data.use, Y=y, D=d, X=controls, index=f,
                                cluster=f[1], control_group='nevertreated',
                                base_period='universal', boot=FALSE),
                        error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(cs.result.2)) { cat("Coefficients:\n"); print(head(cs.result.2, 10)) }

cat("\n=== Dynamic DID_M ===\n")
didm.est.dyn <- tryCatch(get.didm.results(data=data.use, Y=y, D=d, X=controls, id=f[1], time=f[2]),
                         error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(didm.est.dyn)) {
  didm.dynamic.est <- didm.est.dyn$dynamic
  cat("Coefficients:\n"); print(head(didm.dynamic.est, 10))
}

cat("\n=== FEct Dynamic ===\n")
fect.result <- tryCatch(fect.coef(data=data.use, Y=y, D=d, X=controls, index=f),
                        error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(fect.result)) { cat("Coefficients:\n"); print(head(fect.result$dynamic, 10)) }

cat("\n=== PanelMatch ===\n")
pm.result <- tryCatch(pm.coef(data=data.use, Y=y, D=d, X=controls, index=f, lag=5, lead=4),
                      error=function(e) { cat("ERROR:", e$message, "\n"); NULL })
if(!is.null(pm.result)) { cat("Coefficients:\n"); print(head(pm.result$dynamic, 10)) }

# ---- Placebo test ----
cat("\n=== FEct Placebo Test ===\n")
out.fect <- if(!is.null(fect.result)) fect.result$out else NULL
out.fect.placebo <- tryCatch(fect(data=data.use, Y=y, D=d, X=controls, index=f,
                          placeboTest=TRUE, placebo.period=c(-2,0), se=1),
                             error=function(e) { cat("ERROR:", e$message, "\n"); NULL })

# ---- Summary statistics ----
cat("\n=== Summary Statistics ===\n")
df2 <- df[complete.cases(df[,c(d,f,y,controls)]),]
unit.mean <- aggregate(df2[,d], list(df2[,unit]), FUN=mean)
n.unit <- dim(unit.mean)[1]
n.control <- sum(unit.mean[,2]==0)
n.always <- sum(unit.mean[,2]==1)
n.obs <- dim(df2)[1]
obs.always <- dim(df2[which(df2[,unit] %in% unit.mean[which(unit.mean[,2]==1),1]),])[1]
obs.control <- dim(df2[which(df2[,unit] %in% unit.mean[which(unit.mean[,2]==0),1]),])[1]

cat("Number of units:", n.unit, "\n")
cat("Pure control units:", n.control, "\n")
cat("Always treated units:", n.always, "\n")
cat("Number of observations:", n.obs, "\n")
cat("Obs from always treated:", obs.always, "\n")
cat("Obs from pure controls:", obs.control, "\n")

# ---- Pre-trend tests ----
if(!is.null(out.fect) && !is.null(out.fect.placebo)) {
  cat("\n=== Pre-trend and Diagnostic Tests ===\n")
  test.out <- tryCatch({
    rbind(
      round((plot(out.fect, stats = c("F.p"), pre.periods = c(-6,0), return.test = TRUE))$test.out$f.p, digits = 3),
      round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-6,0),
                 return.test = TRUE)$test.out$tost.equiv.p, digits = 3),
      round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-6,0),
                 tost.threshold = out.fect$att.avg, return.test = TRUE)$test.out$tost.equiv.p, digits = 3),
      round(out.fect.placebo$test.out$placebo.p, digits = 3),
      NA
    )
  }, error=function(e) { cat("ERROR in tests:", e$message, "\n"); NULL })

  if(!is.null(test.out)) {
    rownames(test.out) <- c("F test", "Equivalence test (default)",
                             "Equivalence test (threshold=ATT)", "Placebo test",
                             "Carryover effect test")
    colnames(test.out) <- c("p-value")
    print(test.out, digits = 3)
  }
}

cat("\n=== DONE ===\n")
sink()
