# Replicate Chiu et al (2025) Figure 2

rm(list = ls())
getwd() # make sure it is in the root "replication" folder
source("code/supp_functions.R")

library(ggplot2)
library(panelView)
library(fect)
library(PanelMatch)
library(HonestDiDFEct)

df <- readRDS("rawdata/Grumbach_Sahn_2020_APSR.rds")
y <- "general_sharetotal_A_all"
d <- "cand_A_all"
f <- c("district_final", "cycle")
f_lut <- c("district_final", "cycle", "as.numeric(cycle):district_final")
clust <- "district_final"
time <- "cycle"
unit <- "district_final"
controls <- c("cand_H_all", "cand_B_all")
controls_a <- c("cand_H_all", "cand_B_all", "as.numeric(cycle):district_final")
x <- c(d, controls)
class(df[,unit])
class(df[,time])

formula <- as.formula(paste(y, "~", d, "+", paste(controls, collapse = "+")))
formula




############## Estimation #################

######### FEct ##########

# gap plot
out.fe <- fect(Y = y, D = d, X = controls, index = c(unit, time), data = df, method = "fe", 
  force = "two-way", se = TRUE, parallel = TRUE, nboots = 1000)

# placebo test
out.fe.p <- fect(Y = y, D = d, X = controls, data = df, index = c(unit, time),
  force = "two-way", method = "fe", CV = FALSE, parallel = TRUE, se = TRUE, 
  nboots = 1000, placeboTest = TRUE, placebo.period = c(-2, 0))

# carryover test
out.fe.c <- fect(Y = y, D = d, X = controls, data = df, index = c(unit, time),
   force = "two-way", parallel = TRUE, se = TRUE, CV = FALSE, nboots = 1000, 
   carryoverTest = TRUE, carryover.period = c(1, 3))

######### TWEF ##########

# the following functions are sourced from the file "code/supp_functions.R"
data.twfe <- data.preprocess(data=df,Y=y,D=d,X=controls,
                             index = f, cluster = f[1],drop.start.treat = TRUE)
twfe.dynamic.data <- twfe.dynamic.coef(data = data.twfe, Y=y,D=d,
                                       X = controls, index = f,cluster = f[1])
twfe.dynamic.data[,c(3,4,5)] <- NULL

######### PanelMatch ##########

data.use <- data.preprocess(data=df,Y=y,D=d,X=controls,
                            index = f, cluster = f[1])
pm.result <- pm.coef(data = data.use, Y=y, D=d, X = controls, index = f,
                     lag = 6, lead = 0,match.missing = FALSE)

######### Honest DID for FEct ##########

T.pre.p <- 3
T.post.p <- 1
index.p <- which(out.fe.p$time%in%c(-2:2))
beta.fe.p <- out.fe.p$est.att[index.p,1]
vcov.fe.p <- out.fe.p$att.vcov[index.p,index.p]
honest.fect.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.fe.p,
                                                                        sigma = vcov.fe.p,
                                                                        numPrePeriods = 3,
                                                                        numPostPeriods = 2,
                                                                        l_vec = c(1,0),
                                                                        Mbarvec = c(0,0.25,0.5,0.75,1))

original.fect.p <- constructOriginalCS(betahat = beta.fe.p,
                                       sigma = vcov.fe.p,
                                       numPrePeriods = 3,
                                       numPostPeriods = 2,
                                       l_vec = c(1,0))

#           $$\            $$\     
#           $$ |           $$ |    
#  $$$$$$\  $$ | $$$$$$\ $$$$$$\   
# $$  __$$\ $$ |$$  __$$\\_$$  _|  
# $$ /  $$ |$$ |$$ /  $$ | $$ |    
# $$ |  $$ |$$ |$$ |  $$ | $$ |$$\ 
# $$$$$$$  |$$ |\$$$$$$  | \$$$$  |
# $$  ____/ \__| \______/   \____/ 
# $$ |                             
# $$ |                             
# \__|                             

#############################
## Comparson of Estimates
#############################

df <- readRDS("rawdata/Grumbach_Sahn_2020_APSR.rds")
y <- "general_sharetotal_A_all"
d <- "cand_A_all"
f <- c("district_final", "cycle")
f_lut <- c("district_final", "cycle", "as.numeric(cycle):district_final")
clust <- "district_final"
time <- "cycle"
unit <- "district_final"
controls <- c("cand_H_all", "cand_B_all")
# replicate the original result
sol <- feols(general_sharetotal_A_all~cand_A_all+cand_H_all+cand_B_all|district_final+cycle,
             data = df,cluster = "district_final")
est <- sol$coeftable[1,]
est.out <- matrix(NA,nrow=1,ncol = 7)
est.out[1,1] <- est[1]
est.out[1,2] <- est[2]
est.out[1,3] <- est[1] - 1.96*est[2]
est.out[1,4] <- est[1] + 1.96*est[2]
est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
colnames(est.out) <- c("estimate", "se", "lb", "ub", "se.boot", "lb.boot", "ub.boot")
report.est <- matrix(c(est.out[1, 1], rep(NA, 3), est.out[1, 2:4]), nrow = 1, ncol = 7) 
data.use <- data.preprocess(data=df, Y=y, D=d, X=controls, index = f, cluster = f[1])

twfe.point.est <- twfe.point.coef(data=data.use,Y=y,D=d,
                                  X=controls,index = f, cluster = f[1])
twfe.point.est[1, 2:4] <- NA
fect.point.est <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f)
fect.est <- fect.point.est$point

output_list <- list(report.est, twfe.point.est, pm.result$point, fect.est)
output_list
name_list <- c("Reported", "TWFE", "PanelMatch", "FEct")
g <- point_compare(output_list,name_list, ylim = c(-0.1,0.25),xlim = c(0.5,4.5))
g <- g$g
ggsave(g, file = "graphs/_main/fig2_compare.pdf", height = 4, width = 4)

#############################
# plot TWFE event-study plot 
#############################

p.twfe <- esplot(twfe.dynamic.data, Period = "T",Estimate = 'estimate',
                 CI.lower = 'lb.boot',CI.upper = 'ub.boot',
                 xlim = c(-12, 1), ylim = c(-0.1, 0.25), 
                   xlab = "Election Cycle  Since An Asian Candidate Ran", 
                   ylab = "Effect on Share of Asian Contribution",
                   main = "")
ggsave(p.twfe, file = "graphs/_main/fig2_twfe.pdf", height = 5, width = 5)

#############################
# plot PanelMatch
#############################

p.pm <- get_plot(pm.result$dynamic,xlim = c(-5,2),ylim = c(-0.1, 0.25),main = NULL,
  xlab = "Election Cycle  Since No Asian Candidate Ran ", 
  ylab = "Effect on Share of Asian Contribution")
ggsave(p.pm, file = "graphs/_main/fig2_pmatch.pdf", height = 4, width = 4)

#############################
# plot FEct event-study plot 
#############################

p <- plot(out.fe, xlim = c(-12, 1), ylim = c(-0.1, 0.25), 
  show.points = TRUE, stats = c("F.p"), main = "",
  xlab = "Election Cycle Since An Asian Candidate Ran", 
  ylab = "Effect on Share of Asian Contribution")
ggsave(p, file = "graphs/_main/fig2_fect.pdf", height = 5, width = 5)

#############################
# plot placebo test + honest DID
#############################

honest.fect.p <- as.data.frame(honest.fect.p)
honest.fect.p$method <- 'FEct (Placebo)'
honest.fect.p$est <- beta.fe.p[4]
honest.fect.p$post <- 1
original.fect.p <- as.data.frame(original.fect.p)
original.fect.p$post <- 1
original.fect.p$est <- beta.fe.p[4]
p.fect.p <- plot(out.fe.p,main = "",
                 ylab = "Effect on Share of Asian Contribution",
                 xlab = "Election Cycle Since An Asian Candidate Ran",
                 xlim = c(-12,1),  stats = "placebo.p",cex.lab = 1,
                 ylim = c(-0.1,0.25))
p.fect.p <- p.fect.p + 
  geom_linerange(aes(x=post + 0.25, ymin=lb,ymax=ub), data = honest.fect.p[which(honest.fect.p$Mbar==0.5),],
                 color = 'maroon1', lwd = 1.2)
p.fect.p <- p.fect.p + 
  geom_linerange(aes(x=post + 0.25, ymin=lb,ymax=ub), data = honest.fect.p[which(honest.fect.p$Mbar==0.0),],
                 color = '#228B22', lwd = 1.2)
p.fect.p <- p.fect.p + geom_pointrange(aes(x=post,ymin=lb,ymax=ub, y =est),
                                       data = original.fect.p,color = 'black',lwd = 1.2)
ggsave(p.fect.p, file = "graphs/_main/fig2_placebo_honest.pdf", height = 5, width = 5)

#############################
# plot carryover test
#############################

p <- plot(out.fe.c, xlim = c(-2, 10), ylim = c(-0.1, 0.25),
          xlab = "Election Cycle  Since No Asian Candidate Ran ", 
          ylab = "Effect on Share of Asian Contribution",
          main = "", stats = c("carryover.p"))
ggsave(p, file = "graphs/_main/fig2_carryover.pdf", height = 5, width = 5)







