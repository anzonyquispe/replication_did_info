## =========================================================
## Trounstine_2020
## R code extracted from Rmd replication file
## =========================================================

## ---- chunk-1 ----
knitr::opts_knit$set(root.dir = dirname(dirname(getwd())))

## ---- chunk-2 ----
set.seed(1346)
source("code/supp_functions.R")
source("code/supp_bacon.R")

## ---- chunk-3 ----
knitr::opts_chunk$set(echo=FALSE)

## ---- trounstine1 ----
df <- readRDS("rawdata//Trounstine_2020_APSR.rds")


y <- "pctnhwht_cityi"
d <- "fairhousingimp_v1"
unit <- "geo_id2"
time <- "year"
f <- c("geo_id2", "year")
f_paper<- c("geo_id2", "year")
f_lut<- c("year","geo_id2","as.factor(geo_id2):as.numeric(t)")
clust <- "geo_id2"
controls <- c()
df[[unit]] <- as.numeric(factor(df[[unit]]))
df[[time]] <- as.numeric(factor(df[[time]]))

#View the outcome
p.treatment <- panelview(Y=y, D=d, X=controls, index = f, data = df, xlab = "Time Period", ylab = "Unit",axis.lab.gap=c(3,10), display.all = TRUE,
          gridOff = TRUE, by.timing = TRUE, cex.legend=5, cex.axis= 5, cex.main = 10, cex.lab = 5)

## ---- trounstine2 ----
#View the outcome
p.outcome <- panelview(Y=y, D=d, X=controls, index=f, data=df, type="outcome", main="", 
                  ylab="City whiteness", by.cohort=TRUE, 
                  cex.legend=3, cex.lab=3, cex.main.sub = 6)

## ---- trounstine3 ----
sol <- feols(pctnhwht_cityi~fairhousingimp_v1|geo_id2+year,
             data = df,cluster = "geo_id2")
summary(sol)

## ---- trounstine3.output ----
est <- sol$coeftable[1,]
est.out <- matrix(NA,nrow=1,ncol = 7)
est.out[1,1] <- est[1]
est.out[1,2] <- est[2]
est.out[1,3] <- est[1] - 1.96*est[2]
est.out[1,4] <- est[1] + 1.96*est[2]
est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
report.est <- est.out

## ---- trounstine.bacon ----
df.bacon <- df[complete.cases(df[,c(y,d,f)]),]
bacon_plot <- get_bacon(data = df.bacon,Y=y,D=d,index=f)
ggsave(bacon_plot,filename = "graphs/bacon/trounstine_bacon.pdf",width = 7,height = 5)
bacon_plot

## ---- trounstine.bacon1 ----


## ---- trounstine.pre.process ----
data.use <- data.preprocess(data=df,Y=y,D=d,X=controls,
                            index = f, cluster = f[1],drop.period = T)

## ---- trounstine.point.twfe1 ----
twfe.point.est <- twfe.point.coef(data=df,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- trounstine.point.twfe2 ----
twfe.point.est.2 <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- trounstine.point.sa ----
sa.point.est <- sa.point.coef(data=data.use,Y=y,D=d,X=controls,
                              index = f, cluster = f[1],boot=FALSE)

## ---- trounstine.point.stack ----
stack.point.est <- stack.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, 
                                    cluster = f[1],boot=FALSE)

## ---- trounstine.point.cs1 ----
cs.point.notyet.est <- cs.point.coef(data=data.use,Y=y,D=d,
                                     X=controls,index = f, 
                                     cluster = f[1],boot = FALSE)

## ---- trounstine.point.cs2 ----
cs.point.nevertreat.est <- cs.point.coef(data=data.use,Y=y,D=d,
                                         X=controls,index = f, cluster = f[1],
                                         control_group = 'nevertreated',boot = FALSE)

## ---- trounstine.point.didm ----
didm.est <- get.didm.results(data=data.use,Y=y,D=d,
                                  placebo = 0,
                             X = controls,id = f[1],time = f[2])
didm.point.est <- didm.est$point

## ---- trounstine.point.fect ----
fect.point.est <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f)
fect.point.est <- fect.point.est$point

## ---- trounstine.point.compare ----
output_list <- list(report.est,twfe.point.est,twfe.point.est.2,sa.point.est,stack.point.est,cs.point.notyet.est,cs.point.nevertreat.est,didm.point.est,fect.point.est)

name_list <- c("Reported","Replicated","TWFE","Sun&Abraham","Stacked\nDID","Callaway\nSant'anna \n(NotYet)","Callaway\nSant'anna \n(Never)","DID_M","FEct")
g <- point_compare(output_list,name_list,ylim = c(-0.1,0.02),xlim = c(0.5,9.5))

## ---- trounstine.point.compare.save ----
tosave <- g[['data']]

save(tosave,file = "./output//estimates//trounstine.RData")

## ---- trounstine.twfe.LDV ----
twfe.point.est.LDV <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,
                                      index = f, cluster = f[1],LDV = 1)

## ---- trounstine.twfe.ULT ----
twfe.point.est.ULT <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,
                                      index = f, cluster = f[1],ULT = 1)

## ---- trounstine.fect.LDV ----
fect.point.est.LDV <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f,LDV = 1)
fect.point.est.LDV <- fect.point.est.LDV$point

## ---- trounstine.fect.ULT ----
fect.point.est.ULT <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f,ULT = 1, parallel = FALSE)
fect.point.est.ULT <- fect.point.est.ULT$point

## ---- trounstine.dynamic.twfe ----
data.use <- data.preprocess(data=df,Y=y,D=d,X=controls,
                            index = f, cluster = f[1],drop.period = T)
twfe.result <- twfe.dynamic.coef(data = data.use, Y=y,D=d,
                                 X = controls, index = f,cluster = f[1])

## ---- trounstine.dynamic.twfe.ULT ----
twfe.result.ULT <- twfe.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,cluster = f[1],ULT = TRUE)

## ---- trounstine.dynamic.sa ----
sa.result <- sa.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                             index = f,cluster = f[1],boot = FALSE)

## ---- trounstine.dynamic.stack ----
stack.result <- stack.dynamic.coef(data = data.use, Y=y,D=d,
                                   X = controls, index = f,cluster = f[1],boot = FALSE)

## ---- trounstine.dynamic.cs1 ----
cs.result.1 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,base_period = 'universal',
                               cluster = f[1],control_group = 'notyettreated',boot = FALSE)

## ---- trounstine.dynamic.cs2 ----
cs.result.2 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,base_period = 'universal',
                               cluster = f[1],control_group = 'nevertreated',boot = FALSE)

## ---- trounstine.dynamic.didm ----
didm.est <- get.didm.results(data=data.use,Y=y,D=d,
                             X = controls,id = f[1],time = f[2])
didm.dynamic.est <- didm.est$dynamic

## ---- trounstine.dynamic.fect ----
fect.result <- fect.coef(data = data.use, 
                         Y=y,D=d,X = controls, index = f)

## ---- trounstine.dynamic.fect.ULT ----
fect.result.ULT <- fect.coef(data = data.use, Y=y,D=d,X = controls, index = f, ULT = 1,parallel = FALSE)

## ---- trounstine.dynamic.pm ----
pm.result <- pm.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 4, lead = 2)

## ---- trounstine.dynamic.balance ----
fect.balance <- fect.balance.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 4, lead = 2)

## ---- trounstine.dynamic.plot ----
ylim <- c(-0.12, 0.15)
ylim1 <- c(-0.12, 0.3)
xlim <- c(-33,9)
p.twfe <- get_plot(twfe.result,xlim = xlim,ylim = ylim,main = "TWFE")
p.twfe.ult <- get_plot(twfe.result.ULT,xlim = xlim,ylim = ylim1,main = "TWFE+ULT")
p.sa <- get_plot(sa.result,xlim = xlim,ylim = ylim,main = "Sun&Abraham")
p.stack <- get_plot(stack.result,xlim = xlim,ylim = ylim,main = "Stack DID")
p.cs.1 <- get_plot(cs.result.1,xlim = xlim,ylim = ylim,main = "Callaway&Sant'anna \n(Not Yet Treated)")
p.cs.2 <- get_plot(cs.result.2,xlim = xlim,ylim = ylim,main = "Callaway&Sant'anna \n(Never Treated)")
p.didm <- get_plot(didm.dynamic.est,xlim = xlim,ylim = ylim,main = "DID_M")
p.fect <- get_plot(fect.result$dynamic,xlim = xlim,ylim = ylim,main = "FEct")
p.fect.ULT <- get_plot(fect.result.ULT$dynamic,xlim = xlim,ylim = ylim1,main = "FEct+ULT")
p.pm <- get_plot(pm.result$dynamic,xlim = c(-4,4),ylim = c(-0.08, 0.05),main = "PanelMatch",color_use = 'black')
p.balance <- get_plot(fect.balance$dynamic,xlim = c(-4,4),ylim = c(-0.08, 0.05),main = "Fect (Balance)")

## ---- trounstine.dynamic.plot2 ----
p.twfe + p.fect

## ---- trounstine.dynamic.plot3 ----
p.stack + p.sa

## ---- trounstine.dynamic.plot4 ----
p.cs.1 + p.cs.2

## ---- trounstine.dynamic.plot5 ----
p.didm + patchwork::plot_spacer()

## ---- trounstine.dynamic.balance.2 ----
p.pm

## ---- trounstine.dynamic.placebo ----
out.fect <- fect.result$out
out.fect.placebo <- fect(data = data.use, Y = y, D = d, 
                         X = controls, index = f, placeboTest = T, placebo.period = c(-2,0), se = 1)

## ---- trounstine.dynamic.placebo.compare ----
xlim <- c(-33,9)
g.fect <- plot(out.fect,ylim = ylim,xlim = xlim, ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5) 
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = ylim,xlim = xlim, ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5)
g.placebo

## ---- trounstine.dynamic.placebo.compare2 ----
xlim <- c(-33,9)
g.fect <- plot(out.fect,ylim = ylim,xlim = xlim, ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "",stats = "none",stats.labs = "p-value",cex.text = 1.6,pre.periods = c(-33,0)) 
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = ylim,xlim = xlim, ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "")

## ---- trounstine.dynamic.save ----
index <- "trounstine"
size <- 5
try(ggsave(p.treatment,filename = paste0("graphs/panelview_treatment/",index,"_pv_tr.png"),width = size,height = size),silent = T)
try(ggsave(p.outcome,filename = paste0("graphs/panelview_outcome/",index,"_pv_outcome.png"),width = size,height = size),silent = T)
try(ggsave(p.twfe,filename = paste0("graphs/twfe/",index,"_twfe.png"),width = size,height = size),silent = T)
try(ggsave(p.fect,filename = paste0("graphs/fect/",index,"_fect.png"),width = size,height = size),silent = T)
try(ggsave(g.fect,filename = paste0("graphs/fect_entry/",index,"_fect_entry.png"),width = size,height = size),silent = T)
try(ggsave(g.fect.exit,filename = paste0("graphs/fect_exit/",index,"_fect_exit.png"),width = size,height = size),silent = T)
try(ggsave(g.placebo,filename = paste0("graphs/placebo/",index,"_placebo.png"),width = size,height = size),silent = T)
try(ggsave(g.carryover,filename = paste0("graphs/carryover/",index,"_carryover.png"),width = size,height = size),silent = T)
try(ggsave(p.balance,filename = paste0("graphs/fect_balance/",index,"_fect_balance.png"),width = size,height = size),silent = T)
try(ggsave(p.pm,filename = paste0("graphs/panelmatch/",index,"_pm.png"),width = size,height = size),silent = T)

try(ggsave(p.sa,filename = paste0("graphs/iw/",index,"_iw.png"),width = size,height = size),silent = T)
try(ggsave(p.stack,filename = paste0("graphs/stack/",index,"_stack.png"),width = size,height = size),silent = T)
try(ggsave(p.cs.1,filename = paste0("graphs/cs_notyet/",index,"_cs1.png"),width = size,height = size),silent = T)
try(ggsave(p.cs.2,filename = paste0("graphs/cs_never/",index,"_cs2.png"),width = size,height = size),silent = T)
try(ggsave(bacon_plot,filename = paste0("graphs/bacon/",index,"_bacon.png"),width = size,height = size),silent = T)

## ---- trounstine.save4 ----
df <- df[complete.cases(df[,c(d,f,y,controls)]),]
unit.mean <- aggregate(df[,d], list(df[,unit]), FUN=mean) 
n.unit <- dim(unit.mean)[1]
n.control <- sum(unit.mean[,2]==0)
n.always <- sum(unit.mean[,2]==1)
n.obs <- dim(df)[1]
obs.always <- dim(df[which(df[,unit]%in%unit.mean[which(unit.mean[,2]==1),1]),])[1]
obs.control <- dim(df[which(df[,unit]%in%unit.mean[which(unit.mean[,2]==0),1]),])[1]

output4 <-  c(out.fect.placebo$est.avg[1,c(1,2)],n.unit,n.control,n.always,n.obs,obs.control,obs.always)
names(output4) <- c("placebo.att","placebo.att.se","num.unit","unit.purecontrol","unit.always","num.obs","obs.purecontrol","obs.always")
save(output4,file = "./output//estimates//trounstine_4.RData")

## ---- trounstine.test ----
test.out <- rbind(round((plot(out.fect, stats = c("F.p"), pre.periods = c(-33,0), return.test = TRUE))$test.out$f.p, digits = 3), 
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-33,0),
                       return.test = TRUE)$test.out$tost.equiv.p,3),
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-33,0),
                       tost.threshold = abs(out.fect$att.avg), return.test = TRUE)$test.out$tost.equiv.p,3),
                  round(out.fect.placebo$test.out$placebo.p, digits = 3),
                  NA)
rownames(test.out) <- c("F test", "Equivalence test (default)","Equivalence test (threshold=ATT)", "Placebo test", "Carryover effect test")
colnames(test.out)<-c("p-value")
print(test.out, digits = 3)
save(test.out,file = paste0("output/tests/",index,"_test.RData"))

## ---- trounstine.dynamic.placebo2 ----
out.fect <- fect.result$out
out.fect.placebo <- fect(data = data.use, Y = y, D = d, 
                         X = controls, index = f, placeboTest = T, placebo.period = c(-2,0), se = 1)

## ---- trounstine.placebo.honest ----
T.post <- 9
index.use <- which(rownames(out.fect.placebo$est.att) %in% as.character(c(-2:T.post)))
beta.hat.p<- out.fect.placebo$est.att[index.use,1]
vcov.hat.p <- out.fect.placebo$att.vcov[index.use,index.use]
count <- out.fect.placebo$count[which(rownames(out.fect.placebo$est.att) %in% as.character(c(1:T.post)))]

honest.result.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                             sigma = vcov.hat.p,
                                                             numPrePeriods = 3,
                                                             numPostPeriods = T.post, grid.lb = -0.3, grid.ub = 0.3,
                                                             l_vec = count/sum(count),
                                                             Mbarvec = seq(0,1,by=0.25)) 

originalResults.p <- constructOriginalCS(betahat = beta.hat.p,
                                       sigma = vcov.hat.p,
                                       numPrePeriods = 3,
                                       numPostPeriods = T.post,
                                       l_vec = count/sum(count))


## ---- trounstine.placebo.honest.att1 ----
honest.result.att1.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                                  sigma = vcov.hat.p,
                                                                  numPrePeriods = 3,
                                                                  numPostPeriods = T.post,
                                                                  l_vec = count/sum(count), grid.lb = -0.3, grid.ub = 0.3,
                                                                  Mbarvec = c(0,0.25,0.5,1)) 
out.save.att1.p <- c(honest.result.att1.p$lb,honest.result.att1.p$ub)



save(out.save.att1.p,file = paste0("output/honests/",index,"_honest_p.RData"))



## ---- trounstine.placebo.honest.save ----
p.honest <- createSensitivityPlot_relativeMagnitudes(honest.result.p, originalResults.p)

p.honest

try(ggsave(p.honest,filename = paste0("graphs/honest_fect_placebo/",index,"_honest.png"),width = 5,height = 5),silent = T)

## ---- trounstine.placebo.honest.gap ----
dte_base <- rep(0,T.post)
dte_output <- cbind.data.frame(lb = c(), 
                               ub = c(), 
                               method = c(), 
                               Delta = c(), 
                               Mbar = c(),
                               post = c())

for(t.post in c(1:T.post)){
  dte_l <- dte_base
  dte_l[t.post] <- 1
  honest.dte <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                            sigma = vcov.hat.p,
                                                            numPrePeriods = 3,
                                                            numPostPeriods = T.post,
                                                            
                                                            l_vec = dte_l,grid.lb = -0.4, grid.ub = 0.4,
                                                            Mbarvec = c(0,0.25,0.5))
  
  honest.dte <- as.data.frame(honest.dte)
  honest.dte$post <- t.post
  
  dte_output <- rbind(dte_output,honest.dte)
}


## ---- trounstine.placebo.honest.gap.p ----
fect.output.p <- as.data.frame(out.fect.placebo$est.att)
fect.output.p$Time <- as.numeric(rownames(fect.output.p))
p.placebo.honest <- esplot(fect.output.p,Period = 'Time',Estimate = 'ATT', main = "",
                        SE = 'S.E.',CI.lower = "CI.lower", ylab = "Coefficients and 95% CI",
                        CI.upper = 'CI.upper',xlim = c(-33,9),ylim = c(-0.5, 0.2),Count = 'count',show.count = TRUE)
dte_output <- as.data.frame(dte_output)

p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.2,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0.5),],color = 'maroon1',linewidth = 0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.2,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0),],color = '#228B22',linewidth =0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=Time,ymin=CI.lower,ymax=CI.upper),data = fect.output.p[which(fect.output.p$Time%in%c(-2:0)),],color = 'blue',linewidth = 0.8)
p.placebo.honest

try(ggsave(p.placebo.honest,filename = paste0("graphs/honest_fect_placebo_gap/",index,"_honest_placebo.png"),width = 5,height = 5),silent = T)

