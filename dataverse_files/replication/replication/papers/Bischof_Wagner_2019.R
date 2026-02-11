## =========================================================
## Bischof_Wagner_2019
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

## ---- bischof1 ----
df <- readRDS("rawdata//Bischof_Wagner_2019_AJPS.rds")
y <- "polarization"
d <- "rtreatment"
unit <- "country"
time <- "year"
f_paper <- c("country","decade")
f<-c("country", "year")
clust<-"country"
controls <- c()
#View the outcome
df[[unit]] <- as.numeric(as.factor(as.character(df[[unit]])))
df[[f[2]]] <- as.numeric(as.factor(df[[f[2]]]))
#View the outcome
p.treatment <- panelview(Y=y, D=d, X=controls, index = f, data = df, xlab = "Time Period", ylab = "Unit", display.all = TRUE,
          gridOff = TRUE, by.timing = TRUE, cex.legend=5, cex.axis= 5, cex.main = 10, cex.lab = 5)

## ---- bischof2 ----
#View the outcome
p.outcome <- panelview(Y=y, D=d, X=controls, index=f, data=df, type="outcome", main="", ylab="Polarization", by.cohort=TRUE,cex.legend=3, cex.lab=3, cex.main.sub = 6)

## ---- bischof3 ----
sol <- feols(polarization~rtreatment|country+decade,data = df,cluster = "country")
summary(sol)

## ---- bischof3.output ----
est <- sol$coeftable[1,]
est.out <- matrix(NA,nrow=1,ncol = 7)
est.out[1,1] <- est[1]
est.out[1,2] <- est[2]
est.out[1,3] <- est[1] - 1.96*est[2]
est.out[1,4] <- est[1] + 1.96*est[2]
est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
report.est <- est.out

## ---- bischof.pre.process ----
data.use <- data.preprocess(data=df,Y=y,D=d,X=controls,index = f,
                            cluster = f[1])

## ---- bischof.point.twfe1 ----
twfe.point.est <- twfe.point.coef(data=df,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- bischof.point.twfe2 ----
twfe.point.est.2 <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- bischof.point.sa ----
sa.point.est <- sa.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- bischof.point.stack ----
stack.point.est <- stack.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- bischof.point.cs1 ----
cs.point.notyet.est <- cs.point.coef(data=data.use,Y=y,D=d,
                                     X=controls,index = f, cluster = f[1],control_group = 'notyettreated')

## ---- bischof.point.cs2 ----
cs.point.nevertreat.est <- cs.point.coef(data=data.use,Y=y,D=d,
                                         X=controls,index = f, cluster = f[1],
                                         control_group = 'nevertreated')

## ---- bischof.point.didm ----
didm.est <- get.didm.boot.results(data=data.use,Y=y,D=d,placebo = 0,nboots = 200,
                                  X = controls,id = f[1],time = f[2])

didm.point.est <- didm.est$point

## ---- bischof.point.fect ----
fect.point.est <- fect.coef(data=data.use,Y=y,
                            D=d,X=controls,
                            index = f)
fect.point.est <- fect.point.est$point

## ---- bischof.point.compare ----
output_list <- list(report.est,twfe.point.est,twfe.point.est.2,sa.point.est,stack.point.est,cs.point.notyet.est,cs.point.nevertreat.est,didm.point.est,fect.point.est)
name_list <- c("Reported","Replicated","TWFE","Sun&Abraham","Stacked\nDID","Callaway\nSant'anna \n(NotYet)","Callaway\nSant'anna \n(Never)","DID_M","FEct")
g <- point_compare(output_list,name_list,xlim = c(0.5,9.5))

## ---- bischof.point.compare.save ----
tosave <- g[['data']]
save(tosave,file = "./output//estimates//bischof.RData")

## ---- bischof.dynamic.twfe ----
twfe.result <- twfe.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                                 index = f,cluster = f[1])

## ---- bischof.dynamic.sa ----
sa.result <- sa.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,cluster = f[1])

## ---- bischof.dynamic.stack ----
stack.result <- stack.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,cluster = f[1])

## ---- bischof.dynamic.cs1 ----
cs.result.1 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,
                               cluster = f[1],control_group = 'notyettreated',base_period = 'universal',boot = FALSE)

## ---- bischof.dynamic.cs2 ----
cs.result.2 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,
                               cluster = f[1],control_group = 'nevertreated',base_period = 'universal',boot = FALSE)

## ---- bischof.dynamic.didm ----
didm.est <- get.didm.results(data=data.use,Y=y,D=d,
                             X = controls,id = f[1],time = f[2])

didm.dynamic.est <- didm.est$dynamic

## ---- bischof.dynamic.fect ----
fect.result <- fect.coef(data = data.use, 
                         Y=y,D=d,
                         X = controls, 
                         index = f)

## ---- bischof.dynamic.pm ----
pm.result <- pm.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 5, lead = 4)

## ---- bischof.dynamic.balance ----
#fect.balance <- fect.balance.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 2, lead = #0)

## ---- bischof.dynamic.plot ----
p.twfe <- get_plot(twfe.result,xlim = c(-15,19),ylim = c(-0.6,0.6),main = "TWFE")
p.sa <- get_plot(sa.result,xlim = c(-15,19),ylim = c(-0.6,0.6),main = "Sun&Abraham")
p.stack <- get_plot(stack.result,xlim = c(-15,19),ylim = c(-0.6,0.6),main = "Stack DID")
p.cs.1 <- get_plot(cs.result.1,xlim = c(-15,19),ylim = c(-0.6,0.6),main = "Callaway&Sant'anna \n(Not Yet Treated)")
p.cs.2 <- get_plot(cs.result.2,xlim = c(-15,19),ylim = c(-0.6,0.6),main = "Callaway&Sant'anna \n(Never Treated)")
p.didm <- get_plot(didm.dynamic.est,xlim = c(-15,19),ylim = c(-0.6,0.6),main = "DID_M")
p.fect <- get_plot(fect.result$dynamic,xlim = c(-15,19),ylim = c(-0.6,0.6),main = "FEct")
p.pm <- get_plot(pm.result$dynamic,xlim = c(-5,4),ylim = c(-1.2,1.2),main = "PanelMatch")
#p.balance <- get_plot(fect.balance$dynamic,xlim = c(-3,4),ylim = c(-0.25,0.25),main = "Fect (Balance)")

## ---- bischof.dynamic.plot2 ----
p.twfe + p.fect

## ---- bischof.dynamic.plot3 ----
p.stack + p.sa

## ---- bischof.dynamic.plot4 ----
p.cs.1 + p.cs.2

## ---- bischof.dynamic.plot5 ----
p.didm + patchwork::plot_spacer()

## ---- bischof.dynamic.plot9 ----
p.pm

## ---- bischof.fect.loo ----
#out.fect.loo <- fect(data = data.use, 
#                         Y = y, 
#                         D = d, 
#                         X = controls, index = f, loo = TRUE,
#                         se = 1)
#save(out.fect.loo,file = "./output//estimates//bischof_loo.RData")

## ---- bischof.dynamic.placebo ----
out.fect <- fect.result$out

out.fect.placebo <- fect(data = data.use, 
                         Y = y, 
                         D = d, 
                         X = controls, index = f, 
                         placeboTest = T, placebo.period = c(-2,0), 
                         se = 1)

## ---- bischof.dynamic.placebo.compare ----
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = c(-0.45,0.75), ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5)
g.fect <- plot(out.fect,ylim = c(-0.45,0.75), ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5)
g.placebo

## ---- bischof.dynamic.plot.save ----
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = c(-0.45,0.75), ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "")
g.fect <- plot(out.fect,ylim = c(-0.45,0.75), ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "",stats = "none",stats.labs = "p-value",cex.text = 1.6,pre.periods = c(-6,0))
#g.fect.loo <- plot(out.fect.loo,stats = "none",ylim = c(-0.45,0.75), ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "",loo = TRUE,type = 'gap')

## ---- bischof.dynamic.save ----
index <- "bischof"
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
try(ggsave(g.fect.loo,filename = paste0("graphs/fect_loo/",index,"_loo.png"),width = 5,height = 5),silent = T)

try(ggsave(p.sa,filename = paste0("graphs/iw/",index,"_iw.png"),width = size,height = size),silent = T)
try(ggsave(p.stack,filename = paste0("graphs/stack/",index,"_stack.png"),width = size,height = size),silent = T)
try(ggsave(p.cs.1,filename = paste0("graphs/cs_notyet/",index,"_cs1.png"),width = size,height = size),silent = T)
try(ggsave(p.cs.2,filename = paste0("graphs/cs_never/",index,"_cs2.png"),width = size,height = size),silent = T)
try(ggsave(bacon_plot,filename = paste0("graphs/bacon/",index,"_bacon.png"),width = size,height = size),silent = T)

## ---- bischof.save4 ----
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
save(output4,file = "./output//estimates//bischof_4.RData")

## ---- bischof.test ----
test.out <- rbind(round((plot(out.fect, stats = c("F.p"), pre.periods = c(-6,0), return.test = TRUE))$test.out$f.p, digits = 3), 
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-6,0),
                       return.test = TRUE)$test.out$tost.equiv.p,digits = 3),
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-6,0),
                       tost.threshold = out.fect$att.avg, return.test = TRUE)$test.out$tost.equiv.p,digits = 3),
                  round(out.fect.placebo$test.out$placebo.p, digits = 3),
                  NA)
rownames(test.out) <- c("F test", "Equivalence test (default)","Equivalence test (threshold=ATT)", "Placebo test", "Carryover effect test")
colnames(test.out)<-c("p-value")
print(test.out, digits = 3)
save(test.out,file = paste0("output/tests/",index,"_test.RData"))

## ---- bischof.placebo.2 ----
out.fect.placebo <- fect(data = data.use, 
                         Y = y, 
                         D = d, 
                         X = controls, index = f, 
                         placeboTest = T, placebo.period = c(-2,0), 
                         se = 1)

## ---- bischof.honest.placebo ----
T.post <- 19
index.use <- which(rownames(out.fect.placebo$est.att) %in% as.character(c(-2:T.post)))
beta.hat.p<- out.fect.placebo$est.att[index.use,1]

vcov.hat.p <- out.fect.placebo$att.vcov[index.use,index.use]
count <- out.fect.placebo$count[which(rownames(out.fect.placebo$est.att) %in% as.character(c(1:T.post)))]
honest.result.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                             sigma = vcov.hat.p,
                                                             numPrePeriods = 3,
                                                             numPostPeriods = T.post,
                                                             l_vec = count/sum(count),
                                                             Mbarvec = seq(0,0.2,by=0.02)) 


originalResults.p <- constructOriginalCS(betahat = beta.hat.p,
                                       sigma = vcov.hat.p,
                                       numPrePeriods = 3,
                                       numPostPeriods = T.post,
                                       l_vec = count/sum(count))

## ---- bischof.placebo.honest.save ----
p.honest <- createSensitivityPlot_relativeMagnitudes(honest.result.p, originalResults.p)
p.honest

try(ggsave(p.honest,filename = paste0("graphs/honest_fect_placebo/",index,"_honest.png"),width = 5,height = 3),silent = T)

## ---- bischof.placebo.honest.gap ----
T.post <- 19
index.use <- which(rownames(out.fect.placebo$est.att) %in% as.character(c(-2:T.post)))
beta.hat.p<- out.fect.placebo$est.att[index.use,1]
vcov.hat.p <- out.fect.placebo$att.vcov[index.use,index.use]
count <- out.fect.placebo$count[which(rownames(out.fect.placebo$est.att) %in% as.character(c(1:T.post)))]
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
                                                            l_vec = dte_l,
                                                            Mbarvec = c(0,0.25,0.5))
  
  
  honest.dte <- as.data.frame(honest.dte)
  honest.dte$post <- t.post
  
  dte_output <- rbind(dte_output,honest.dte)
}


## ---- bischof.honest.att1.p ----
honest.result.att1.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                                  sigma = vcov.hat.p,
                                                                  numPrePeriods = 3,
                                                                  grid.ub = 2,grid.lb = -2,
                                                                  numPostPeriods = T.post,
                                                                  l_vec = count/sum(count),
                                                                  Mbarvec =  c(0,0.25,0.5,1)) 


out.save.att1.p <- c(honest.result.att1.p$lb,honest.result.att1.p$ub)

save(out.save.att1.p,file = paste0("output/honests/",index,"_honest_p.RData"))

## ---- bischof.placebo.honest.gap.p ----
fect.output.p <- as.data.frame(out.fect.placebo$est.att)
fect.output.p$Time <- as.numeric(rownames(fect.output.p))
p.placebo.honest <- esplot(fect.output.p,Period = 'Time',Estimate = 'ATT', main = "",
                        SE = 'S.E.',CI.lower = "CI.lower", ylab = "Coefficients and 95% CI",
                        CI.upper = 'CI.upper',xlim = c(-15,19),ylim = c(-1.5,1.5),Count = 'count',show.count = TRUE)
dte_output <- as.data.frame(dte_output)

p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.35,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0.5),],color = 'maroon1',linewidth = 0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.35,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0),],color = '#228B22',linewidth =0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=Time,ymin=CI.lower,ymax=CI.upper),data = fect.output.p[which(fect.output.p$Time%in%c(-2:0)),],color = 'blue',linewidth = 0.8)


p.placebo.honest

try(ggsave(p.placebo.honest,filename = paste0("graphs/honest_fect_placebo_gap/",index,"_honest_placebo.png"),width = 5,height = 5),silent = T)

