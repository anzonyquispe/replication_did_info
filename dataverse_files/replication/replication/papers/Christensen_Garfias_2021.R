## =========================================================
## Christensen_Garfias_2021
## R code extracted from Rmd replication file
## =========================================================

## ---- chunk-1 ----
#can change the root.dir
knitr::opts_knit$set(root.dir = dirname(dirname(getwd())))

## ---- chunk-2 ----
set.seed(1346)
source("code//supp_functions.R")
source("code/supp_bacon.R")

## ---- chunk-3 ----
knitr::opts_chunk$set(echo=FALSE)

## ---- chris1 ----
df <- readRDS("rawdata//Christensen_Garfias_2021_JOP.rds")
y <- "logiptu"
d <- "cad_update"
f <- c("c6_ibge", "year")
unit <- "c6_ibge"
time <- "year"
clust <- "c6_ibge"
controls <- c()  
#View the outcome
p.treatment <- panelview(Y=y, D=d, X=controls, index = f, data = df, xlab = "Time Period", ylab = "Unit", display.all = TRUE,
          gridOff = TRUE, by.timing = TRUE, cex.legend=5, cex.axis= 5, cex.main = 10, cex.lab = 5)

## ---- chris2 ----
#View the outcome
p.outcome <- panelview(Y=y, D=d, X=controls, index=f, data=df, type="outcome", main="", 
                  ylab="Logged property tax revenue", by.cohort=TRUE,  
                  cex.legend=3, cex.lab=3, cex.main.sub = 6)

## ---- chris3 ----
sol <- feols(logiptu~cad_update|c6_ibge+year,data = df,cluster = "c6_ibge")
summary(sol)

## ---- chris3.output ----
est <- sol$coeftable[1,]
est.out <- matrix(NA,nrow=1,ncol = 7)
est.out[1,1] <- est[1]
est.out[1,2] <- est[2]
est.out[1,3] <- est[1] - 1.96*est[2]
est.out[1,4] <- est[1] + 1.96*est[2]
est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
report.est <- est.out

## ---- chris.bacon ----
df.bacon <- df[complete.cases(df[,c(y,d,f)]),]
bacon_plot <- get_bacon(data = df.bacon,Y=y,D=d,index=f)
ggsave(bacon_plot,filename = "graphs/bacon/chris_bacon.pdf",width = 7,height = 5)
bacon_plot

## ---- chris.bacon1 ----
#bacon_plot

## ---- chris.pre.process ----
data.use <- data.preprocess(data=df,Y=y,D=d,X=controls,
                            index = f, cluster = f[1])

## ---- chris.point.twfe1 ----
twfe.point.est <- twfe.point.coef(data=df,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.point.twfe2 ----
twfe.point.est.2 <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.point.sa ----
sa.point.est <- sa.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.point.stack ----
stack.point.est <- stack.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.point.cs1 ----
cs.point.notyet.est <- cs.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.point.cs2 ----
cs.point.nevertreat.est <- cs.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1],control_group = 'nevertreated')

## ---- chris.point.didm ----
didm.est <- get.didm.boot.results(data=data.use,Y=y,D=d,placebo = 0,
                             X = controls,id = f[1],time = f[2])
didm.point.est <- didm.est$point

## ---- chris.point.fect ----
fect.point.est <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f)
fect.point.est <- fect.point.est$point

## ---- chris.point.compare ----
output_list <- list(report.est,twfe.point.est,twfe.point.est.2,sa.point.est,stack.point.est,cs.point.notyet.est,cs.point.nevertreat.est,didm.point.est,fect.point.est)
name_list <- c("Reported","Replicated","TWFE","Sun&Abraham","Stacked\nDID","Callaway\nSant'anna \n(NotYet)","Callaway\nSant'anna \n(Never)","DID_M","FEct")
g <- point_compare(output_list,name_list,xlim = c(0.5,9.5))

## ---- chris.point.compare.save ----
tosave <- g[['data']]
save(tosave,file = "./output//estimates//chris.RData")

## ---- chris.twfe.LDV ----
twfe.point.est.LDV <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,
                                      index = f, cluster = f[1],LDV = 1)

## ---- chris.twfe.ULT ----
twfe.point.est.ULT <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,
                                      index = f, cluster = f[1],ULT = 1)

## ---- chris.fect.LDV ----
fect.point.est.LDV <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f,LDV = 1)
fect.point.est.LDV <- fect.point.est.LDV$point

## ---- chris.fect.ULT ----
fect.point.est.ULT <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f,ULT = 1)
fect.point.est.ULT <- fect.point.est.ULT$point

## ---- chris.dynamic.twfe ----
twfe.result <- twfe.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                                 index = f,cluster = f[1])

## ---- chris.dynamic.sa ----
sa.result <- sa.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                             index = f,cluster = f[1])

## ---- chris.dynamic.stack ----
stack.result <- stack.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                                   index = f,cluster = f[1])

## ---- chris.dynamic.cs1 ----
cs.result.1 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,cluster = f[1],control_group = 'notyettreated',base_period = 'universal')

## ---- chris.dynamic.cs2 ----
cs.result.2 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,cluster = f[1],control_group = 'nevertreated',base_period = 'universal')

## ---- chris.dynamic.didm ----
didm.est <- get.didm.results(data=data.use,Y=y,D=d,
                             X = controls,id = f[1],time = f[2])
didm.dynamic.est <- didm.est$dynamic

## ---- chris.dynamic.fect ----
fect.result <- fect.coef(data = data.use, 
                         Y=y,D=d,X = controls, index = f)

## ---- chris.dynamic.pm ----
pm.result <- pm.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 3, 
                     lead = 3)

## ---- chris.dynamic.balance ----
fect.balance <- fect.balance.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 3, lead = 3)

## ---- chris.dynamic.plot ----
p.twfe <- get_plot(twfe.result,xlim = c(-10,11),ylim = c(-2,2),main = "TWFE")
p.sa <- get_plot(sa.result,xlim = c(-10,11),ylim = c(-2,2),main = "Sun&Abraham")
p.stack <- get_plot(stack.result,xlim = c(-10,11),ylim = c(-2,2),main = "Stack DID")
p.cs.1 <- get_plot(cs.result.1,xlim = c(-10,11),ylim = c(-2,2),main = "Callaway&Sant'anna \n(Not Yet Treated)")
p.cs.2 <- get_plot(cs.result.2,xlim = c(-10,11),ylim = c(-2,2),main = "Callaway&Sant'anna \n(Never Treated)")
p.didm <- get_plot(didm.dynamic.est,xlim = c(-10,11),ylim = c(-2,2),main = "DID_M")
p.fect <- get_plot(fect.result$dynamic,xlim = c(-10,11),ylim = c(-2,2),main = "FEct")
p.pm <- get_plot(pm.result$dynamic,xlim = c(-2,4),ylim = c(-0.3,0.3),main = "PanelMatch")
p.balance <- get_plot(fect.balance$dynamic,xlim = c(-2,4),ylim = c(-0.3,0.3),main = "Fect (Balance)")

## ---- chris.dynamic.plot2 ----
p.twfe + p.fect

## ---- chris.dynamic.plot3 ----
p.stack + p.sa

## ---- chris.dynamic.plot4 ----
p.cs.1 + p.cs.2

## ---- chris.dynamic.plot5 ----
p.didm + patchwork::plot_spacer()

## ---- chris.dynamic.balance.2 ----
p.pm

## ---- chris.dynamic.placebo ----
out.fect <- fect.result$out
out.fect.placebo <- fect(data = data.use, Y = y, D = d, 
                         X = controls, index = f, placeboTest = T, placebo.period = c(-2,0), se = 1)

## ---- chris.dynamic.placebo.compare ----
g.fect <- plot(out.fect,ylim = c(-0.7,0.1), ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5) 
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = c(-0.7,0.1), ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5)
g.placebo

## ---- chris.dynamic.placebo.compare2 ----
g.fect <- plot(out.fect,ylim = c(-0.7,0.2), ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "",stats = "none",stats.labs = "p-value",cex.text = 1.6,pre.periods = c(-10,0)) 
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = c(-0.7,0.2), ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "")

## ---- chris.dynamic.save ----
index <- "chris"
try(ggsave(p.treatment,filename = paste0("graphs/panelview_treatment/",index,"_pv_tr.png"),width = 5,height = 5),silent = T)
try(ggsave(p.outcome,filename = paste0("graphs/panelview_outcome/",index,"_pv_outcome.png"),width = 5,height = 5),silent = T)
try(ggsave(p.twfe,filename = paste0("graphs/twfe/",index,"_twfe.png"),width = 5,height = 5),silent = T)
try(ggsave(p.fect,filename = paste0("graphs/fect/",index,"_fect.png"),width = 5,height = 5),silent = T)
try(ggsave(g.fect,filename = paste0("graphs/fect_entry/",index,"_fect_entry.png"),width = 5,height = 5),silent = T)
try(ggsave(g.fect.exit,filename = paste0("graphs/fect_exit/",index,"_fect_exit.png"),width = 5,height = 5),silent = T)
try(ggsave(g.placebo,filename = paste0("graphs/placebo/",index,"_placebo.png"),width = 5,height = 5),silent = T)
try(ggsave(g.carryover,filename = paste0("graphs/carryover/",index,"_carryover.png"),width = 5,height = 5),silent = T)
try(ggsave(p.balance,filename = paste0("graphs/fect_balance/",index,"_fect_balance.png"),width = 5,height = 5),silent = T)
try(ggsave(p.pm,filename = paste0("graphs/panelmatch/",index,"_pm.png"),width = 5,height = 5),silent = T)

try(ggsave(p.sa,filename = paste0("graphs/iw/",index,"_iw.png"),width = 5,height = 5),silent = T)
try(ggsave(p.stack,filename = paste0("graphs/stack/",index,"_stack.png"),width = 5,height = 5),silent = T)
try(ggsave(p.cs.1,filename = paste0("graphs/cs_notyet/",index,"_cs1.png"),width = 5,height = 5),silent = T)
try(ggsave(p.cs.2,filename = paste0("graphs/cs_never/",index,"_cs2.png"),width = 5,height = 5),silent = T)
try(ggsave(bacon_plot,filename = paste0("graphs/bacon/",index,"_bacon.png"),width = 5,height = 5),silent = T)

## ---- chris.save4 ----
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
save(output4,file = "./output//estimates//chris_4.RData")

## ---- chris.test ----
test.out <- rbind(round((plot(out.fect, stats = c("F.p"), pre.periods = c(-10,0), return.test = TRUE))$test.out$f.p, digits = 3), 
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-10,0),
                       return.test = TRUE)$test.out$tost.equiv.p,3),
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-10,0),
                       tost.threshold = abs(out.fect$att.avg), return.test = TRUE)$test.out$tost.equiv.p,3),
                  round(out.fect.placebo$test.out$placebo.p, digits = 3),
                  NA)
rownames(test.out) <- c("F test", "Equivalence test (default)","Equivalence test (threshold=ATT)", "Placebo test", "Carryover effect test")
colnames(test.out)<-c("p-value")
print(test.out, digits = 3)
save(test.out,file = paste0("output/tests/",index,"_test.RData"))

## ---- chris.placebo.0 ----
out.fect.placebo <- fect(data = data.use, Y = y, D = d, 
                         X = controls, 
                         index = f, placeboTest = T, placebo.period = c(-2,0), se = 1)

## ---- chris.placebo.honest ----
T.post <- max(as.numeric(rownames(out.fect.placebo$est.att)))
index.use <- which(rownames(out.fect.placebo$est.att) %in% as.character(c(-2:T.post)))
beta.hat.p<- out.fect.placebo$est.att[index.use,1]

vcov.hat.p <- out.fect.placebo$att.vcov[index.use,index.use]
count <- out.fect.placebo$count[which(rownames(out.fect.placebo$est.att) %in% as.character(c(1:T.post)))]

honest.result.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                             sigma = vcov.hat.p,
                                                             numPrePeriods = 3,
                                                             numPostPeriods = T.post,
                                                             l_vec = count/sum(count),
                                                             Mbarvec = seq(0,0.1,by=0.05)) 

originalResults.p <- constructOriginalCS(betahat = beta.hat.p,
                                       sigma = vcov.hat.p,
                                       numPrePeriods = 3,
                                       numPostPeriods = T.post,
                                       l_vec = count/sum(count))


## ---- chris.placebo.honest.save ----
p.honest <- HonestDiDFEct::createSensitivityPlot_relativeMagnitudes(honest.result.p, originalResults.p)
p.honest

try(ggsave(p.honest,filename = paste0("graphs/honest_fect_placebo/",index,"_honest.png"),width = 5,height = 3),silent = T)

## ---- chris.placebo.honest.gap ----
T.post <- max(as.numeric(rownames(out.fect.placebo$est.att)))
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


## ---- chris.honest.att1.p ----
honest.result.att1.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                                  sigma = vcov.hat.p,
                                                                  numPrePeriods = 3,
                                                                  numPostPeriods = T.post,
                                                                  l_vec = count/sum(count),
                                                                  Mbarvec =  c(0,0.25,0.5,1)) 

out.save.att1.p <- c(honest.result.att1.p$lb,honest.result.att1.p$ub)

save(out.save.att1.p,file = paste0("output/honests/",index,"_honest_p.RData"))

## ---- chris.placebo.honest.gap.p ----
fect.output.p <- as.data.frame(out.fect.placebo$est.att)
fect.output.p$Time <- as.numeric(rownames(fect.output.p))

p.placebo.honest <- esplot(fect.output.p,Period = 'Time',Estimate = 'ATT', main = "",
                        SE = 'S.E.',CI.lower = "CI.lower", ylab = "Coefficients and 95% CI",
                        CI.upper = 'CI.upper',xlim = c(-10,11),ylim = c(-3,1.5),Count = 'count',show.count = TRUE)
dte_output <- as.data.frame(dte_output)

p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.2,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0.5),],color = 'maroon1',linewidth = 0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.2,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0),],color = '#228B22',linewidth =0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=Time,ymin=CI.lower,ymax=CI.upper),data = fect.output.p[which(fect.output.p$Time%in%c(-2:0)),],color = 'blue',linewidth = 0.8)

p.placebo.honest

try(ggsave(p.placebo.honest,filename = paste0("graphs/honest_fect_placebo_gap/",index,"_honest_placebo.png"),width = 5,height = 5),silent = T)

## ---- chris.sub1 ----
df <- readRDS("rawdata//Christensen_Garfias_2021_JOP.rds")
df <- df[which(df$anyswitch_period==1),]
df <- df[which(df$year<=2014),]
y <- "logiptu"
d <- "cad_update"
f <- c("c6_ibge", "year")
unit <- "c6_ibge"
time <- "year"
clust <- "c6_ibge"
controls <- c()  
#View the outcome
p.treatment <- panelview(Y=y, D=d, X=controls, index = f, data = df, xlab = "Time Period", ylab = "Unit", display.all = TRUE,
          gridOff = TRUE, by.timing = TRUE, cex.legend=5, cex.axis= 5, cex.main = 10, cex.lab = 5)

## ---- chris.sub2 ----
#View the outcome
p.outcome <- panelview(Y=y, D=d, X=controls, index=f, data=df, type="outcome", main="", 
          ylab="Property Tax Revenue", by.cohort=TRUE,  
          cex.legend=3, cex.lab=3, cex.main.sub = 6)

## ---- chris.sub3 ----
sol <- feols(logiptu~cad_update|c6_ibge+year,data = df,cluster = "c6_ibge")
summary(sol)

## ---- chris.sub3.output ----
est <- sol$coeftable[1,]
est.out <- matrix(NA,nrow=1,ncol = 7)
est.out[1,1] <- est[1]
est.out[1,2] <- est[2]
est.out[1,3] <- est[1] - 1.96*est[2]
est.out[1,4] <- est[1] + 1.96*est[2]
est.out[1,5] <- est.out[1,6] <- est.out[1,7] <- NA
colnames(est.out) <- c("estimate","se","lb","ub","se.boot","lb.boot","ub.boot")
report.est <- est.out

## ---- chris.sub.bacon ----
df.bacon <- df[complete.cases(df[,c(y,d,f)]),]
bacon_plot <- get_bacon(data = df.bacon,Y=y,D=d,index=f)
ggsave(bacon_plot,filename = "graphs/bacon/chris.sub_bacon.pdf",width = 7,height = 5)
bacon_plot

## ---- chris.sub.bacon1 ----
#bacon_plot

## ---- chris.sub.pre.process ----
data.use <- data.preprocess(data=df,Y=y,D=d,X=controls,
                            index = f, cluster = f[1])

## ---- chris.sub.point.twfe1 ----
twfe.point.est <- twfe.point.coef(data=df,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.sub.point.twfe2 ----
twfe.point.est.2 <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.sub.point.sa ----
sa.point.est <- sa.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.sub.point.stack ----
stack.point.est <- stack.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.sub.point.cs1 ----
cs.point.notyet.est <- cs.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1])

## ---- chris.sub.point.cs2 ----
cs.point.nevertreat.est <- cs.point.coef(data=data.use,Y=y,D=d,X=controls,index = f, cluster = f[1],control_group = 'nevertreated')

## ---- chris.sub.point.didm ----
didm.est <- get.didm.boot.results(data=data.use,Y=y,D=d,placebo = 0,
                             X = controls,id = f[1],time = f[2])
didm.point.est <- didm.est$point

## ---- chris.sub.point.fect ----
fect.point.est <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f)
fect.point.est <- fect.point.est$point

## ---- chris.sub.point.compare ----
output_list <- list(report.est,twfe.point.est,twfe.point.est.2,sa.point.est,stack.point.est,cs.point.notyet.est,cs.point.nevertreat.est,didm.point.est,fect.point.est)
name_list <- c("Reported","Replicated","TWFE","Sun&Abraham","Stacked\nDID","Callaway\nSant'anna \n(NotYet)","Callaway\nSant'anna \n(Never)","DID_M","FEct")
g <- point_compare(output_list,name_list,xlim = c(0.5,9.5))

## ---- chris.sub.point.compare.save ----
tosave <- g[['data']]
save(tosave,file = "./output//estimates//chris_sub.RData")

## ---- chris.sub.twfe.LDV ----
twfe.point.est.LDV <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,
                                      index = f, cluster = f[1],LDV = 1)

## ---- chris.sub.twfe.ULT ----
twfe.point.est.ULT <- twfe.point.coef(data=data.use,Y=y,D=d,X=controls,
                                      index = f, cluster = f[1],ULT = 1)

## ---- chris.sub.fect.LDV ----
fect.point.est.LDV <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f,LDV = 1)
fect.point.est.LDV <- fect.point.est.LDV$point

## ---- chris.sub.fect.ULT ----
fect.point.est.ULT <- fect.coef(data=data.use,Y=y,D=d,X=controls,index = f,ULT = 1)
fect.point.est.ULT <- fect.point.est.ULT$point

## ---- chris.sub.dynamic.twfe ----
twfe.result <- twfe.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                                 index = f,cluster = f[1])

## ---- chris.sub.dynamic.sa ----
sa.result <- sa.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                             index = f,cluster = f[1])

## ---- chris.sub.dynamic.stack ----
stack.result <- stack.dynamic.coef(data = data.use, Y=y,D=d,X = controls, 
                                   index = f,cluster = f[1])

## ---- chris.sub.dynamic.cs1 ----
cs.result.1 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,cluster = f[1],control_group = 'notyettreated',base_period = 'universal')

## ---- chris.sub.dynamic.cs2 ----
cs.result.2 <- cs.dynamic.coef(data = data.use, Y=y,D=d,X = controls, index = f,cluster = f[1],control_group = 'nevertreated',base_period = 'universal')

## ---- chris.sub.dynamic.fect ----
fect.result <- fect.coef(data = data.use, Y=y,
                         D=d,X = controls, index = f)

## ---- chris.sub.dynamic.didm ----
didm.est <- get.didm.results(data=data.use,Y=y,D=d,
                             X = controls,id = f[1],time = f[2])
didm.dynamic.est <- didm.est$dynamic

## ---- chris.sub.dynamic.pm ----
pm.result <- pm.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 3, 
                     lead = 3)

## ---- chris.sub.dynamic.balance ----
fect.balance <- fect.balance.coef(data = data.use, Y=y,D=d,X = controls, index = f,lag = 3, lead = 3)

## ---- chris.sub.dynamic.plot ----
p.twfe <- get_plot(twfe.result,xlim = c(-10,11),ylim = c(-0.75,0.5),main = "TWFE")
p.sa <- get_plot(sa.result,xlim = c(-10,11),ylim = c(-0.75,0.5),main = "Sun&Abraham")
p.stack <- get_plot(stack.result,xlim = c(-10,11),ylim = c(-0.75,0.5),main = "Stack DID")
p.cs.1 <- get_plot(cs.result.1,xlim = c(-10,11),ylim = c(-0.75,0.5),main = "Callaway&Sant'anna \n(Not Yet Treated)")
p.cs.2 <- get_plot(cs.result.2,xlim = c(-10,11),ylim = c(-0.75,0.5),main = "Callaway&Sant'anna \n(Never Treated)")
p.didm <- get_plot(didm.dynamic.est,xlim = c(-10,11),ylim = c(-0.75,0.5),main = "DID_M")
p.fect <- get_plot(fect.result$dynamic,xlim = c(-10,11),ylim = c(-0.75,0.5),main = "FEct")
p.pm <- get_plot(pm.result$dynamic,xlim = c(-2,4),ylim = c(-0.25,0.7),main = "PanelMatch")
p.balance <- get_plot(fect.balance$dynamic,xlim = c(-2,4),ylim = c(-0.25,0.7),main = "Fect (Balance)")

## ---- chris.sub.dynamic.plot2 ----
p.twfe + p.fect

## ---- chris.sub.dynamic.plot3 ----
p.stack + p.sa

## ---- chris.sub.dynamic.plot4 ----
p.cs.1 + p.cs.2

## ---- chris.sub.dynamic.plot5 ----
p.didm + patchwork::plot_spacer()

## ---- chris.sub.dynamic.balance.2 ----
p.pm

## ---- chris.sub.dynamic.placebo ----
out.fect <- fect.result$out
out.fect.placebo <- fect(data = data.use, Y = y, D = d,
                         X = controls, index = f, placeboTest = T, placebo.period = c(-2,0), se = 1)

## ---- chris.sub.dynamic.placebo.compare ----
g.fect <- plot(out.fect,ylim = c(-0.25,0.4), ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5) 
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = c(-0.25,0.4), ylab = "Coefficients and 95% CI", cex.main = 0.8, cex.lab = 0.5, cex.axis = 0.5)
g.placebo

## ---- chris.sub.dynamic.placebo.compare2 ----
g.fect <- plot(out.fect,ylim = c(-0.25,0.4), ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "",stats = "none",stats.labs = "p-value",cex.text = 1.6,pre.periods = c(-6,0)) 
g.placebo <- plot(out.fect.placebo,stats = "none",ylim = c(-0.25,0.4), ylab = "Coefficients and 95% CI", cex.main = 0.1, main = "")

## ---- chris.sub.dynamic.save ----
index <- "chris_sub"
try(ggsave(p.treatment,filename = paste0("graphs/panelview_treatment/",index,"_pv_tr.png"),width = 5,height = 5),silent = T)
try(ggsave(p.outcome,filename = paste0("graphs/panelview_outcome/",index,"_pv_outcome.png"),width = 5,height = 5),silent = T)
try(ggsave(p.twfe,filename = paste0("graphs/twfe/",index,"_twfe.png"),width = 5,height = 5),silent = T)
try(ggsave(p.fect,filename = paste0("graphs/fect/",index,"_fect.png"),width = 5,height = 5),silent = T)
try(ggsave(g.fect,filename = paste0("graphs/fect_entry/",index,"_fect_entry.png"),width = 5,height = 5),silent = T)
try(ggsave(g.fect.exit,filename = paste0("graphs/fect_exit/",index,"_fect_exit.png"),width = 5,height = 5),silent = T)
try(ggsave(g.placebo,filename = paste0("graphs/placebo/",index,"_placebo.png"),width = 5,height = 5),silent = T)
try(ggsave(g.carryover,filename = paste0("graphs/carryover/",index,"_carryover.png"),width = 5,height = 5),silent = T)
try(ggsave(p.balance,filename = paste0("graphs/fect_balance/",index,"_fect_balance.png"),width = 5,height = 5),silent = T)
try(ggsave(p.pm,filename = paste0("graphs/panelmatch/",index,"_pm.png"),width = 5,height = 5),silent = T)

try(ggsave(p.sa,filename = paste0("graphs/iw/",index,"_iw.png"),width = 5,height = 5),silent = T)
try(ggsave(p.stack,filename = paste0("graphs/stack/",index,"_stack.png"),width = 5,height = 5),silent = T)
try(ggsave(p.cs.1,filename = paste0("graphs/cs_notyet/",index,"_cs1.png"),width = 5,height = 5),silent = T)
try(ggsave(p.cs.2,filename = paste0("graphs/cs_never/",index,"_cs2.png"),width = 5,height = 5),silent = T)
try(ggsave(bacon_plot,filename = paste0("graphs/bacon/",index,"_bacon.png"),width = 5,height = 5),silent = T)

## ---- chris_sub.save4 ----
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
save(output4,file = "./output//estimates//chris_sub_4.RData")

## ---- chris.sub.test ----
test.out <- rbind(round((plot(out.fect, stats = c("F.p"), pre.periods = c(-6,0), return.test = TRUE))$test.out$f.p, digits = 3), 
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-6,0),
                       return.test = TRUE)$test.out$tost.equiv.p,3),
                  round(plot(out.fect, stats = "equiv.p", type = "equiv", pre.periods = c(-6,0),
                       tost.threshold = abs(out.fect$att.avg), return.test = TRUE)$test.out$tost.equiv.p,3),
                  round(out.fect.placebo$test.out$placebo.p, digits = 3),
                  NA)
rownames(test.out) <- c("F test", "Equivalence test (default)","Equivalence test (threshold=ATT)", "Placebo test", "Carryover effect test")
colnames(test.out)<-c("p-value")
print(test.out, digits = 3)
save(test.out,file = paste0("output/tests/",index,"_test.RData"))

## ---- chris.sub.placebo.0 ----
out.fect.placebo <- fect(data = data.use, Y = y, D = d, 
                         X = controls, 
                         index = f, placeboTest = T, placebo.period = c(-2,0), se = 1)

## ---- chris.sub.placebo.honest ----
T.post <- max(as.numeric(rownames(out.fect.placebo$est.att)))
index.use <- which(rownames(out.fect.placebo$est.att) %in% as.character(c(-2:T.post)))
beta.hat.p<- out.fect.placebo$est.att[index.use,1]

vcov.hat.p <- out.fect.placebo$att.vcov[index.use,index.use]
count <- out.fect.placebo$count[which(rownames(out.fect.placebo$est.att) %in% as.character(c(1:T.post)))]

honest.result.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                             sigma = vcov.hat.p,
                                                             numPrePeriods = 3,
                                                             numPostPeriods = T.post,
                                                             l_vec = count/sum(count),
                                                             Mbarvec = seq(0,0.1,by=0.05)) 

originalResults.p <- constructOriginalCS(betahat = beta.hat.p,
                                       sigma = vcov.hat.p,
                                       numPrePeriods = 3,
                                       numPostPeriods = T.post,
                                       l_vec = count/sum(count))


## ---- chris.sub.placebo.honest.save ----
p.honest <- HonestDiDFEct::createSensitivityPlot_relativeMagnitudes(honest.result.p, originalResults.p)
p.honest

try(ggsave(p.honest,filename = paste0("graphs/honest_fect_placebo/",index,"_honest.png"),width = 5,height = 3),silent = T)

## ---- chris.sub.placebo.honest.gap ----
T.post <- max(as.numeric(rownames(out.fect.placebo$est.att)))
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


## ---- chris.sub.honest.att1.p ----
honest.result.att1.p <- HonestDiDFEct::createSensitivityResults_relativeMagnitudes(betahat = beta.hat.p,
                                                                  sigma = vcov.hat.p,
                                                                  numPrePeriods = 3,
                                                                  numPostPeriods = T.post,
                                                                  l_vec = count/sum(count),
                                                                  Mbarvec =  c(0,0.25,0.5,1)) 
out.save.att1.p <- c(honest.result.att1.p$lb,honest.result.att1.p$ub)

save(out.save.att1.p,file = paste0("output/honests/",index,"_honest_p.RData"))

## ---- chris.sub.placebo.honest.gap.p ----
fect.output.p <- as.data.frame(out.fect.placebo$est.att)
fect.output.p$Time <- as.numeric(rownames(fect.output.p))

p.placebo.honest <- esplot(fect.output.p,Period = 'Time',Estimate = 'ATT', main = "",
                        SE = 'S.E.',CI.lower = "CI.lower", ylab = "Coefficients and 95% CI",
                        CI.upper = 'CI.upper',xlim = c(-6,7),ylim = c(-0.5,1),Count = 'count',show.count = TRUE)
dte_output <- as.data.frame(dte_output)

p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.2,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0.5),],color = 'maroon1',linewidth = 0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=post+0.2,ymin=lb,ymax=ub),data = dte_output[which(dte_output$Mbar==0),],color = '#228B22',linewidth =0.8)
p.placebo.honest <- p.placebo.honest + geom_linerange(aes(x=Time,ymin=CI.lower,ymax=CI.upper),data = fect.output.p[which(fect.output.p$Time%in%c(-2:0)),],color = 'blue',linewidth = 0.8)

p.placebo.honest

try(ggsave(p.placebo.honest,filename = paste0("graphs/honest_fect_placebo_gap/",index,"_honest_placebo.png"),width = 5,height = 5),silent = T)

