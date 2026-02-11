# Replicate Chiu et al (2025) 
# Figure 3, 4, 6, A1-A5, A8

#########################################################
# Figure 3 TWFE vs. The Imputation Estimator: All Cases
#########################################################


rm(list = ls())
load("./output/summary.RData")
ls()
dim(d)
head(d)
names(d)
d$Paper_Name
table(d$Category)
dim(d)



d$c.twfe <- d$twfe/d$reported_se
d$c.fect <- d$fect/d$reported_se
d$c.iw <- d$iw/d$reported_se
d$c.stack <- d$stack/d$reported_se
d$c.cs_notyet <- d$cs_notyet/d$reported_se
d$c.cs_never <- d$cs_never/d$reported_se

pdf("graphs/_main/fig3_est_all.pdf", width = 8, height = 8)
par(mar = c(4,4,1,1))
s <- d
s$adjx[which(is.na(s$adjx))] <- 0
s$adjy[which(is.na(s$adjy))] <- 0
n <- nrow(s)
s$c.fect <- s$fect/s$twfe_se
plot(1, xlim = c(-14, 14), ylim = c(-14, 14), type = "n", xlab = "", ylab = "")
axis(1, at = c(-1.96, 1.96))
mtext("Reported TWFE Coefficient / Reported TWFE SE (Z-Score)", 1, 2.5)
mtext("Imputatoin Method Estimate / Reported TWFE SE", 2, 2.5)
rect(-1.96, -20, 1.96, 20, col = "#AAAAAA30", border = NA)
abline(c(0,1), col = "gray", lty = 2, lwd = 1.5); 
abline(h = 0, v = 0, col = "gray", lty = 2, lwd = 1.5)
text(s$z.reported + s$adjx, s$c.fect + s$adjy - 0.15, s$Paper_Name, 
     col =  ifelse(abs(s$z.fect)>1.96, "gray40", "#FF000070"), cex = 0.45, adj = c(0.5,1))
sig <- which(abs(s$z.fect) > 1.96)
points(s$z.reported[sig], s$c.fect[sig], col =  1, pch = 16, cex = 0.9)
points(s$z.reported[-sig], s$c.fect[-sig], col =  2, pch = 17, cex = 0.75)
# figure in figure topleft (ratio of point estimates)
par(fig = c(0.13, 0.4, 0.75, 0.95), new = TRUE, mar = c(0, 0, 0, 0), mgp = c(3, 0.3, 0))  
ratio <- s$fect/s$reported
hist(ratio, breaks = 20, xlab = "", main = "", ylim = c(0,20), xlim = c(0, 2.5),
axes = FALSE); axis(1, cex.axis = 0.6); box(col = 1)
text(1.25, 18, "Histogram of Ratio of Point Estimates:\nImputation / TWFE", cex = 0.7)
text(2.1, 11, paste("  Mean =", sprintf("%.2f", mean(ratio))), cex = 0.7)
text(2.1, 9.5, paste("Median =", sprintf("%.2f", median(ratio))), cex = 0.7)
# figure in figure bottomright (ratio of SE estimates)
par(fig = c(0.67, 0.95, 0.15, 0.35), new = TRUE, mar = c(0, 0, 0, 0), mgp = c(3, 0.3, 0))  
ratio2 <- s$fect_boot_se/s$twfe_boot_se
hist(ratio2, breaks = 20, xlab = "", main = "", ylim = c(0,15), xlim = c(0, 3.2),
axes = FALSE); axis(1, cex.axis = 0.6); box(col = 1)
text(1.6, 13, "Histogram of Ratio of SE Estimates:\nImputation / TWFE", cex = 0.7)
text(2.7, 9, paste("  Mean =", sprintf("%.2f", mean(ratio2, na.rm = TRUE))), cex = 0.7)
text(2.7, 7.5, paste("Median =", sprintf("%.2f", median(ratio2, na.rm = TRUE))), cex = 0.7)
par(fig = c(0, 1, 0, 1), new = FALSE)
graphics.off()


#########################################################   
## Figure 4 Comparison of Estimates: Staggered Cases
#########################################################
          
rm(list = ls())
load("./output/summary.RData")
st <- which(d$Category == "staggered")
d$c.twfe <- d$twfe/d$reported_se
d$c.fect <- d$fect/d$reported_se
d$c.iw <- d$iw/d$reported_se
d$c.stack <- d$stack/d$reported_se
d$c.cs_notyet <- d$cs_notyet/d$reported_se
d$c.cs_never <- d$cs_never/d$reported_se
d$c.didm <- d$didm/d$reported_se

s <- d[st, ]
s$z.reported <- s$z.reported
# remove "Kogan (2021)" and "Magaloni, Franco-Vivanco and Melo (2020)" because they add trends
s <- s[which(s$Baseline_Model %in% c("u+t", "u+ht")), ] 
print(s1 <- s[, c("Paper_Index", "didm_se", "didm_boot_se")])

s <- s[, c("Paper_Index", "Paper_Name", "z.reported", "c.twfe", "c.fect", "c.iw", 
           "c.stack", "c.cs_notyet", "c.cs_never", "c.didm",
           "z.twfe", "z.fect", "z.iw", "z.stack", "z.cs_notyet", 
           "z.cs_never", "z.didm")]
s <- s[order(abs(s$z.reported)), ]
signs <- sign(s$z.reported)
print(s)

# CS never doesn't work for these two papers because of too few never treated units
d[which(d$Paper_Index %in% c("eckhouse", "hirano")), c("cs_notyet", "cs_never")]

## main text

# coefficients
xlim <- c(-2.5, 10)
pch <- c(16, 1, 0, 3, 2, 6, 4, 5)
cex <- c(1.3, 1.1, 1, 1, 1, 1, 1, 1)
pdf("./graphs/_main/fig4_est_st_coef.pdf", width = 7, height = 6)
n <- nrow(s)
y0 <- rev(1:n)
par(mar = c(4,12,1,1))
plot(1, xlim = xlim, ylim = c(1, n), type = "n",
  xlab = "", ylab = "", axes = FALSE); box()
rect(-1.96, 0, 1.96, 20, col = "#AAAAAA50", border = NA)
mtext("Estimate / Reported TWFE SE", 1, 2.5); axis(1)
abline(h = y0 + 0.5, col = "gray", lty = 3)
abline(v = 0, col = 4, lty = 2, lwd = 1.5)
#abline(v = c(-1.96, 1.96), col = 2, lty = 2, lwd = 1.5)
for (i in 1:nrow(s)) {
  x0 <- c(s$z.reported[i], s$c.twfe[i], s$c.fect[i], s$c.iw[i], s$c.cs_notyet[i], 
          s$c.cs_never[i], s$c.stack[i], s$c.didm[i])* signs[i]
  points(x0, rep(y0[i], length(x0)), col =  ifelse(x0 > 1.96, 1, 2), pch = pch, cex = cex)
}
axis(2, at = y0, labels = s$Paper_Name, las = 1, cex.axis = 0.8)
legend("topright",c("Reported TWFE", "TWFE (no always treated)", 
                    "Imputation", "IW", "CSDID (not yet treated)",  
                    "CSDID (never treated)", "StackDID", "DID_multiple"), 
       cex=0.8, pch = pch,  bty="n", col = 1)
graphics.off()
# z score
pdf("./graphs/_main/fig4_est_st_z.pdf", width = 4.8, height = 6)
n <- nrow(s)
y0 <- rev(1:n)
par(mar = c(4,1,1,1))
plot(1, xlim = xlim, ylim = c(1, n), type = "n",
  xlab = "", ylab = "", axes = FALSE); box()
rect(-1.96, 0, 1.96, 20, col = "#AAAAAA50", border = NA)  
mtext("Z-Score", 1, 2.5); axis(1)
abline(h = y0 + 0.5, col = "gray", lty = 3)
abline(v = 0, col = 4, lty = 2, lwd = 1.5)
#abline(v = c(-1.96, 1.96), col = 2, lty = 2, lwd = 1.5)
for (i in 1:nrow(s)) {
  x0 <- c(s$z.reported[i], s$z.twfe[i], s$z.fect[i], s$z.iw[i], s$z.cs_notyet[i], 
          s$z.cs_never[i], s$z.stack[i], s$z.didm[i])* signs[i]
  points(x0, rep(y0[i], length(x0)), col =  ifelse(abs(x0) > 1.96, 1, 2), pch = pch, cex = cex)
}
# axis(2, at = y0, labels = s$Paper_Name, las = 1, cex.axis = 0.8)
legend("topright",c("Reported TWFE", "TWFE (no always treated)", 
                    "Imputation", "IW", "CSDID (not yet treated)",  
                    "CSDID (never treated)", "StackDID", "DID_multiple"), cex=0.8, pch = pch,  bty="n", col = 1)
graphics.off()                          
                                                                  
##############################################
## Figure 5 ATT estimates and bootstrapped SE
##############################################

# figures are directly produced by Rmarkdown files 
# and can be found in "graphs/fect_entry/"

load("./output/summary.RData")
d$fect <- round(d$fect, 4)
d$fect_boot_se <- round(d$fect_boot_se, 4)
d[, c("Paper_Name", "fect", "fect_boot_se")]

####################################
## Figure 6 Robust Confidence Sets
####################################

load("./output/summary.RData")
names(d)
dim(d)
d[, c("Paper_Index", "Mbar_Placebo")] 

d$fect_p <- 2 * (1 - pnorm(abs(d$z.fect)))
d$twfe_p <- 2 * (1 - pnorm(abs(d$z.twfe)))
d$att_placebo_z <- d$att_placebo/d$att_placebo_se
sum(abs(d$att_placebo_z) < 1.96, na.rm = TRUE)
d[, c("Paper_Index", "z.fect", "att_placebo_z", "Mbar_Placebo")]
na.set <- which(d$Paper_Index %in% c("bisgaard", "Schubiger", 
  "schafer", "ravanilla", "zhang", "Fresh","skorge"))
length(na.set) # 7 papers have missing Mbar_Placebo
d$M_unrobust <- d$Mbar_Placebo < 0.5


d <- d[-na.set, ]
dim(d) # 42 papers remain
d[, c("Paper_Index", "z.fect", "att_placebo_z", "Mbar_Placebo")] 
sum(is.na(d[, c("Mbar_Placebo")])) # no missing

# use Mbar_Placebo
sum(d$Mbar_Placebo > 0.5) # 7 studies survive
sum(d$Mbar_Placebo <= 0.5) # 35 studies do not survive

# use p-values
sum(d$placebo_honest_p_m50 < 0.05) # 7 studies survive
sum(d$placebo_honest_p_m50 >= 0.05) # 35 studies do not survive


# replicated p values vs honest p values
pdf("graphs/_main/fig6_honest.pdf", height = 6, width = 6)
d$reported_p <- 2 * (1 - pnorm(abs(d$z.reported)))
x0 <- c(0, 0.01, 0.05, 0.1, 0.25, 0.5, 0.75, 1)
par(mar = c(4, 4, 1, 1))
plot(1,type = "n", xlim = c(0, 1), ylim = c(0, 1), 
  xlab = "Reported P-Value for TWFE Coefficient", 
  ylab = "Robust CS P-Value for Imputation Estimate")
box()
abline(v = sqrt(0.05), h = sqrt(0.05), col = 4, lty = 2)
abline(v = sqrt(0.1), h = sqrt(0.1), col = "gray50", lty = 2)
abline(a = 0, b = 1, col = 2, lty = 2)
insig <- which(d$fect_p > 0.05)
points(sqrt(d$reported_p[-insig]), sqrt(d$placebo_honest_p_m50[-insig]), pch = 17, col = "#333333")
points(sqrt(d$reported_p[insig]), sqrt(d$placebo_honest_p_m50[insig]), pch = 17, col = 2)
axis(1, at = sqrt(x0), labels = x0)
axis(2, at = sqrt(x0), labels = x0)
legend("topright", c("Insignificant w/ imputation under PT", "Significant w/ imputation under PT"), 
       cex=1.1, pch = c(17, 17),  bty="n", col = c(2, "#333333"))
graphics.off()

# Distribution of Breakdown M
pdf("graphs/_main/fig6_Mbar.pdf")
Mbar<- d$Mbar_Placebo
Mbar <- Mbar[which(!is.na(d$att_placebo_z))]
Mbar0<- Mbar[which(abs(d$att_placebo_z)<1.96)]
Mbar1<- Mbar[which(abs(d$att_placebo_z)>=1.96)] # insignificant studies
length(Mbar0)
ylim <- c(0, 28)
x0 <- seq(0, 5, 0.5)
xlab <- latex2exp::TeX(r'($\tilde{M}$)')
par(mar = c(4, 4, 1, 1))
hist(Mbar,
  breaks = 30, main = "", ylim = ylim, xlim = c(0, 3),
  xlab = xlab, ylab = "#Studies", axes = FALSE)
rect(0.1, 0, 0, length(Mbar0), col = "gray30", border = 1)  
box()
axis(2)
axis(1, at = x0, labels = x0)
Mbar.mean <- mean(Mbar)
Mbar.median <- median(Mbar)
Mbar1.mean <- mean(Mbar1)
Mbar1.median <- median(Mbar1)
text(2.1, 27.5, paste0("All Feasible (",length(Mbar),")"), cex = 1.3, pos = 4)
text(2.1, 26.0, paste("Mean =", sprintf("%.2f", Mbar.mean)), cex = 1.2, pos = 4)
text(2.1, 24.5, paste("Median =", sprintf("%.2f", Mbar.median)), cex = 1.2, pos = 4)
text(2.1, 20.5, paste0("Subsample (",length(Mbar1),")"), cex = 1.3, pos = 4)
text(2.1, 19.0, paste("Mean =", sprintf("%.2f", Mbar1.mean)), cex = 1.2, pos = 4)
text(2.1, 17.5, paste("Median =", sprintf("%.2f", Mbar1.median)), cex = 1.2, pos = 4)
text(0.1, 8.5, "Underpowered w/ Imputation", cex = 1.2, pos = 4, col = 1)
text(0.1, 20.5, paste0("Underpowered w/ Imputation\n           & Debiasing"), cex = 1.2, pos = 4, col = 1)
graphics.off()


#########################################################
#Figure A1: Replicability by Year
#########################################################

library(ggplot2)
library(RColorBrewer) 
mycol <- brewer.pal(9,"Blues")[c(9, 7, 5)]
df <- read.csv("metadata/replicable.csv")
#make the figure
p <- ggplot(df) + 
  geom_bar(aes(fill=condition, y=num, x=year), 
           position="stack", stat="identity", width = 0.7) +
  scale_x_continuous(breaks = seq(2017,2023,1))+
  scale_y_continuous(limits = c(0,20))+
  scale_fill_manual(values = c("steelblue", "#C6DBEF"), 
                    labels =c("Not Replicable", "Replicable"), name = NULL)+
  geom_text(data = df[1:7,], mapping = aes(x = year, y = num, label=rate),color="black",
            size=3.5,vjust = 1.5, position = position_dodge(width = 0.8),hjust = 0.5)+
  geom_text(data = df[10:10,], mapping = aes(x = year, y = num, label=rate),color="black",
            size=3.5,vjust = -0.4, position = position_dodge(width = 0.8),hjust = 0.5)+
  geom_text(data = df[11:11,], mapping = aes(x = year, y = num, label=rate),color="black",
            size=3.5,vjust = -7, position = position_dodge(width = 0.8),hjust = 0.5)+
  geom_text(data = df[12:12,], mapping = aes(x = year, y = num, label=rate),color="black",
            size=3.5,vjust = -7, position = position_dodge(width = 0.8),hjust = 0.5)+
  geom_text(data = df[13:13,], mapping = aes(x = year, y = num, label=rate),color="black",
            size=3.5,vjust = -14, position = position_dodge(width = 0.8),hjust = 0.5)+
  theme_bw() + xlab("Year") + ylab("# Papers")+
  theme(legend.position = c(0.15, 0.85))
print(p)

#save the figure
ggsave("graphs/_main/figA1_replicable.pdf", p, width = 5, height = 4)


#########################################################
# Figure A2. TWFE vs Imputation Estimates
#########################################################

load("./output/summary.RData")
d$c.twfe <- d$twfe/d$reported_se
d$c.fect <- d$fect/d$reported_se
d$c.iw <- d$iw/d$reported_se
d$c.stack <- d$stack/d$reported_se
d$c.cs_notyet <- d$cs_notyet/d$reported_se
d$c.cs_never <- d$cs_never/d$reported_se


pdf("graphs/_main/figA2_est_ratio.pdf", width = 7, height = 5)
s <- d[order(d$c.fect/d$z.reported), 
  c("Paper_Name", "c.fect", "c.twfe", "z.reported", "z.fect", "z.twfe")]
n <- nrow(s); 
par(mar = c(3, 1, 1, 1))
plot(1, xlim = c(-0.15, 2.15), ylim = c(0, n), type = "n", xlab = "", ylab = "",
  axes = FALSE); box()
axis(1); mtext("Ratio", 1, 2)
abline(v = 1, col = "gray70", lwd = 1, lty = 2); #box()
ratio <- s$c.fect/s$z.reported
points(s$c.twfe/s$z.reported, 1:n, col =  ifelse(abs(s$z.twfe)>1.96, 1, 2), pch = 1, cex = 1)
points(ratio, 1:n, col =  ifelse(abs(s$z.fect)>1.96, 1, 2), pch = 16, cex = 1)
for (i in 1:n) {text(1 + ifelse(ratio[i] > 0.95, -0.15, 0.15), i, 
  s$Paper_Name[i], cex = 0.5, adj = ifelse(ratio[i] > 0.95, 1, 0), col = "gray50")}  
legend("right",c("TWFE\n(always treated removed)", "\nImputation Method\n"), cex=0.8, 
  pch = c(1, 16),  bty="n", col = 1)
graphics.off()


#########################################################
# Figure A3. How Inferential Methods Matter
#########################################################

load("./output/summary.RData")

d$c.twfe <- d$twfe/d$reported_se

pdf("graphs/_main/figA3_infer_cluster.pdf", width = 6, height = 6)
x0 <- c(1, 1.96, 5, 10, 20)
par(mar = c(4,4,1,1))
plot(1, type = "n",
  xlim = c(0, 1.3), ylim = c(0,1.3),
  xlab = "",
  ylab = "",
  axes = FALSE); 
box()
abline(c(0,1), col = 2, lty = 2)
abline(h = log10(1.96), v = log10(1.96), col = "gray30", lty = 3)
points(log10(abs(d$c.twfe)), log10(abs(d$z.twfe)), 
       pch = ifelse(abs(d$z.twfe)>1.96, 1, 17), 
       col = ifelse(abs(d$z.twfe)>1.96, 1, 2), cex = 0.8)
axis(1, at = log10(x0), labels = x0)
axis(2, at = log10(x0), labels = x0)
mtext("| TWFE Estimate / Reported SE |",1, 2.5)
mtext("| TWFE Estimate  / Cluster-Robust TWFE SE |",2, 2.5)
graphics.off()



pdf("graphs/_main/figA3_infer_boot.pdf", width = 6, height = 6)
x0 <- c(1, 1.96, 5, 10, 20)
par(mar = c(4,4,1,1))
plot(1, type = "n",
  xlim = c(0, 1.3), ylim = c(0,1.3),
  xlab = "",
  ylab = "",
  axes = FALSE); 
box()
abline(c(0,1), col = 2, lty = 2)
abline(h = log10(1.96), v = log10(1.96), col = "gray30", lty = 3)
points(log10(abs(d$c.twfe)), log10(abs(d$z.twfe.boot)), pch = ifelse(abs(d$z.twfe.boot)>1.96, 1, 17), col = ifelse(abs(d$z.twfe.boot)>1.96, 1, 2), cex = 0.8)
axis(1, at = log10(x0), labels = x0)
axis(2, at = log10(x0), labels = x0)
mtext("| TWFE Estimate / Reported SE |",1, 2.5)
mtext("| TWFE Estimate  / Bootstrapped TWFE SE |",2, 2.5)
graphics.off()


##############################################################
# Figure A4. Analytic vs Bootstrapped SEs for Various Methods
##############################################################

# Analytic SE vs Bootstrapped SE

rm(list = ls())
load("./output/summary.RData")
dim(d)
st <- which(d$Category == "staggered")
s <- d[st, ]

pdf("graphs/_main/figA4_boot_didm.pdf", width = 5, height = 5)
x <- abs(s$didm / s$didm_se)
y <- abs(s$didm / s$didm_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "DIDm")
mtext("|Estimate| / Analytical SE", 1, 2.5)
mtext("|Estimate| / Bootstrapped SE", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA4_boot_cs_never.pdf", width = 5, height = 5)
x <- abs(s$cs_never / s$cs_never_se)
y <- abs(s$cs_never / s$cs_never_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "CSDID (Never Treated)")
mtext("|Estimate| / Analytical SE", 1, 2.5)
mtext("|Estimate| / Bootstrapped SE", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA4_boot_cs_notyet.pdf", width = 5, height = 5)
x <- abs(s$cs_notyet / s$cs_notyet_se)
y <- abs(s$cs_notyet / s$cs_notyet_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "CSDID (Not Yet Treated)")
mtext("|Estimate| / Analytical SE", 1, 2.5)
mtext("|Estimate| / Bootstrapped SE", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA4_boot_iw.pdf", width = 5, height = 5)
x <- abs(s$iw / s$iw_se)
y <- abs(s$iw / s$iw_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Interaction Weighted")
mtext("|Estimate| / Analytical SE", 1, 2.5)
mtext("|Estimate| / Bootstrapped SE", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA4_boot_stack.pdf", width = 5, height = 5)
x <- abs(s$stack / s$stack_se)
y <- abs(s$stack / s$stack_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Stacked DID")
mtext("|Estimate| / Analytical SE", 1, 2.5)
mtext("|Estimate| / Bootstrapped SE", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()


##############################################################
# Figure A5. Power Comparison: Imputation vs Others
##############################################################   
                                                                                
## FEct vs Other estimators                                                      
                                                           
rm(list = ls())
load("./output/summary.RData")
dim(d)
st <- which(d$Category == "staggered")
s <- d[st, ]

pdf("graphs/_main/figA5_vsfect_twfe.pdf", width = 5, height = 5)
x <- abs(s$fect / s$fect_boot_se)
y <- abs(s$twfe / s$twfe_boot_se)
lim <- c(0, 10)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Imputation vs TWFE")
mtext("|Z-Score|: Imputation", 1, 2.5)
mtext("|Z-Score|: TWFE", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA5_vsfect_iw.pdf", width = 5, height = 5)
x <- abs(s$fect / s$fect_boot_se)
y <- abs(s$iw / s$iw_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Imputation vs IW")
mtext("|Z-Score|: Imputation", 1, 2.5)
mtext("|Z-Score|: IW", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA5_vsfect_cs_never.pdf", width = 5, height = 5)
x <- abs(s$fect / s$fect_boot_se)
y <- abs(s$cs_never / s$cs_never_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Imputation vs CSDID (Never Treated)")
mtext("|Z-Score|: Imputation", 1, 2.5)
mtext("|Z-Score|: CSDID (Never)", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA5_vsfect_cs_notyet.pdf", width = 5, height = 5)
x <- abs(s$fect / s$fect_boot_se)
y <- abs(s$cs_notyet / s$cs_notyet_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Imputation vs CSDID (Not Yet Treated)")
mtext("|Z-Score|: Imputation", 1, 2.5)
mtext("|Z-Score|: CSDID (Not Yet)", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA5_vsfect_didm.pdf", width = 5, height = 5)
x <- abs(s$fect / s$fect_boot_se)
y <- abs(s$didm / s$didm_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Imputation vs DIDm")
mtext("|Z-Score|: Imputation", 1, 2.5)
mtext("|Z-Score|: DIDm", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

pdf("graphs/_main/figA5_vsfect_stack.pdf", width = 5, height = 5)
x <- abs(s$fect / s$fect_boot_se)
y <- abs(s$stack / s$stack_boot_se)
lim <- c(0, 6)
par(mar = c(4,4,2,2))
plot(1, xlim = lim, ylim = lim, type = "n",
  xlab = "", ylab = "", main = "Imputation vs Stacked DID")
mtext("|Z-Score|: Imputation", 1, 2.5)
mtext("|Z-Score|: Stacked DID", 2, 2.5)
abline(c(0,1), col = 2, lty = 2, lwd = 0.8); 
abline(h = c(1.96), v = c(1.96), col = "gray", lty = 1, lwd = 1)
points(x, y, col =  1, pch = 17, cex = 1)
graphics.off()

##############################################
## Figure A6 Placebo Test & Robust CS
##############################################

# figures are directly produced by Rmarkdown files 
# and can be found in "graphs/honest_fect_placebo_gap/"

load("./output/summary.RData")
d$placebo_p <- round(d$placebo_p, 2)
d$Mbar_Placebo <- round(d$Mbar_Placebo, 2)
d[!is.na(d$placebo_p), c("Paper_Name", "placebo_p", "Mbar_Placebo")]

##############################################
## Figure A7 Tests for Carryover Effects
##############################################

# figures are directly produced by Rmarkdown files 
# and can be found in "graphs/carryover/"

load("./output/summary.RData")
d$carryover_p <- round(d$carryover_p, 2)
d[!is.na(d$carryover_p), c("Paper_Name", "carryover_p")]



##############################################################
# Figure A8. How carryover effects matter
##############################################################      

# Robust to remove 2 post-treatment periods

load("./output/summary.RData")
d$Paper_Index

names <- c("Clark", "Distelhorst", "GH", "hallyoder", "kilborn", "weschle")
s <- subset(d, Paper_Index %in% names)
dim(s)

sign(s$z.fect) * sign(s$z.fect_c) # no sign fliping


pdf("graphs/_main/figA8_carryover.pdf", width = 6, height = 6)
x0 <- c(0.5, 1, 1.96, 3, 10, 30)
par(mar = c(4,4,1,1))
plot(1, type = "n",
  xlim = c(0, 1.5), ylim = c(0, 1.5),
  xlab = "",
  ylab = "",
  axes = FALSE); 
box()
abline(c(0,1), col = 2, lty = 2)
abline(h = log10(1.96), v = log10(1.96), col = "gray30", lty = 3)
points(log10(abs(s$z.fect)), log10(abs(s$z.fect_c)), col = "gray", pch = 16, cex = 1)
points(log10(abs(s$z.fect)), log10(abs(s$z.fect_c)), cex = 1)
text(log10(abs(s$z.fect)), log10(abs(s$z.fect_c))-0.02, s$Paper_Name, col =  "gray30", cex = 0.5, adj = c(0.5,1))
axis(1, at = log10(x0), labels = x0)
axis(2, at = log10(x0), labels = x0)
mtext("|Z-score| from fect",1, 2.5)
mtext("|Z-score| from fect (dropping 2 post-treatement periods)",2, 2.5)
graphics.off()
