# Replicate Chiu et al (2025) Figure 1


######################
### Staggered
######################

mycol <- rep(1, 3)
# ideal
set.seed(123)
n <- 15
e.sd <- 0.09
x0 <- c(1:n)
t2 <- 6
t3 <- 10
d2 <- c(rep(0,t2), rep(1, n-t2))
d3 <- c(rep(0,t3), rep(1, n-t3))
dd2 <- which(d2==1)
dd3 <- which(d3==1)
y1 <- 1 + x0 * 0.5 + rnorm(n, 0, e.sd)
y2.0 <- 2.5 + x0 * 0.5 + rnorm(n, 0, e.sd)
y2 <- y2.0  + d2 * 3
y3.0 <- 8 + x0 * 0.5 + rnorm(n, 0, e.sd)
y3 <- y3.0 + d3 * 3
pdf("./graphs/_main/fig1_toy1.pdf", height = 6, width = 6)
par(mar = c(4,4,2,2))
plot(1, type = "n", xlim = c(0.5,n+0.5), ylim = c(0.5, 20), axes = FALSE,
  xlab = "", ylab = "")
mtext("Time", 1, 2.5)
mtext("Outcome", 2, 2.5)
box(); axis(2); axis(1, at = seq(1, 15, by = 2))
lines(x0, y1, col = mycol[1]); points(x0, y1, col = mycol[1])
lines(x0, y2, col = mycol[2]); points(x0, y2, col = mycol[2]); points(x0[dd2], y2[dd2], pch = 16, col = mycol[2])
lines(x0[c(dd2[1]-1, dd2)], y2.0[c(dd2[1]-1, dd2)], lty = 2, col = mycol[2]); points(x0[dd2], y2.0[dd2], col = mycol[2], pch = 2)
lines(x0, y3, col = mycol[3]); points(x0, y3, col = mycol[3]); points(x0[dd3], y3[dd3], pch = 16, col = mycol[3])
lines(x0[c(dd3[1]-1, dd3)], y3.0[c(dd3[1]-1, dd3)], lty = 2, col = mycol[3]); points(x0[dd3], y3.0[dd3], col = mycol[3], pch = 2)
text(4, 1.8, "A", col = mycol[1])
text(4, 6, "B", col = mycol[2])
text(4, 11, "C", col = mycol[3])
graphics.off()

# not ideal
set.seed(123)
n <- 15
e.sd <- 0.09
x0 <- c(1:n)
t2 <- 6
t3 <- 10
d2 <- c(rep(0,t2), rep(1, n-t2))
d3 <- c(rep(0,t3), rep(1, n-t3))
dd2 <- which(d2==1)
dd3 <- which(d3==1)
te2 <- c(rep(0,t2), 1+c(1:(n-t2))*0.5)
te3 <- c(rep(0,t3), 3-c(1:(n-t3))*0.2)
y1 <- 1 + x0 * 0.5 + rnorm(n, 0, e.sd)
y2.0 <- 2.5 + x0 * 0.5 + rnorm(n, 0, e.sd)
y2 <- y2.0 + te2
y3.0 <- 8 + x0 * 0.5 + rnorm(n, 0, e.sd) 
y3 <- y3.0 + te3
pdf("./graphs/_main/fig1_toy2.pdf", height = 6, width = 6)
par(mar = c(4,4,2,2))
plot(1, type = "n", xlim = c(0.5,n+0.5), ylim = c(0.5, 20), axes = FALSE,
  xlab = "", ylab = "")
mtext("Time", 1, 2.5)
mtext("Outcome", 2, 2.5)
box(); axis(2); axis(1, at = seq(1, 15, by = 2))
lines(x0, y1, col = mycol[1]); points(x0, y1, col = mycol[1])
lines(x0, y2, col = mycol[2]); points(x0, y2, col = mycol[2]); points(x0[dd2], y2[dd2], pch = 16, col = mycol[2])
lines(x0[c(dd2[1]-1, dd2)], y2.0[c(dd2[1]-1, dd2)], lty = 2, col = mycol[2]); points(x0[dd2], y2.0[dd2], col = mycol[2], pch = 2)
lines(x0, y3, col = mycol[3]); points(x0, y3, col = mycol[3]); points(x0[dd3], y3[dd3], pch = 16, col = mycol[3])
lines(x0[c(dd3[1]-1, dd3)], y3.0[c(dd3[1]-1, dd3)], lty = 2, col = mycol[3]); points(x0[dd3], y3.0[dd3], col = mycol[3], pch = 2)
text(4, 1.8, "A", col = mycol[1])
text(4, 6, "B", col = mycol[2])
text(4, 11, "C", col = mycol[3])
graphics.off()

######################
### General
######################

# ideal
set.seed(123)
n <- 15
e.sd <- 0.09
x0 <- c(1:n)
d2 <- d3 <- rep(0, n)
t2 <- c(7:11)
t3 <- c(3, 9)
te2 <- c(rep(0,6), rep(1,5), rep(0,4)) * 3
te3 <- c(0, 0, 1, 0, 0, 0, 0, 0, 1, rep(0,6)) * 3
d2[t2] <- 1
d3[t3] <- 1
dd2 <- which(d2==1)
dd3 <- which(d3==1)
dd2.plus <- 6:12
dd3.plus <- c(2:4,8:10)
y1 <- 0.8 + x0 * 0.5 + rnorm(n, 0, e.sd)
y2.0 <- 3 + x0 * 0.5 + rnorm(n, 0, e.sd)
y2 <- y2.0 + te2
y3.0 <- 8 + x0 * 0.5 + rnorm(n, 0, e.sd)
y3 <- y3.0 + te3
pdf("./graphs/_main/fig1_toy3.pdf", height = 6, width = 6)
par(mar = c(4,4,2,2))
plot(1, type = "n", xlim = c(0.5,n+0.5), ylim = c(0.5, 20), axes = FALSE,
  xlab = "", ylab = "")
mtext("Time", 1, 2.5)
mtext("Outcome", 2, 2.5)
box(); axis(2); axis(1, at = seq(1, 15, by = 2))
lines(x0, y1, col = mycol[1]); points(x0, y1, col = mycol[1])
lines(x0, y2, col = mycol[2]); points(x0, y2, col = mycol[2]); points(x0[dd2], y2[dd2], pch = 16, col = mycol[2])
lines(x0[dd2.plus], y2.0[dd2.plus], lty = 2, col = mycol[2]); points(x0[dd2], y2.0[dd2], col = mycol[2], pch = 2)
lines(x0, y3, col = mycol[3]); points(x0, y3, col = mycol[3]); points(x0[dd3], y3[dd3], pch = 16, col = mycol[3])
lines(x0[dd3.plus], y3.0[dd3.plus], lty = 2, col = mycol[3]); points(x0[dd3], y3.0[dd3], col = mycol[3], pch = 2)
text(4, 1.8, "A", col = mycol[1])
text(4, 5.8, "B", col = mycol[2])
text(4, 9.2, "C", col = mycol[3])
graphics.off()



# not ideal
set.seed(123)
n <- 15
e.sd <- 0.09
x0 <- c(1:n)
d2 <- d3 <- rep(0, n)
t2 <- c(7:11)
t3 <- c(3, 9)
te2 <- c(rep(0,5), 0.5, 1, 0.8, 0.6, 0.4, 0.2, rep(0,4)) * 3
te3 <- c(0, 0, 1, 0.5, 0, 0, 0, 0, 0.4, 0.2, 0, 0, 0, 0, 0) * 3
d2[t2] <- 1
d3[t3] <- 1
dd2 <- which(d2==1)
dd3 <- which(d3==1)
dd2.plus <- 5:12
dd2.plus2 <- 6:11
dd3.plus <- c(2:4,8:11)
dd3.plus2 <- c(3:4,9:10)
y1 <- 2 + x0 * 0.3 + rnorm(n, 0, e.sd)
y2.0 <- 3 + x0 * 0.6 + rnorm(n, 0, e.sd)
y2 <- y2.0 + te2
y3.0 <- 7 + x0 * 0.8  + rnorm(n, 0, e.sd)
y3 <- y3.0 + te3
pdf("./graphs/_main/fig1_toy4.pdf", height = 6, width = 6)
par(mar = c(4,4,2,2))
plot(1, type = "n", xlim = c(0.5,n+0.5), ylim = c(0.5, 20), axes = FALSE,
  xlab = "", ylab = "")
mtext("Time", 1, 2.5)
mtext("Outcome", 2, 2.5)
box(); axis(2); axis(1, at = seq(1, 15, by = 2))
lines(x0, y1, col = mycol[1]); points(x0, y1, col = mycol[1])
lines(x0, y2, col = mycol[2]); points(x0, y2, col = mycol[2]); points(x0[dd2], y2[dd2], pch = 16, col = mycol[2])
lines(x0[dd2.plus], y2.0[dd2.plus], lty = 2, col = mycol[2]); points(x0[dd2.plus2], y2.0[dd2.plus2], col = mycol[2], pch = 2)
lines(x0, y3, col = mycol[3]); points(x0, y3, col = mycol[3]); points(x0[dd3], y3[dd3], pch = 16, col = mycol[3])
lines(x0[dd3.plus], y3.0[dd3.plus], lty = 2, col = mycol[3]); points(x0[dd3.plus2], y3.0[dd3.plus2], col = mycol[3], pch = 2)
text(4, 1.8, "A", col = mycol[1])
text(4, 6.2, "B", col = mycol[2])
text(4, 9.6, "C", col = mycol[3])
graphics.off()

