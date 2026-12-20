w26 <- mean(152, 148, 166, 140, 160, 154, 162, 180, 159, 179)
w25 <- mean(147, 148, 166, 133, 165, 180, 155, 173, 130, 155)
w24 <- mean(147, 133, 162, 160, 179, 180, 159, 150, 145, 149)
w23 <- mean(145, 155, 132, 160, 180, 155, 161, 151, 136, 188)
w22 <- mean(143, 152, 186, 166, 136, 155, 193, 154, 154, 142)
w21 <- mean(180, 160, 180, 150, 155, 142, 151, 170, 130, 161)
w20 <- mean(175, 142, 136, 195, 155, 143, 164, 127, 152, 150)
w19 <- mean(160, 161, 153, 155, 198, 155, 170, 145, 150, 205)
w18 <- mean(150, 197, 155, 170, 150, 200, 158, 145, 186, 180)
w17 <- mean(152, 155, 206, 170, 139, 197, 180, 196, 160, 145)
w16 <- mean(145, 197, 145, 155, 142, 195, 151, 191, 160, 145)
w15 <- mean(197, 155, 164, 193, 183, 174, 155, 150, 140, 138)
w14 <- mean(197, 164, 180, 177, 175, 160, 153, 180, 159, 145)
w13 <- mean(188, 180, 181, 186, 153, 183, 182, 140, 152, 160)
w12 <- mean(195, 155, 200, 181, 181, 182, 143, 154, 147, 147)
w11 <- mean(188, 200, 188, 157, 190, 170, 132, 147, 155, 152)
w10 <- mean(184, 183, 145, 185, 160, 147, 155, 152, 136, 127)
w09 <- mean(173, 170, 140, 170, 160, 155, 136, 142, 156, 143)
w08 <- mean(186, 159, 155, 136, 127, 142, 165, 150, 145, 137)
w07 <- mean(140, 175, 159, 142, 147, 162, 148, 156, 147, 145)
w06 <- mean(140, 190, 142, 151, 150, 150, 145, 135, 131, 124)

y <- c(w06, w07, w08, w09, w10, w11, w12, w13, w14, w15, w16, w17, w18, w19, w20, w21, w22, w23, w24, w25, w26)
n <- length(y)
ybar <- mean(y)
s2 <- var(y)
ygrid <- seq(ybar - 3*sqrt(s2), ybar + 3*sqrt(s2), length=1000)


c <- 10
bins <- seq(min(y), max(y), length=c + 1) ## c + 1 endpoints give c bins
mids <- bins[-11] + diff(bins)/2 ## for visuals later

bins[1] <- -Inf
bins[c + 1] <- Inf

o <- p <- rep(NA, c)
for(i in 1:c) {
  p[i] <- pnorm(bins[i + 1], ybar, sqrt(s2))
  p[i] <- p[i] - pnorm(bins[i], ybar, sqrt(s2))
  o[i] <- sum(y < bins[i + 1] & y >= bins[i])
}

sfun <- stepfun(c(bins[-c(1,c + 1)]), p)
plot(sfun, xlab="y", ylab="bins & truth", main="",
     xlim=range(ygrid), ylim=c(0, 0.16), lwd=2)
lines(ygrid, 4.25*dnorm(ygrid, ybar, sqrt(s2)), col=2, lty=2, lwd=2)
text(mids, rep(0.02, length(mids)), o)
text(23, 0.02, "o:")
legend("topleft", "p", lwd=2, bty="n")
legend("topright", "MLE Gauss", col=2, lty=2, lwd=2, bty="n")

e <- p*n
x2 <- sum((o - e)^2/e)

N <- 10000
X2s <- rep(NA, N)
for(i in 1:N) {
  Os <- rmultinom(1, size=n, prob=p)
  X2s[i] <- sum((Os - e)^2/e)
}

c(mc=mean(X2s > x2), math=pchisq(x2, c - 1, lower.tail=FALSE),
  lib.mc=chisq.test(o, p=p, simulate.p=TRUE)$p.val)