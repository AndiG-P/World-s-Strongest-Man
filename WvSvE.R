w <- c(1, 2, 2, 2, 2, 2, 2, 1, 1, 2, 2, 3, 2, 1, 1, 3, 2, 2, 2, 2, 2)
s <- c(5, 5, 5, 5, 4, 4, 4, 5, 5, 3, 3, 3, 4, 4, 4, 2, 4, 3, 2, 2, 3)
e <- c(1, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 0, 0, 1, 1, 1, 0, 1, 1, 1, 0)
t <- c(7, 7, 7, 7, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 5, 5, 5)
x <- 2006:2026

plot(x, w,
     type = "n",
     xaxt = "n",
     pch = 21,
     cex = 2.5,
     ylim = c(-1,8),
     xlab = 'Year', ylab = 'Number of Events')
lines(x, w, type = "l", col = "red", lwd = 2)
lines(x, s, type = "l", col = "blue", lwd = 2)
lines(x, e, type = "l", col = "green", lwd = 2)
lines(x, t, type = "l", col = "black", lwd = 2)
axis(1, at = 2006:2026)
legend("topright", legend = c("Weight", "Speed", "Endurance", "Total"), 
       col = c("red", "blue", "green", "black"), 
       lty = 1)
