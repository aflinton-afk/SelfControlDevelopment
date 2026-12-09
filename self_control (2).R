# Childhood self-control: illustrative drift diffusion model
# Base R only. Run in RStudio using Source. Press Esc to stop looping.
set.seed(42)
ages <- c(4, 7, 10)
drift <- c(0.12, 0.32, 0.55)
dt <- 0.025; bound <- 1; noise <- 0.65
steps <- 161; time <- (0:(steps-1))*dt
paths <- matrix(0, steps, length(ages))
for (j in seq_along(ages)) {
  for (i in 2:steps) {
    old <- paths[i-1,j]
    paths[i,j] <- if (abs(old) >= bound) old else
      max(-bound, min(bound, old + drift[j]*dt + noise*sqrt(dt)*rnorm(1)))
  }
}
# A shared CSV makes the R animation match the supplied GIF exactly.
# If the CSV is not in your working directory, the simulated paths above are used.
if (file.exists('self_control_data.csv')) {
  d <- read.csv('self_control_data.csv')
  time <- d$time; paths <- as.matrix(d[,c('age4','age7','age10')]); steps <- length(time)
}
cols <- c('#D97706','#2563EB','#15803D')
draw_frame <- function(k) {
  plot(NA, xlim=c(0,4), ylim=c(-1.28,1.28), xlab='Decision time (seconds)',
       ylab='Accumulated evidence', main='Development of self-control in children',
       sub='Illustrative simulation: higher age, stronger self-control drift')
  abline(h=c(-1,1), lty=2, col='gray40'); abline(h=0,col='gray85')
  text(0.08,1.13,'Self-controlled choice',adj=0,cex=.85)
  text(0.08,-1.13,'Impulsive choice',adj=0,cex=.85)
  for (j in seq_along(ages)) {
    lines(time[1:k],paths[1:k,j],col=cols[j],lwd=3)
    points(time[k],paths[k,j],pch=19,col=cols[j])
  }
  legend('bottomright',legend=paste('Age',ages),col=cols,lwd=3,bty='n',cex=.85)
}
# Animation stays on the default RStudio graphics device (no windows() or dev.new()).
# Set repeat_animation <- FALSE to play just once.
repeat_animation <- TRUE
repeat {
  for (k in seq(1,steps,by=4)) {
    draw_frame(k)
    Sys.sleep(0.075)
    flush.console()
  }
  Sys.sleep(1)
  if (!repeat_animation) break
}
