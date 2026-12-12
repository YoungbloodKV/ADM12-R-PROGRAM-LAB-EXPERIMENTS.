# Outputs are saved beside this standalone program.
local({
  a <- commandArgs(trailingOnly = FALSE)
  f <- grep('^--file=', a, value = TRUE)
  p <- if (length(f)) sub('^--file=', '', f[1]) else tryCatch(sys.frame(1)$ofile, error=function(e) NULL)
  if (!is.null(p)) setwd(dirname(normalizePath(p)))
})
# Experiment 5: Simple Linear Regression - supplementary to supplied labs 1-4
# Aim: fit and evaluate stopping distance against speed.
# Reference: https://stat.ethz.ch/R-manual/R-devel/library/stats/html/lm.html
# Steps: inspect data, split, fit, predict, evaluate, plot and interpret.
data(cars)
str(cars)
print(summary(cars))
set.seed(123)
i <- sample(seq_len(nrow(cars)),35)
train <- cars[i, ]
test <- cars[-i, ]
model <- lm(dist ~ speed, data=train)
print(summary(model))
pred <- predict(model, test)
print(data.frame(test, predicted=pred))
cat("Test RMSE (feet):",sqrt(mean((test$dist-pred)^2)),"\n")
cat("Test MAE (feet):",mean(abs(test$dist-pred)),"\n")
print(predict(model,data.frame(speed=c(10,15,20)),interval="prediction"))
png("exp5_regression.png",width=1200,height=600)
par(mfrow=c(1,2))
plot(train$speed,train$dist,xlab="Speed (mph)",ylab="Distance (feet)",main="Training regression",col="blue",pch=19)
abline(model,col="red")
plot(fitted(model),residuals(model),xlab="Fitted distance",ylab="Residual",main="Residual diagnostics",col="purple",pch=19)
abline(h=0,lty=2)
invisible(dev.off())
cat("Result: regression fitted and evaluated on held-out observations. Check linearity, independence and constant error variance; normal errors are assumed for inference. Historical data are illustrative only.\n")
while (dev.cur() > 1L) invisible(dev.off())
