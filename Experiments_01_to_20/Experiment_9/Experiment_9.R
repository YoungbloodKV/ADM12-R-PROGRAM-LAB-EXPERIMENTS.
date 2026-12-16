suppressPackageStartupMessages({
  library(ggplot2)
  library(MASS)
  library(nnet)
})

cat("EXPERIMENT 9 - Ordered and Unordered Factors\n")

dm <- as.data.frame(diamonds)

# Step 1: Inspect and manipulate factors
for (v in c("cut", "color", "clarity")) {
  cat(v, "ordered =", is.ordered(dm[[v]]), "\n")
  print(levels(dm[[v]]))
}

cut_u <- factor(dm$cut, ordered = FALSE)
cut_u <- relevel(cut_u, ref = "Ideal")

clarity3 <- dm$clarity
levels(clarity3) <- list(
  Low = c("I1", "SI2", "SI1"),
  Mid = c("VS2", "VS1"),
  High = c("VVS2", "VVS1", "IF")
)

print(table(clarity3))

carat_band <- cut(
  dm$carat,
  breaks = c(0, 0.5, 1, 1.5, 2, Inf),
  right = FALSE,
  labels = c("<0.5", "0.5-1", "1-1.5", "1.5-2", "2+")
)

print(table(carat_band))
print(tapply(dm$price, list(dm$cut, carat_band), median))

# Step 2: Model matrix
lv <- data.frame(
  cut = factor(
    levels(dm$cut),
    levels = levels(dm$cut),
    ordered = TRUE
  )
)

print(model.matrix(~ cut, lv))

print(model.matrix(
  ~ cut, lv,
  contrasts.arg = list(cut = "contr.treatment")
))

print(model.matrix(
  ~ cut, lv,
  contrasts.arg = list(cut = "contr.sum")
))

# Step 3: Linear models
form <- log(price) ~ log(carat) + cut + color + clarity

schemes <- list(
  polynomial = "contr.poly",
  treatment = "contr.treatment",
  sum = "contr.sum"
)

fits <- lapply(schemes, function(s) {
  lm(
    form,
    data = dm,
    contrasts = list(cut = s, color = s, clarity = s)
  )
})

for (s in names(fits)) {
  print(coef(fits[[s]])[grep("^cut", names(coef(fits[[s]])))])
}

print(sapply(fits, function(f) summary(f)$r.squared))

print(isTRUE(all.equal(
  fitted(fits$polynomial),
  fitted(fits$treatment)
)))

print(isTRUE(all.equal(
  fitted(fits$treatment),
  fitted(fits$sum)
)))

boxplot(
  log(price) ~ cut,
  data = dm,
  col = "lightblue",
  ylab = "log(price)",
  main = "log(price) by cut"
)

# Step 4: Ordinal model
print(sum(housing$Freq))

plr <- polr(
  Sat ~ Infl + Type + Cont,
  weights = Freq,
  data = housing,
  Hess = TRUE
)

print(summary(plr))

or <- exp(cbind(
  OR = coef(plr),
  suppressMessages(confint(plr))
))

print(round(or, 3))

newd <- expand.grid(
  Infl = levels(housing$Infl),
  Type = "Tower",
  Cont = "High"
)

print(cbind(
  newd,
  round(predict(plr, newd, type = "probs"), 3)
))

mn <- multinom(
  Sat ~ Infl + Type + Cont,
  weights = Freq,
  data = housing,
  trace = FALSE
)

print(AIC(plr))
print(AIC(mn))

lr <- deviance(plr) - deviance(mn)

dfd <- length(coef(mn)) -
  (length(coef(plr)) + length(plr$zeta))

print(pchisq(lr, dfd, lower.tail = FALSE))

# Step 5: Factor pitfalls
cyl_f <- factor(mtcars$cyl)

print(levels(cyl_f))
print(as.numeric(cyl_f)[1:6])

print(as.numeric(as.character(cyl_f))[1:6])

print(mean(as.numeric(cyl_f)))

print(mean(as.numeric(as.character(cyl_f))))

sub <- subset(dm, cut %in% c("Ideal", "Premium"))

print(table(sub$cut))
print(table(droplevels(sub)$cut))