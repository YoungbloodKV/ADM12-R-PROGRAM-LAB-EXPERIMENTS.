cat("EXPERIMENT 10 - Arrays and Matrix Algebra\n")

# Step 1: UCB Admissions
A <- UCBAdmissions

print(dim(A))
print(dimnames(A))

print(A[, , "A"])

overall <- apply(A, c(1, 2), sum)
print(overall)

overall_rate <- overall["Admitted", ] / colSums(overall)
print(round(overall_rate, 3))

dept_rate <- apply(A, c(2, 3), function(v) {
  v["Admitted"] / sum(v)
})

print(round(dept_rate, 3))

print(colnames(dept_rate)[
  dept_rate["Female", ] > dept_rate["Male", ]
])

applicants <- apply(A, c(2, 3), sum)
print(applicants)

B <- aperm(A, c(3, 2, 1))
print(dim(B))

barplot(
  dept_rate,
  beside = TRUE,
  col = c("steelblue", "salmon"),
  ylim = c(0, 1),
  legend.text = TRUE,
  args.legend = list(x = "topright", bty = "n"),
  xlab = "Department",
  ylab = "Admission rate",
  main = "Admission Rate by Department"
)

# Step 2: Normal equations
y <- longley$Employed

X <- cbind(
  Intercept = 1,
  as.matrix(longley[, names(longley) != "Employed"])
)

beta_ne <- solve(crossprod(X), crossprod(X, y))

beta_lm <- coef(lm(Employed ~ ., data = longley))

print(data.frame(
  normal_equations = beta_ne[, 1],
  lm = beta_lm
))

print(max(abs(beta_ne - beta_lm)))

# Step 3: QR decomposition
qrX <- qr(X)

beta_qr <- qr.coef(qrX, y)

print(beta_qr)
print(qrX$rank)

print(max(abs(beta_qr - beta_lm)))

print(kappa(X, exact = TRUE))
print(kappa(crossprod(X), exact = TRUE))

cm <- cor(longley[, -7])
cm[upper.tri(cm, diag = TRUE)] <- NA

hi <- which(abs(cm) > 0.95, arr.ind = TRUE)

print(data.frame(
  var1 = rownames(cm)[hi[, 1]],
  var2 = colnames(cm)[hi[, 2]],
  r = round(cm[hi], 4)
))

Xr <- X

Xr[, c(
  "GNP.deflator",
  "GNP",
  "Unemployed",
  "Armed.Forces",
  "Population"
)] <- signif(
  Xr[, c(
    "GNP.deflator",
    "GNP",
    "Unemployed",
    "Armed.Forces",
    "Population"
  )],
  3
)

beta_r <- qr.coef(qr(Xr), y)

print(data.frame(
  original = beta_qr,
  rounded = beta_r,
  pct_change = 100 * (beta_r - beta_qr) / abs(beta_qr)
))

# Step 4: PCA using eigen()
Z <- scale(state.x77)

S <- cov(Z)

e <- eigen(S)

var_exp <- e$values / sum(e$values)

print(e$values)

print(rbind(
  proportion = var_exp,
  cumulative = cumsum(var_exp)
))

loadings <- e$vectors

dimnames(loadings) <- list(
  colnames(Z),
  paste0("PC", 1:8)
)

print(loadings[, 1:2])

scores <- Z %*% loadings

pc <- prcomp(state.x77, scale. = TRUE)

print(all.equal(
  abs(unname(pc$rotation)),
  abs(unname(loadings))
))

print(all.equal(
  abs(unname(pc$x)),
  abs(unname(scores))
))

print(head(sort(
  scores[, 1],
  decreasing = TRUE
), 5))

par(mfrow = c(1, 2))

plot(
  var_exp,
  type = "b",
  pch = 19,
  xlab = "Component",
  ylab = "Proportion of variance",
  main = "Scree Plot"
)

biplot(
  pc,
  cex = c(0.55, 0.8),
  main = "Biplot of state.x77"
)

par(mfrow = c(1, 1))

# Step 5: SVD rank-2 approximation
sv <- svd(Z)

Z2 <- sv$u[, 1:2] %*%
  diag(sv$d[1:2]) %*%
  t(sv$v[, 1:2])

kept <- sum(sv$d[1:2]^2) / sum(sv$d^2)

print(sv$d)

cat(
  "Rank-2 approximation keeps",
  round(100 * kept, 1),
  "% variation\n"
)

print(cumsum(var_exp)[2])

print(norm(Z - Z2, "F") / norm(Z, "F"))

cols <- c("Income", "Illiteracy", "Murder")
rows <- c("Alaska", "Texas", "Iowa")

orig_vs_rank2 <- data.frame(
  state = rep(rows, each = length(cols)),
  variable = rep(cols, length(rows)),
  original = as.vector(t(Z[rows, cols])),
  rank2 = as.vector(t(
    Z2[
      match(rows, rownames(Z)),
      match(cols, colnames(Z))
    ]
  ))
)

print(orig_vs_rank2)