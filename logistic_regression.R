# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$setting <- relevel(d$setting, ref = "Community event")
d$language <- relevel(d$language, ref = "English")
fit <- glm(tested_after_outreach ~ setting + language + scale(age) + scale(followups), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$tested_after_outreach == 1); n0 <- sum(d$tested_after_outreach == 0)
cat("AUC:", round((sum(r[d$tested_after_outreach == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
