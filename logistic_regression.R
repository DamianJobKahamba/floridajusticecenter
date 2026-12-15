# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$county <- relevel(d$county, ref = "Broward")
d$case_type <- relevel(d$case_type, ref = "Record sealing")
d$referral <- relevel(d$referral, ref = "Court")
fit <- glm(completed_6m ~ county + case_type + referral + scale(docs_ready) + scale(days_to_filing) + scale(age), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$completed_6m == 1); n0 <- sum(d$completed_6m == 0)
cat("AUC:", round((sum(r[d$completed_6m == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
