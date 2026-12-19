# Cost comparison: three strategies for a diagnostic test
# ALL NUMBERS ARE MADE UP, for learning only

# --- Inputs ---
population  <- 1000
prevalence  <- 0.10   # 10% have the disease
sensitivity <- 0.90   # test catches 90% of people with the disease
specificity <- 0.95   # test clears 95% of healthy people

cost_test  <- 20      # cost of one test
cost_treat <- 500     # cost of treating one person

qaly_healthy           <- 10   # QALYs for a healthy person
qaly_disease_untreated <- 8    # QALYs for a sick person, not treated
qaly_disease_treated   <- 9    # QALYs for a sick person, treated
qaly_loss_if_treated_healthy <- 0.05  # small harm if a healthy person is treated

# --- Who is in the population ---
diseased <- population * prevalence
healthy  <- population - diseased

# --- Strategy 1: treat no one ---
cost_none <- 0
qaly_none <- healthy * qaly_healthy + diseased * qaly_disease_untreated

# --- Strategy 2: treat everyone ---
cost_all <- population * cost_treat
qaly_all <- healthy * (qaly_healthy - qaly_loss_if_treated_healthy) +
  diseased * qaly_disease_treated

# --- Strategy 3: test, then treat positives ---
true_pos  <- diseased * sensitivity
false_neg <- diseased - true_pos
false_pos <- healthy * (1 - specificity)
true_neg  <- healthy - false_pos

cost_test_treat <- population * cost_test + (true_pos + false_pos) * cost_treat
qaly_test_treat <- true_pos  * qaly_disease_treated +
  false_neg * qaly_disease_untreated +
  false_pos * (qaly_healthy - qaly_loss_if_treated_healthy) +
  true_neg  * qaly_healthy

# --- Put the results in a table ---
results <- data.frame(
  strategy = c("Treat no one", "Test then treat", "Treat everyone"),
  cost     = c(cost_none, cost_test_treat, cost_all),
  qalys    = c(qaly_none, qaly_test_treat, qaly_all)
)

# Net monetary benefit: how much each strategy is worth if
# one QALY is valued at the threshold below (made-up threshold)
threshold <- 30000
results$nmb <- results$qalys * threshold - results$cost

print(results)
