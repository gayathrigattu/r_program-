# HMEQ decision trees - Assignment 3
# Gayathri Gattu
# Run: Rscript rthird.R [path/to/HMEQ_Scrubbed.csv] [optional_output.pdf]
# Requires rpart and rpart.plot (install.packages(c("rpart","rpart.plot"))).
# The accompanying scrubbed data was produced using the Assignment 2
# median/regression imputation, missing indicators and one-hot encoding.
# All figures, tables, and narrative in the PDF are generated below.
# A stratified 70/30 split is used for all models; the same test rows
# are used for every comparison. The two targets are never used as
# predictors. Missingness indicators are available predictor features.
# Since preprocessing occurred before this split, scores are educational
# estimates, not independent production validation.

library(rpart)
library(rpart.plot)

text_pages <- function(title, lines) {
  lines <- gsub("\t", "    ", lines, fixed = TRUE)
  lines <- unlist(lapply(lines, function(s)
    if (nchar(s) <= 105) s else strwrap(s, width = 105)), use.names = FALSE)
  if (!length(lines)) lines <- "(No records)"
  k <- 37L
  n <- ceiling(length(lines) / k)
  for (i in seq_len(n)) {
    chunk <- lines[((i - 1L) * k + 1L):min(i * k, length(lines))]
    par(mar = c(1, 1, 1, 1), family = "sans")
    plot.new()
    plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
    text(0.035, 0.96, if (n > 1L) paste0(title, " (", i, "/", n, ")") else title,
         adj = c(0, 1), font = 2, cex = 1.24, col = "#12365B")
    text(rep(0.035, length(chunk)), 0.90 - (seq_along(chunk)-1L)*0.022,
         chunk, adj = c(0, 1), family = "mono", cex = 0.83)
  }
}
report <- function(title, expr) {
  lines <- capture.output(eval.parent(substitute(expr)))
  cat("\n", title, "\n", paste(lines, collapse = "\n"), "\n", sep = "")
  text_pages(title, lines)
}
tree_plot <- function(tree, title, subtitle) {
  par(mar = c(1, 1, 4, 1), family = "sans")
  classification <- tree$method == "class"
  # Include class probabilities and node percentages for classification;
  # include predicted loss and node percentages for regression.
  rpart.plot(tree, main = title, type = 2, extra = if (classification) 104 else 101,
             fallen.leaves = TRUE, box.palette = if (classification) "Blues" else "Greens",
             branch.col = "#315D7E", shadow.col = "gray85", digits = 4,
             tweak = 1.05, roundint = FALSE)
  mtext(subtitle, side = 1, line = -0.7, cex = 0.82, col = "#315D7E")
}
importance <- function(tree) {
  v <- tree$variable.importance
  if (is.null(v) || !length(v)) return(data.frame(Variable = character(), Importance = numeric()))
  v <- sort(v, decreasing = TRUE)
  data.frame(Variable = names(v), Importance = round(unname(v), 2),
             row.names = NULL)
}
top_variables <- function(tree, n = 3L) {
  a <- importance(tree)
  if (nrow(a)) paste(head(a$Variable, n), collapse = ", ") else "none (root-only tree)"
}
# AUC uses average ranks for tied probabilities; ROC groups equal scores
# so ties do not inflate discrimination. Both metrics use held-out cases.
roc_points <- function(actual, score) {
  stopifnot(length(actual) == length(score), all(actual %in% c(0,1)),
            all(is.finite(score)))
  p <- sum(actual == 1); n <- sum(actual == 0)
  stopifnot(p > 0, n > 0)
  ranks <- rank(score, ties.method = "average")
  auc <- (sum(ranks[actual == 1]) - p * (p + 1) / 2) / (p*n)
  ord <- order(score, decreasing = TRUE)
  ends <- c(which(diff(score[ord]) != 0), length(score))
  list(fpr = c(0, cumsum(actual[ord] == 0)[ends]/n),
       tpr = c(0, cumsum(actual[ord] == 1)[ends]/p), auc = auc)
}
rmse <- function(actual, predicted) sqrt(mean((actual-predicted)^2))
# Describe the terminal node with the greatest predicted outcome.
# This reports the actual learned rule, not causal claims about borrowers.
leaf_profile <- function(tree, classification = FALSE) {
  leaves <- which(tree$frame$var == "<leaf>")
  vals <- if (classification) tree$frame$yval2[leaves, 5] else tree$frame$yval[leaves]
  best <- leaves[which.max(vals)]
  node <- as.integer(row.names(tree$frame)[best])
  route <- path.rpart(tree, nodes = node, print.it = FALSE)[[1]]
  cat("Highest predicted outcome leaf (training data): node", node, "\n")
  cat("Decision path:", paste(route, collapse = " -> "), "\n")
  cat("Training observations in this leaf:", tree$frame$n[best], "\n")
  cat(if (classification) "Estimated default probability:" else "Predicted loss amount:",
      round(max(vals), 4), "\n")
}

main <- function(input = "HMEQ_Scrubbed.csv", output = "HMEQ_tree_output.pdf") {
  options(width = 100)
  # STEP 1: data structure, summary, first six records and missing counts.
  df <- read.csv(input, stringsAsFactors = FALSE, check.names = TRUE)
  targets <- c("TARGET_BAD_FLAG", "TARGET_LOSS_AMT")
  stopifnot(all(targets %in% names(df)), !anyNA(df),
            all(df$TARGET_BAD_FLAG %in% c(0,1)),
            all(is.finite(df$TARGET_LOSS_AMT)), all(df$TARGET_LOSS_AMT >= 0))
  # Preserve original numeric flags for the descriptive reports.
  pdf(output, width = 11, height = 8.5, onefile = TRUE,
      title = "HMEQ Decision Tree Analysis - Gayathri Gattu")
  on.exit(dev.off(), add = TRUE)
  report("Step 1 | HMEQ data and analysis design", {
    cat("Gayathri Gattu - Assignment 3\n\n")
    cat("Data file:", basename(input), "\n")
    cat("Records:", nrow(df), " | Variables:", ncol(df), "\n")
    cat("Missing values:", sum(is.na(df)), "\n")
    cat("TARGET_BAD_FLAG: 0 = good loan, 1 = default/bad loan.\n")
    cat("TARGET_LOSS_AMT: loss amount associated with default.\n")
    cat("The data dictionary defines LOAN as loan amount, DEBTINC as debt-to-income\n")
    cat("ratio, DELINQ as number of late payments and DEROG as derogatory loans.\n")
    cat("IMP_ fields contain imputed values; M_ fields mark missing original values.\n")
    cat("FLAG_ variables encode categories from REASON and JOB.\n")
    cat("\nData is the advanced scrubbed file from Assignment 2, not the instructor's\n")
    cat("pre-scrubbed file. It uses median imputation, regression for DEBTINC, missing\n")
    cat("indicators and one-hot encoding. Outcomes never enter predictor formulas.\n")
    cat("\nA 70/30 stratified split with seed 123 is used for all comparisons.\n")
    cat("The same unseen test rows provide AUC and RMSE for each model.\n")
    cat("Preprocessing was fitted before the split; a production study should fit\n")
    cat("imputation exclusively on training data. Results are illustrative.\n")
  })
  report("Step 1 | Structure (str)", str(df))
  report("Step 1 | Summary", print(summary(df)))
  report("Step 1 | First six records", print(head(df, 6)))
  report("Step 1 | Missing counts", print(colSums(is.na(df))))

  # Split separately within each observed class to preserve stratification.
  set.seed(123)
  idx <- sort(unlist(lapply(split(seq_len(nrow(df)), df$TARGET_BAD_FLAG),
                            function(i) sample(i, floor(0.70*length(i))))))
  train <- df[idx, , drop = FALSE]
  test <- df[-idx, , drop = FALSE]
  x <- setdiff(names(df), targets)
  # Classification needs a factor; regression uses the numeric outcome.
  class_train <- train[c(x, "TARGET_BAD_FLAG")]
  class_train$TARGET_BAD_FLAG <- factor(class_train$TARGET_BAD_FLAG, levels = c(0,1))
  class_test <- test[x]
  regression_train <- train[c(x, "TARGET_LOSS_AMT")]
  # Fixed settings chosen for readable trees; no test-set tuning.
  ctrl <- rpart.control(cp = 0.01, maxdepth = 4, minsplit = 30,
                        minbucket = 12, xval = 0)
  report("Model development | Holdout split", {
    print(rbind(Training = table(factor(train$TARGET_BAD_FLAG, levels=c(0,1))),
                Testing = table(factor(test$TARGET_BAD_FLAG, levels=c(0,1)))))
    cat("\nTraining rows:", nrow(train), " | Test rows:", nrow(test), "\n")
    cat("Predictor columns:", length(x), "\n")
    cat("cp = 0.01; maximum depth = 4; minsplit = 30; minbucket = 12.\n")
    cat("Both target variables are excluded from the predictor set.\n")
    cat("Evaluation: ROC/AUC for default discrimination; RMSE for loss prediction.\n")
  })

  # STEP 2: Gini and entropy classification trees.
  gini <- rpart(TARGET_BAD_FLAG ~ ., data = class_train, method = "class",
                 parms = list(split = "gini"), control = ctrl)
  entropy <- rpart(TARGET_BAD_FLAG ~ ., data = class_train, method = "class",
                    parms = list(split = "information"), control = ctrl)
  tree_plot(gini, "Step 2 | Classification tree: Gini",
            "Nodes show class, estimated class probabilities and percent of training records")
  tree_plot(entropy, "Step 2 | Classification tree: Entropy",
            "Nodes show class, estimated class probabilities and percent of training records")
  pg <- predict(gini, class_test, type = "prob")[,"1"]
  pe <- predict(entropy, class_test, type = "prob")[,"1"]
  rg <- roc_points(test$TARGET_BAD_FLAG, pg)
  re <- roc_points(test$TARGET_BAD_FLAG, pe)
  par(mar = c(5, 5, 4, 2), family = "sans")
  plot(rg$fpr, rg$tpr, type = "l", lwd = 3, col = "#146C94", xlim = c(0,1),
       ylim = c(0,1), xlab = "False positive rate (1 - specificity)",
       ylab = "True positive rate (sensitivity)", main = "Step 2 | ROC curves on held-out data")
  lines(re$fpr, re$tpr, lwd = 3, col = "#D97706", lty = 2)
  abline(0,1, col = "gray55", lty = 3)
  legend("bottomright", c(sprintf("Gini AUC = %.4f", rg$auc),
                          sprintf("Entropy AUC = %.4f", re$auc), "Chance"),
         col = c("#146C94","#D97706","gray55"), lty = c(1,2,3),
         lwd = c(3,3,1), bty = "n")
  report("Step 2 | Gini variable importance", print(importance(gini), row.names=FALSE))
  report("Step 2 | Entropy variable importance", print(importance(entropy), row.names=FALSE))
  # The larger held-out AUC determines the recommended classification tree.
  # Resolve ties in favor of Gini; importance includes surrogate splits.
  choose_gini <- rg$auc >= re$auc
  best_class <- if (choose_gini) gini else entropy
  best_class_name <- if (choose_gini) "Gini" else "Entropy"
  report("Step 2 | Interpretation and recommendation", {
    print(data.frame(Model=c("Gini","Entropy"), Test_AUC=c(rg$auc,re$auc)), row.names=FALSE)
    cat("\nGini important variables:", top_variables(gini), "\n")
    cat("Entropy important variables:", top_variables(entropy), "\n")
    cat("AUC measures the ability to rank defaults above non-defaults (0.5 = chance).\n")
    cat("Recommended tree:", best_class_name, "(higher/equal held-out AUC).\n\n")
    leaf_profile(best_class, TRUE)
    cat("\nThe selected leaf identifies a high-risk combination of observed features.\n")
    cat("Debt burden, loan size, late payments and derogatory credit history are\n")
    cat("plausible risk indicators when selected. Missing flags can signal data\n")
    cat("availability rather than borrower behavior. These are associations, not\n")
    cat("causal conclusions or grounds for automatic lending decisions.\n")
    cat("The trees make sense if their split rules align with credit-risk patterns;\n")
    cat("use a separate validation sample and review fairness before operational use.\n")
  })

  # STEP 3: loss regression trees trained on all training records, excluding
  # TARGET_BAD_FLAG. ANOVA minimizes squared error; Poisson uses deviance.
  # Dollars are nonnegative, not literal event counts: Poisson is a required
  # comparative model, and ANOVA is a more natural continuous-loss candidate.
  anova <- rpart(TARGET_LOSS_AMT ~ ., data = regression_train,
                  method = "anova", control = ctrl)
  poisson <- rpart(TARGET_LOSS_AMT ~ ., data = regression_train,
                    method = "poisson", control = ctrl)
  tree_plot(anova, "Step 3 | Loss regression tree: ANOVA", "Nodes show loss estimate and percent of training records")
  tree_plot(poisson, "Step 3 | Loss regression tree: Poisson", "Nodes show loss estimate and percent of training records")
  pa <- predict(anova, test[x]); pp <- predict(poisson, test[x])
  ra <- rmse(test$TARGET_LOSS_AMT, pa); rp <- rmse(test$TARGET_LOSS_AMT, pp)
  report("Step 3 | ANOVA variable importance", print(importance(anova), row.names=FALSE))
  report("Step 3 | Poisson variable importance", print(importance(poisson), row.names=FALSE))
  best_reg <- if (ra <= rp) anova else poisson
  best_reg_name <- if (ra <= rp) "ANOVA" else "Poisson"
  report("Step 3 | RMSE and interpretation", {
    print(data.frame(Model=c("ANOVA","Poisson"), Test_RMSE=c(ra,rp)), row.names=FALSE)
    cat("\nANOVA important variables:", top_variables(anova), "\n")
    cat("Poisson important variables:", top_variables(poisson), "\n")
    cat("Recommended single-stage tree:", best_reg_name, "(lower/equal held-out RMSE).\n")
    cat("RMSE is in loss-amount units; smaller values indicate better predictions.\n\n")
    leaf_profile(best_reg)
    cat("\nThe high-loss leaf identifies a combination of factors associated with larger\n")
    cat("predicted losses. Loan amount and collateral/credit features are plausible\n")
    cat("drivers; missingness may capture information about data collection.\n")
    cat("The ANOVA objective fits continuous losses naturally; Poisson's count-like\n")
    cat("assumption is imperfect for dollars, so compare by held-out RMSE.\n")
  })

  # STEP 4: probability/severity model. Use the Gini classifier specified
  # in advance (both classifiers were fitted on training data). Severity is ANOVA fit
  # exclusively on training defaults and never sees TARGET_BAD_FLAG as an input.
  # Predictions for every record (conditional severity times default probability)
  # are computed below. Only held-out records contribute to RMSE.
  prob_model <- gini
  defaults <- train[train$TARGET_BAD_FLAG == 1, c(x, "TARGET_LOSS_AMT"), drop=FALSE]
  severity <- rpart(TARGET_LOSS_AMT ~ ., data = defaults, method = "anova", control = ctrl)
  tree_plot(prob_model, "Step 4 | Default probability (Gini)",
            "Stage 1: classifier trained on all training rows")
  tree_plot(severity, "Step 4 | Loss given default: ANOVA", "Stage 2: trained on defaulted training loans only")
  report("Step 4 | Probability variable importance", print(importance(prob_model), row.names=FALSE))
  report("Step 4 | Severity variable importance", print(importance(severity), row.names=FALSE))
  prob_all <- predict(prob_model, df[x], type="prob")[,"1"]
  severity_all <- predict(severity, df[x])
  expected_loss <- prob_all * severity_all
  stopifnot(all(prob_all >= 0 & prob_all <= 1), all(severity_all >= 0),
            all(is.finite(expected_loss)))
  prediction_table <- data.frame(Record=seq_len(nrow(df)),
                                 Sample=ifelse(seq_len(nrow(df)) %in% idx, "Train", "Test"),
                                 Probability=prob_all, Severity=severity_all,
                                 Expected_Loss=expected_loss)
  # Every record has a prediction; first six are shown as an output check.
  # The test set is exactly the same as the Step 3 evaluation set.
  two_rmse <- rmse(test$TARGET_LOSS_AMT, expected_loss[-idx])
  report("Step 4 | Probability x severity predictions", {
    cat("Default-only training observations:", nrow(defaults), "\n")
    cat("Predictions generated for all", nrow(prediction_table), "records.\n")
    cat("Expected loss = P(default) x estimated loss given default.\n\n")
    cat("First six predictions:\n")
    print(head(prediction_table,6), row.names=FALSE, digits=5)
    cat("\nFirst six held-out predictions:\n")
    print(head(prediction_table[prediction_table$Sample=="Test",],6), row.names=FALSE, digits=5)
    cat("\nSeverity is conditional on default, not the unconditional predicted loss.\n")
  })
  metrics <- data.frame(Model=c("ANOVA","Poisson","Probability / Severity"),
                        Test_RMSE=c(ra,rp,two_rmse), stringsAsFactors=FALSE)
  report("Step 4 | Comparison and conclusion", {
    print(metrics, row.names=FALSE)
    winner <- metrics$Model[which.min(metrics$Test_RMSE)]
    cat("\nRecommended model by minimum holdout RMSE:", winner, "\n")
    cat("Top severity variables:", top_variables(severity), "\n")
    leaf_profile(severity)
    cat("\nThe two-stage approach explicitly distinguishes default frequency from\n")
    cat("loss severity. This is useful because many good loans have zero loss.\n")
    if (two_rmse < min(ra,rp)) {
      cat("The two-stage model improves held-out RMSE over both single-stage trees.\n")
    } else {
      cat("The two-stage model does not improve on the best single-stage RMSE.\n")
      cat("Prefer the lower-error single-stage model for this evaluation.\n")
    }
    cat("\nThese results are comparative, not production-ready: assessing multiple\n")
    cat("models on one holdout can favor chance performance. Preprocessing was\n")
    cat("performed before the split. Validate on a fresh sample, with preprocessing\n")
    cat("trained on training rows, and assess probability calibration and fairness.\n")
  })
  invisible(list(metrics=metrics, auc=c(Gini=rg$auc,Entropy=re$auc),
                 predictions=prediction_table))
}

args <- commandArgs(trailingOnly=TRUE)
main(if (length(args)>=1L) args[1] else "HMEQ_Scrubbed.csv",
     if (length(args)>=2L) args[2] else "HMEQ_tree_output.pdf")
