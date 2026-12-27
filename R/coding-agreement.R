# Agreement between coders in each round of coding.
# Practice and discussed statements are left out. In round two, the second
# coder's statements are new; the blind model is also compared on all 71.
library(data.table)

kappa <- function(x, y) {
  levels <- union(x, y)
  p <- prop.table(table(factor(x, levels), factor(y, levels)))
  expected <- sum(rowSums(p) * colSums(p))
  (sum(diag(p)) - expected) / (1 - expected)
}

compare <- function(codes, one, two, part) {
  both <- merge(codes[coder == one], codes[coder == two], by = "statement")
  x <- both[[paste0(part, ".x")]]
  y <- both[[paste0(part, ".y")]]
  data.table(one, two, part, statements = length(x), matches = sum(x == y),
             agreement = round(mean(x == y), 2), kappa = round(kappa(x, y), 2))
}

pairs <- list(c("first", "second"), c("second", "blind-1"),
              c("second", "blind-2"), c("first", "blind-1"),
              c("first", "blind-2"), c("blind-1", "blind-2"))

agreement <- function(codes, parts) {
  codes <- codes[!use %in% c("practice", "discussed")]
  rbindlist(lapply(pairs, function(p) {
    rbindlist(lapply(parts, function(x) compare(codes, p[1], p[2], x)))
  }))
}

one <- fread("data/codes-round1.csv", colClasses = "character")[round == "1"]
# Part C again, as marginal or not
one[, marginal := ifelse(C == "marginal", "yes", "no")]
fwrite(agreement(one, c("A", "B", "C", "marginal")),
       "data/coding-agreement-round1.csv")

two <- fread("data/codes-round2.csv", colClasses = "character")
# Whether each single model was doubted, whatever else was
for (m in c("convolution", "timeseries", "rt")) {
  two[, (m) := ifelse(grepl(m, model, fixed = TRUE), "yes", "no")]
}
result <- agreement(two, c("A", "B", "model", "convolution", "timeseries", "rt",
                           "marginal"))
fwrite(result, "data/coding-agreement-round2.csv")
print(result)
