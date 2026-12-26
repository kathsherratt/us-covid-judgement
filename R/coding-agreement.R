# Agreement between coders, on part A, the main code in part B, and part C.
# Practice and discussed statements are left out.
library(data.table)

codes <- fread("data/codes-round1.csv", colClasses = "character")
codes <- codes[round == "1" & !use %in% c("practice", "discussed")]
# Part C again, as marginal or not
codes[, marginal := ifelse(C == "marginal", "yes", "no")]

kappa <- function(x, y) {
  levels <- union(x, y)
  p <- prop.table(table(factor(x, levels), factor(y, levels)))
  expected <- sum(rowSums(p) * colSums(p))
  (sum(diag(p)) - expected) / (1 - expected)
}

compare <- function(one, two, part) {
  both <- merge(codes[coder == one], codes[coder == two], by = "statement")
  x <- both[[paste0(part, ".x")]]
  y <- both[[paste0(part, ".y")]]
  data.table(one, two, part, statements = length(x), matches = sum(x == y),
             agreement = round(mean(x == y), 2), kappa = round(kappa(x, y), 2))
}

pairs <- list(c("first", "second"), c("second", "blind-1"),
              c("second", "blind-2"), c("first", "blind-1"),
              c("first", "blind-2"), c("blind-1", "blind-2"))
agreement <- rbindlist(lapply(pairs, function(p) {
  rbindlist(lapply(c("A", "B", "C", "marginal"), compare, one = p[1], two = p[2]))
}))
fwrite(agreement, "data/coding-agreement-round1.csv")
print(agreement)
