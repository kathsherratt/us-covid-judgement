# How the models' code changed, from the git history of the source repository.
# Only needed to rebuild data/history-*.csv. Needs git, and fetches no file contents.

library(data.table)
repo <- "data-raw/history"
if (!dir.exists(repo)) system2("git", c("clone", "-q", "--filter=blob:none", "--no-checkout",
  "https://github.com/epiforecasts/covid-us-forecasts", repo))
# Parts of the history appear twice, because it was rewritten in October 2020
log <- system2("git", c("-C", repo, "log", "--all", "--no-merges", "--no-renames",
  "--until=2022-06-30", "--name-status", "--format='@%at|%s'"), stdout = TRUE)
log <- iconv(log, "UTF-8", "UTF-8", sub = "")
head <- startsWith(log, "@")
x <- data.table(commit = cumsum(head), line = log)[!head & nzchar(line)]
info <- data.table(commit = seq_len(sum(head)), stamp = log[head])
info[, date := as.IDate(as.POSIXct(as.numeric(sub("^@(\\d+).*", "\\1", stamp)), tz = "UTC"))]
x <- merge(x, info, by = "commit")[substr(line, 1, 1) %in% c("A", "M")]
x[, path := sub(".*\t", "", line)]

# --- When was each version's forecast made? ---------------------------------
# A forecast counts if its file was saved within six days of its date, which
# leaves out forecasts made later for past weeks
versions <- fread(sep = ";", text = "
family;version;pattern
Rt;First version;^rt-forecast/
Rt;Rt free to change;^rt-forecast-2/output/(original/)?submission-files/
Rt;Rt held at latest value;^(rt-forecast-2/output/fixed_future_rt/submission-files|models/rt/data/submission)/
Rt;One Rt throughout;^rt-forecast-2/output/fixed_rt/submission-files/
Rt;No delays;^rt-forecast-2/output/no_delay/submission-files/
Rt;No day-of-week effect;^rt-forecast-2/output/no_daily_effect/submission-files/
Rt;Back-calculation;^rt-forecast-2/output/backcalc/submission-files/
Timeseries;Weekly, deaths only;^timeseries-forecast/deaths-only/
Timeseries;Weekly, with cases;^timeseries-forecast/deaths-on-cases/
Timeseries;Daily, with cases;^models/timeseries/data/submission/
Case convolution;Deaths from cases;^(models/)?deaths-conv-cases/data/submission/
Our own forecasts;Collected in an app;^expert-forecast/
Ensembles;Mean;^(ensembling/quantile-average/submission-files|ensembles/data/unweighted)/
Ensembles;QRA, one set of weights;^(ensembling/qra-ensemble/submission-files|ensembles/data/weighted/weights)/
Ensembles;QRA, weights by state;^ensembling/qra-state-ensemble/submission-files/
")
day <- "20[0-9]{2}-[01][0-9]-[0-3][0-9]"
f <- x[grepl(day, path) & grepl("\\.(csv|rds)$", path)]
f[, forecast := as.IDate(sub(paste0("^.*(", day, ").*$"), "\\1", path))]
f <- f[abs(as.integer(date - forecast)) <= 6]
out <- versions[, {
  d <- f[grepl(pattern, path), unique(forecast)]
  .(first = min(d), last = max(d), dates = length(d))
}, by = .(family, version)]
fwrite(out, "data/history-forecasts.csv")

# --- When did each part of the code change? ---------------------------------
r <- x[grepl("\\.R$", path)]
r[, part := fcase(
  grepl("^(models/)?rt(-forecast|-forecast-2)?/", path), "Rt",
  grepl("^(models/)?timeseries(-forecast|-forecast-daily)?/", path), "Timeseries",
  grepl("^(models/)?deaths-conv-cases/", path), "Case convolution",
  grepl("^expert-forecast", path), "Our own forecasts",
  grepl("^ensembl(ing|es)/", path), "Ensembles")]
fwrite(unique(r[!is.na(part), .(stamp, date, part)])[, .(changes = .N), keyby = .(part, date)],
       "data/history-code.csv")
