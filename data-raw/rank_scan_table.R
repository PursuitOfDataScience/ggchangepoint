# The null distribution of the rank scan behind cpt_count_bound(): the
# largest standardised rank sum over the splits of a stretch of m
# exchangeable observations. It depends on m and on nothing else, so it is
# tabulated here once, and a call simulates nothing.
#
# Every length from 5 to 64 has a row (the short ones are discrete), and
# above that the lengths grow by 15% to about 100,000; a length in between
# uses the next row up. The table holds P(T >= t) on a grid of t.
#
# Run from the package root with a pinned R:
#   module load R/4.4.1
#   MEASURE_CORES=48 Rscript data-raw/rank_scan_table.R
# It writes R/sysdata.rda, about 4 minutes on 48 cores.
suppressMessages(library(parallel))
cores <- as.integer(Sys.getenv("MEASURE_CORES", "1"))
reps <- as.integer(Sys.getenv("SCAN_REPS", "200000"))
suppressMessages(pkgload::load_all(".", quiet = TRUE))

lengths_m <- c(5:64, unique(as.integer(ceiling(64 * 1.15^(1:53)))))
grid <- seq(0.5, 7, by = 0.02)
tasks <- expand.grid(m = lengths_m, part = 1:20,
                     score = c("location", "both"), stringsAsFactors = FALSE)
# Long stretches get fewer replicates: each costs its length, and the
# curves there are smooth in m.
tasks$reps <- pmax(1000, round(reps / 20 * pmin(1, sqrt(2000 / tasks$m))))
tasks <- tasks[order(-tasks$m * tasks$reps), ]
counts <- mclapply(seq_len(nrow(tasks)), function(k) {
  set.seed(1000 * tasks$m[k] + tasks$part[k] +
             500 * (tasks$score[k] == "both"))
  t <- vapply(seq_len(tasks$reps[k]), function(i) {
    rank_scan(sample.int(tasks$m[k]), tasks$score[k])
  }, numeric(1))
  length(t) - findInterval(grid - 1e-9, sort(t))
}, mc.cores = cores, mc.preschedule = FALSE)

rank_scan_table <- lapply(c(location = "location", both = "both"),
                          function(s) {
  t(vapply(lengths_m, function(m) {
    i <- which(tasks$m == m & tasks$score == s)
    # One added above and below, so no p-value is zero.
    tail <- (1 + Reduce(`+`, counts[i])) / (1 + sum(tasks$reps[i]))
    signif(tail, 3)
  }, numeric(length(grid))))
})
rank_scan_table$length <- lengths_m
rank_scan_table$at <- grid
save(rank_scan_table, file = file.path("R", "sysdata.rda"), version = 3,
     compress = "xz")
message("R/sysdata.rda: ", round(file.size("R/sysdata.rda") / 1024), " KB")
for (m in c(5, 8, 20, 64, 230, 1142)) {
  j <- which.min(abs(lengths_m - m))
  message(m, ": 5% point ", grid[which(rank_scan_table$location[j, ] <=
                                         0.05)[1]])
}
