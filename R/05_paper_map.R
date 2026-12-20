# ---------------------------------------------------------------------------
# 05_paper_map.R  --  link between the paper and the package.
#   The paper (paper/main.tex) contains no typed results: every result is \rn{key}
#   (\rw{key} spells a whole number up to ten) or \rp{key}, read from output/numbers.tex. This script
#   (1) stops with an error if the paper uses a key that the package does not compute,
#   (2) writes output/number_map.csv: key, value, script, the section of the paper that
#       quotes it and the sentence around it, and
#   (3) copies the tables, figures and numbers into paper/, where main.tex compiles.
# ---------------------------------------------------------------------------
source(file.path(Sys.getenv("REPLICATION_ROOT", unset = getwd()), "R", "00_setup.R"))
D <- read.csv(P("output", "numbers.csv"), colClasses = c(shown = "character"))
x <- readLines(P("paper", "main.tex"), encoding = "UTF-8", warn = FALSE)
x <- sub("(^|[^\\\\])%.*$", "\\1", x)                          # drop comments
is_sec <- grepl("^\\\\(sub)*section\\*?\\{|^\\\\paragraph\\{|^\\\\begin\\{abstract\\}", x)
titles <- ifelse(grepl("abstract", x[is_sec]), "Abstract", sub("^\\\\\\w+\\*?\\{([^}]*)\\}.*$", "\\1", x[is_sec]))
sec <- cumsum(is_sec)
use <- do.call(rbind, lapply(seq_along(x), function(i) {
  m <- gregexpr("\\\\r([npw])\\{([A-Za-z0-9_]+)\\}", x[i]); if (m[[1]][1] < 0) return(NULL)
  hit <- regmatches(x[i], m)[[1]]
  k <- sub(".*\\{(.*)\\}", "\\1", hit); k <- ifelse(startsWith(hit, "\\rp"), paste0("p_", k), k)
  ctx <- vapply(hit, function(h) { q <- regexpr(h, x[i], fixed = TRUE); substr(x[i], max(1, q - 110), min(nchar(x[i]), q + 60)) }, "")
  data.frame(key = k, section = if (sec[i] > 0) titles[sec[i]] else "Front matter", context = unname(ctx))
}))
missing <- setdiff(use$key, D$key)
if (length(missing)) stop("The paper uses keys that the package does not compute: ", paste(missing, collapse = ", "))
agg <- do.call(rbind, lapply(split(use, use$key), function(u)
  data.frame(key = u$key[1], used = nrow(u), section = paste(unique(u$section), collapse = "; "), context = u$context[1])))
map <- merge(D[, c("key", "shown", "script")], agg, by = "key", all.x = TRUE)
map$used[is.na(map$used)] <- 0L
map$section[is.na(map$section)] <- "(not quoted in the text)"
write.csv(map[order(map$script, map$key), ], P("output", "number_map.csv"), row.names = FALSE)
cat(sprintf("%d numbers computed; %d quoted in the text (%d places); none missing.\n",
            nrow(D), sum(map$used > 0), nrow(use)))

# copy what the paper reads
dir.create(P("paper", "tables"), showWarnings = FALSE); dir.create(P("paper", "figures"), showWarnings = FALSE)
for (f in list.files(P("output", "tables"), pattern = "\\.tex$", full.names = TRUE))
  file.copy(f, P("paper", "tables", basename(f)), overwrite = TRUE)
file.copy(P("output", "numbers.tex"), P("paper", "tables", "numbers.tex"), overwrite = TRUE)
for (f in list.files(P("output", "figures"), pattern = "\\.pdf$", full.names = TRUE))
  file.copy(f, P("paper", "figures", basename(f)), overwrite = TRUE)
cat("05_paper_map.R done\n")
