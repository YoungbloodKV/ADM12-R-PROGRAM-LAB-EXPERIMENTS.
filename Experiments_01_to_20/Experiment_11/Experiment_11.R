suppressPackageStartupMessages({
  library(readr)
  library(repurrrsive)
})

cat("EXPERIMENT 11 - Reading Data into R and S3 Class\n")

dir.create("output", showWarnings = FALSE)

# Step 1: Read different file formats

print(readr_example())

# (a) Fixed width file
fwf <- read.fwf(
  readr_example("fwf-sample.txt"),
  widths = c(20, 10, 12),
  col.names = c("name", "state", "code"),
  strip.white = TRUE
)

print(fwf)

# (b) EPA data
epa_lines <- readLines(readr_example("epa78.txt"))

print(unique(nchar(epa_lines)))
writeLines(epa_lines[1:2])

epa <- read.fwf(
  readr_example("epa78.txt"),
  widths = c(37, 2, 4, 3, 6, 3, 5, 3, 5, 3, -8, 21, 8),
  col.names = c(
    "model", "class",
    paste0(c("pass", "lugg"), rep(1:4, each = 2)),
    "model_again", "record_id"
  ),
  strip.white = TRUE,
  colClasses = c(
    "character", "integer",
    rep("integer", 8),
    "character", "character"
  )
)

epa$maker_code <- substr(epa$record_id, 3, 5)

is_maker <- as.integer(
  substr(epa$record_id, 6, 8)
) < 50

makers <- setNames(
  epa$model[is_maker],
  epa$maker_code[is_maker]
)

epa$maker <- makers[epa$maker_code]

cars <- epa[!is_maker & !is.na(epa$class), ]

cars$max_volume <- apply(
  cars[, paste0("pass", 1:4)] +
    cars[, paste0("lugg", 1:4)],
  1,
  function(v) {
    if (all(is.na(v))) NA else max(v, na.rm = TRUE)
  }
)

print(cars)

size_names <- c(
  "two-seater", "minicompact", "subcompact",
  "compact", "mid-size", "large",
  "small wagon", "mid-size wagon", "large wagon"
)

vc <- cars[!is.na(cars$max_volume), ]

vol_by_class <- data.frame(
  class = sort(unique(vc$class)),
  size_class = size_names[sort(unique(vc$class))],
  models = as.vector(table(vc$class)),
  min_volume = as.vector(tapply(vc$max_volume, vc$class, min)),
  max_volume = as.vector(tapply(vc$max_volume, vc$class, max))
)

print(vol_by_class)

# (c) challenge.csv
f_ch <- readr_example("challenge.csv")

first1000 <- read.csv(
  f_ch,
  nrows = 1000,
  colClasses = "character"
)

guess <- sapply(first1000, guess_parser)

print(guess)

bad <- suppressWarnings(
  read_csv(
    f_ch,
    col_types = cols(
      x = col_double(),
      y = col_logical()
    )
  )
)

print(problems(bad))
print(sum(!is.na(bad$y)))

good <- read_csv(
  f_ch,
  col_types = cols(
    x = col_double(),
    y = col_date()
  )
)

print(problems(good))

ch <- read.table(
  f_ch,
  sep = ",",
  skip = 1,
  col.names = c("x", "y"),
  na.strings = "NA",
  colClasses = c("numeric", "Date")
)

str(ch)

# (d) Web server log
log_lines <- readLines(
  readr_example("example.log")
)

pat <- '^(\\S+) \\S+ (\\S+) \\[([^]]+)\\] "(\\S+) (\\S+) [^"]*" (\\d{3}) (\\d+)$'

m <- regmatches(
  log_lines,
  regexec(pat, log_lines)
)

web_log <- as.data.frame(
  do.call(rbind, lapply(m, `[`, -1))
)

names(web_log) <- c(
  "ip", "user", "time",
  "method", "path", "status", "bytes"
)

web_log$time <- as.POSIXct(
  web_log$time,
  format = "%d/%b/%Y:%H:%M:%S %z",
  tz = "UTC"
)

web_log$status <- as.integer(web_log$status)
web_log$bytes <- as.integer(web_log$bytes)

print(web_log)

# Step 2: Flatten nested Star Wars lists

print(length(sw_people))
print(length(sw_planets))

print(lengths(sw_people[[1]]))

to_num <- function(s) {
  s[s %in% c("unknown", "n/a", "none", "")] <- NA
  as.numeric(gsub(",", "", s))
}

field <- function(lst, name) {
  vapply(lst, function(p) p[[name]], character(1))
}

people <- data.frame(
  name = field(sw_people, "name"),
  height = to_num(field(sw_people, "height")),
  mass = to_num(field(sw_people, "mass")),
  gender = field(sw_people, "gender"),
  homeworld = field(sw_people, "homeworld"),
  n_films = vapply(
    sw_people,
    function(p) length(p$films),
    integer(1)
  ),
  n_vehicles = vapply(
    sw_people,
    function(p) length(p$vehicles),
    integer(1)
  ),
  stringsAsFactors = FALSE
)

print(people)

planet_rows <- lapply(sw_planets, function(p) {
  data.frame(
    planet = p$name,
    planet_url = p$url,
    climate = p$climate,
    population = to_num(p$population),
    diameter = to_num(p$diameter),
    n_residents = length(p$residents),
    stringsAsFactors = FALSE
  )
})

planets <- do.call(rbind, planet_rows)

print(planets)

bmi <- mapply(
  function(h, m) {
    if (is.na(h) || is.na(m)) NA
    else m / (h / 100)^2
  },
  people$height,
  people$mass
)

people$bmi <- round(bmi, 1)

print(head(
  people[order(-people$bmi), ],
  3
))

# Step 3: Merge and summarize

sw <- merge(
  people,
  planets,
  by.x = "homeworld",
  by.y = "planet_url",
  all.x = TRUE
)

sw$homeworld <- NULL

print(head(sw))

print(head(
  sort(table(sw$planet), decreasing = TRUE),
  5
))

print(
  aggregate(
    cbind(height, mass) ~ gender,
    data = sw,
    FUN = function(v) round(mean(v), 1)
  )
)

busy <- names(
  which(table(sw$planet) >= 3)
)

tallest <- do.call(
  rbind,
  lapply(
    split(
      sw[sw$planet %in% busy, ],
      sw$planet[sw$planet %in% busy]
    ),
    function(d) {
      d[which.max(d$height),
        c("planet", "name", "height")]
    }
  )
)

print(tallest)

long <- reshape(
  people[1:3, c("name", "height", "mass", "bmi")],
  direction = "long",
  varying = c("height", "mass", "bmi"),
  v.names = "value",
  timevar = "measure",
  times = c("height", "mass", "bmi"),
  idvar = "name"
)

print(long)

wide <- reshape(
  long,
  direction = "wide",
  idvar = "name",
  timevar = "measure"
)

print(wide)

# Step 4: S3 class dqreport

new_dqreport <- function(x = list()) {
  stopifnot(is.list(x))
  structure(x, class = "dqreport")
}

validate_dqreport <- function(r) {
  need <- c("dataset", "n_rows", "columns")
  
  if (!all(need %in% names(r))) {
    stop("dqreport needs: ", paste(need, collapse = ", "))
  }
  
  if (!is.data.frame(r$columns) || r$n_rows < 0) {
    stop("invalid dqreport")
  }
  
  if (any(
    r$columns$pct_missing < 0 |
    r$columns$pct_missing > 100
  )) {
    stop("pct_missing out of range")
  }
  
  r
}

dq <- function(x, ...) UseMethod("dq")

dq.default <- function(x, ...) {
  stop(
    "dq() needs a data frame, not a ",
    class(x)[1]
  )
}

dq.data.frame <- function(
    x,
    name = deparse(substitute(x)),
    ...
) {
  
  cols <- data.frame(
    column = names(x),
    type = vapply(
      x,
      function(v) class(v)[1],
      character(1)
    ),
    n_missing = vapply(
      x,
      function(v) sum(is.na(v)),
      integer(1)
    ),
    n_unique = vapply(
      x,
      function(v) length(unique(v)),
      integer(1)
    ),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  
  cols$pct_missing <- round(
    100 * cols$n_missing / max(nrow(x), 1),
    1
  )
  
  validate_dqreport(
    new_dqreport(
      list(
        dataset = name,
        n_rows = nrow(x),
        columns = cols,
        duplicate_rows = sum(duplicated(x))
      )
    )
  )
}

print.dqreport <- function(x, ...) {
  cat(sprintf(
    "<dqreport> %s: %d rows x %d columns, %d duplicate rows, %.1f%% cells missing\n",
    x$dataset,
    x$n_rows,
    nrow(x$columns),
    x$duplicate_rows,
    100 * sum(x$columns$n_missing) /
      max(x$n_rows * nrow(x$columns), 1)
  ))
  
  invisible(x)
}

summary.dqreport <- function(object, ...) {
  cat("Data quality summary for", object$dataset, "\n")
  
  print(object$columns, row.names = FALSE)
  
  worst <- object$columns[
    which.max(object$columns$pct_missing),
  ]
  
  cat(
    "Column with most missing values:",
    worst$column,
    worst$pct_missing,
    "%\n"
  )
  
  invisible(object)
}

plot.dqreport <- function(x, ...) {
  pm <- setNames(
    x$columns$pct_missing,
    x$columns$column
  )
  
  barplot(
    pm,
    las = 2,
    col = ifelse(
      pm > 20,
      "firebrick",
      ifelse(pm > 0, "orange", "grey70")
    ),
    ylab = "% missing",
    ylim = c(0, 100),
    main = paste("Missing values -", x$dataset),
    ...
  )
  
  abline(h = 20, lty = 2)
}

datasets <- list(
  fwf_sample = fwf,
  epa78 = cars,
  challenge = ch,
  web_log = web_log,
  sw_people = people,
  sw_planets = planets,
  sw_merged = sw
)

reports <- Map(
  function(d, n) dq(d, name = n),
  datasets,
  names(datasets)
)

invisible(lapply(reports, print))

summary(reports$sw_merged)

print(class(reports$sw_merged))

print(tryCatch(
  dq(1:10),
  error = function(e) conditionMessage(e)
))

print(tryCatch(
  validate_dqreport(
    new_dqreport(list(dataset = "x"))
  ),
  error = function(e) conditionMessage(e)
))

par(mfrow = c(1, 2), mar = c(7, 4, 3, 1))

plot(reports$sw_merged)
plot(reports$epa78)

par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# Step 5: CSV versus RDS

big <- sw[rep(seq_len(nrow(sw)), 200), ]

csv_file <- "output/exp11_sw_merged.csv"
rds_file <- "output/exp11_sw_merged.rds"

write.csv(
  big,
  csv_file,
  row.names = FALSE
)

saveRDS(big, rds_file)

t_csv <- system.time(
  for (i in 1:10) {
    back_csv <- read.csv(csv_file)
  }
)["elapsed"] / 10

t_rds <- system.time(
  for (i in 1:10) {
    back_rds <- readRDS(rds_file)
  }
)["elapsed"] / 10

cmp <- data.frame(
  format = c("CSV", "RDS"),
  size_KB = round(
    file.size(c(csv_file, rds_file)) / 1024,
    1
  ),
  load_ms = round(
    1000 * c(t_csv, t_rds),
    1
  ),
  types_kept = c(
    identical(
      sapply(back_csv, class),
      sapply(big, class)
    ),
    identical(back_rds, big)
  )
)

print(cmp)

saveRDS(
  reports,
  "output/exp11_dqreports.rds"
)

again <- readRDS(
  "output/exp11_dqreports.rds"
)

print(class(again$epa78))
print(again$epa78)