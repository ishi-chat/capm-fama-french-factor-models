# =============================================================================
# 01_build_dataset.R
# Download monthly adjusted prices (Yahoo Finance) and the Fama-French
# five-factor data (Kenneth R. French Data Library), align them by month and
# write data/prices_factors.csv.
#
# Run from the repository root:  Rscript R/01_build_dataset.R
# =============================================================================

suppressPackageStartupMessages(library(quantmod))

start_date <- "2010-01-01"
end_date   <- "2019-12-31"

# Column name in the output file  ->  Yahoo Finance ticker
tickers <- c(
  MKTX = "MKTX",   # MarketAxess Holdings
  FCX  = "FCX",    # Freeport-McMoRan
  TSM  = "TSM",    # Taiwan Semiconductor Manufacturing (ADR)
  JNJ  = "JNJ",    # Johnson & Johnson
  GSPC = "^GSPC"   # S&P 500 index (market proxy)
)

ff_url <- paste0(
  "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/",
  "F-F_Research_Data_5_Factors_2x3_CSV.zip"
)

dir.create("data", showWarnings = FALSE)

# ---- 1. Prices ---------------------------------------------------------------
get_adjusted <- function(symbol) {
  x <- getSymbols(symbol, src = "yahoo", from = start_date, to = end_date,
                  periodicity = "monthly", auto.assign = FALSE)
  Ad(x)
}

prices <- do.call(merge, lapply(tickers, get_adjusted))
colnames(prices) <- names(tickers)
prices_df <- data.frame(Date = format(index(prices), "%Y-%m-01"),
                        coredata(prices), check.names = FALSE)

# ---- 2. Fama-French 5 factors (monthly block, in percent) --------------------
zip_file <- tempfile(fileext = ".zip")
download.file(ff_url, zip_file, mode = "wb", quiet = TRUE)
csv_name <- unzip(zip_file, list = TRUE)$Name[1]
raw <- readLines(unz(zip_file, csv_name))
writeLines(raw, file.path("data", csv_name))   # raw copy, used by R/extensions

# Monthly rows start with YYYYMM; the annual block (YYYY) follows later.
monthly_rows <- grep("^\\s*[0-9]{6}\\s*,", raw)
header <- trimws(strsplit(raw[min(monthly_rows) - 1], ",")[[1]])
ff <- read.csv(text = raw[monthly_rows], header = FALSE)
colnames(ff) <- c("yyyymm", header[header != ""])
ff$Date <- paste0(substr(ff$yyyymm, 1, 4), "-", substr(ff$yyyymm, 5, 6), "-01")
ff$yyyymm <- NULL

# ---- 3. Merge and save ---------------------------------------------------------
out <- merge(prices_df, ff, by = "Date")
out <- out[order(out$Date), ]
write.csv(out, "data/prices_factors.csv", row.names = FALSE)
message("Wrote data/prices_factors.csv: ", nrow(out), " months x ",
        ncol(out) - 1, " series")
