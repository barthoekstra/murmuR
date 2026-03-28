#!/usr/bin/env Rscript
# ERA5 single-level windowed preprocessing worker
# Usage: Rscript preprocess_ecmwf.R --year 2017 --season autumn --function sum --window 24 --cores 14

library(murmuR)
library(optparse)

parser <- OptionParser()
parser <- add_option(parser, c("-y", "--year"), type = "integer",
                     help = "Year to process", default = 2017L)
parser <- add_option(parser, c("-s", "--season"), type = "character",
                     help = "Season: autumn or spring", default = "autumn")
parser <- add_option(parser, c("-f", "--function"), type = "character",
                     help = "Aggregation function: sum|slope|min|max|std",
                     default = "sum")
parser <- add_option(parser, c("-w", "--window"), type = "integer",
                     help = "Window size in hours", default = 24L)
parser <- add_option(parser, c("-c", "--cores"), type = "integer",
                     help = "CPU cores (unused; future parallelisation)",
                     default = 1L)
args <- parse_args(parser)

message(sprintf("Preprocessing: year=%d season=%s func=%s window=%dh",
                args$year, args$season, args[["function"]], args$window))

run_ecmwf_preprocessing(
  years   = args$year,
  seasons = args$season,
  windows = args$window,
  funcs   = args[["function"]]
)

message("Done.")
