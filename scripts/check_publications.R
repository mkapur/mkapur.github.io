#!/usr/bin/env Rscript
# Checks data/publications.yml against the original Applied Science page.
# Usage (from repo root): Rscript scripts/check_publications.R [old_page.qmd]
# Default old page: scripts/old_publications_page.txt (snapshot of master@2137445).
args <- commandArgs(trailingOnly = TRUE)
old_lines <- if (length(args) >= 1) readLines(args[1], warn = FALSE) else
  readLines("scripts/old_publications_page.txt", warn = FALSE)

pubs <- yaml::read_yaml("data/publications.yml")
type   <- vapply(pubs, `[[`, "", "type")
status <- vapply(pubs, `[[`, "", "status")
cat("Entries per type:\n"); print(table(type))
cat("\nEntries per status:\n"); print(table(status))

# old entry counts per section
sec2 <- grep("^\\*\\*Technical Documents", old_lines)
nums <- grepl("^[0-9]+\\.", old_lines)
cat(sprintf("\nOld page: %d assessments, %d technical documents\n",
            sum(nums[seq_len(sec2)]), sum(nums[-seq_len(sec2)])))

norm <- function(u) sub("[/.,]+$", "", gsub(" ", "%20", u))
old_txt <- paste(old_lines, collapse = "\n")
# URLs: http(s) links; MARAM links contain one literal space ("IWS 2017")
old_urls <- regmatches(old_txt, gregexpr("https?://[^ \n)]+( 2017/[^ \n)]+)?", old_txt))[[1]]
old_dois <- regmatches(old_txt, gregexpr("(?<![/.])\\b10\\.7289/[^ \n]+", old_txt, perl = TRUE))[[1]]
old_all  <- unique(norm(c(old_urls, paste0("https://doi.org/", old_dois))))
old_all  <- old_all[!grepl("scholar.google", old_all)]  # intro link, not a pub
new_urls <- unique(norm(unlist(lapply(pubs, function(p) vapply(p$links, `[[`, "", "url")))))

missing <- setdiff(old_all, new_urls)
cat(sprintf("Old URLs (incl. bare DOIs): %d; found in YAML: %d; missing: %d\n",
            length(old_all), length(intersect(old_all, new_urls)), length(missing)))
if (length(missing)) { cat(missing, sep = "\n"); quit(status = 1) }
cat("Hidden entries:", sum(status == "hidden"), "\n")
