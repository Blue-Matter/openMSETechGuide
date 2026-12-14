# Print the rendered cheatsheets to PDF for their "Download PDF" links.
#
# Run from the book's root directory after rendering the cheatsheets:
#   quarto render cheatsheets
#   Rscript scripts/cheatsheet-pdfs.R
#
# The PDFs are written to cheatsheets/, which the book copies to docs/ on
# render (`resources` in _quarto.yml), and to docs/cheatsheets/ directly.
# Requires Chrome or Edge; set CHROME_PATH if it is not found.

sheets   <- c("openMSE-at-a-glance", "building-operating-models", "importing-conditioning",
              "exploring-results", "management-procedures",
              "evaluating-diagnosing", "tuning", "migrating")
site_dir <- "docs/cheatsheets"
out_dir  <- "cheatsheets"

browser <- c(Sys.getenv("CHROME_PATH"),
             "C:/Program Files/Google/Chrome/Application/chrome.exe",
             "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
             "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
             Sys.which(c("google-chrome", "chromium", "chromium-browser")))
browser <- browser[nzchar(browser) & file.exists(browser)][1]
if (is.na(browser))
  stop("Chrome or Edge not found; set the CHROME_PATH environment variable")

profile <- tempfile("chrome-profile")

for (sheet in sheets) {
  html <- normalizePath(file.path(site_dir, paste0(sheet, ".html")),
                        winslash = "/", mustWork = TRUE)
  pdf  <- file.path(normalizePath(out_dir, winslash = "/"), paste0(sheet, ".pdf"))
  system2(browser, c("--headless=new", "--disable-gpu", "--no-first-run",
                     paste0("--user-data-dir=", shQuote(profile)),
                     "--no-pdf-header-footer", "--virtual-time-budget=5000",
                     paste0("--print-to-pdf=", shQuote(pdf)),
                     shQuote(paste0("file:///", html))))
  file.copy(pdf, site_dir, overwrite = TRUE)
  message("Wrote ", pdf)
}
