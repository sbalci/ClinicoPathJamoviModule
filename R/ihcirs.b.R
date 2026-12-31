# One row per specimen. The paper gives whole-percentage bins; do not invent
# a rounding rule for decimal digital counts or treat unavailable as negative.
.aqp1_irs <- function(intensity, percent) {
    stopifnot(is.numeric(intensity), is.numeric(percent),
              length(intensity) == length(percent))
    missing <- (is.na(intensity) & !is.nan(intensity)) |
               (is.na(percent) & !is.nan(percent))
    valid <- is.finite(intensity) & intensity %in% 0:3 &
             is.finite(percent) & percent %in% 0:100
    inconsistent <- valid & xor(intensity == 0, percent == 0)
    ok <- valid & !inconsistent
    extent <- rep(NA_integer_, length(percent))
    extent[ok] <- as.integer(findInterval(percent[ok], c(1, 6, 11, 51)))
    score <- rep(NA_integer_, length(percent))
    score[ok] <- as.integer(intensity[ok] * extent[ok])
    status <- rep("Invalid grade or percentage", length(percent))
    status[missing] <- "Missing input"
    status[inconsistent] <- "Intensity and percentage disagree on absence"
    status[ok] <- "Scored"
    data.frame(extent, score, status, stringsAsFactors = FALSE)
}

ihcirsClass <- R6::R6Class(
    "ihcirsClass",
    inherit = ihcirsBase,
    private = list(
        .init = function() {
            self$results$explanation$setContent(paste0(
                "<p><strong>Leoncini et al. AQP1 IRS:</strong> multiply one ",
                "membranous tumour intensity grade by the extent grade. ",
                "Whole percentages 0, 1-5, 6-10, 11-50 and 51-100 ",
                "map to extent grades 0, 1, 2, 3 and 4, respectively.</p>",
                "<p>Use one row per specimen. Do not count cytoplasmic staining ",
                "or nontumour structures. Missing, invalid and contradictory ",
                "inputs stay blank. This does not apply a diagnostic cut-off.</p>"))
        },
        .run = function() {
            intensity <- self$options$intensity
            percent <- self$options$percent
            d <- self$data
            ready <- !is.null(intensity) && nzchar(intensity) && !is.null(percent) && nzchar(percent)
            if (ready && identical(intensity, percent)) {
                jmvcore::reject("Select different columns for intensity and percentage.")
            }
            ready <- ready && !is.null(d) && nrow(d) > 0L
            if (ready && isTRUE(self$options$scoreOV)) {
                row_nums <- suppressWarnings(as.integer(rownames(d)))
                if (anyNA(row_nums) || any(row_nums < 1L) || anyDuplicated(row_nums)) {
                    jmvcore::reject("Unable to map IRS values safely onto the original data rows.")
                }
            }

            # Every check comes first, so a refused run keeps the previous results (guide section 5).
            .deleteTableRows(self$results$scores)
            if (!ready) return()
            grade <- jmvcore::toNumeric(d[[intensity]])
            pct <- jmvcore::toNumeric(d[[percent]])
            scored <- .aqp1_irs(grade, pct)
            for (i in seq_len(nrow(d))) {
                values <- list(row = rownames(d)[i], intensity = grade[i],
                               percent = pct[i], extent = scored$extent[i],
                               score = scored$score[i], status = scored$status[i])
                # Use NULL for missing numeric table cells in the jmvcore wire format.
                values <- lapply(values, function(value) {
                    if (is.numeric(value) && !is.finite(value)) NULL else value
                })
                self$results$scores$addRow(rowKey = rownames(d)[i], values = values)
            }
            if (isTRUE(self$options$scoreOV)) {
                self$results$scoreOV$setRowNums(row_nums)
                self$results$scoreOV$setValues(scored$score)
            }
        }
    )
)
