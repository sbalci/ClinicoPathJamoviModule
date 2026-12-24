# jmvcore::select() copies the source row names onto a zero-row frame when
# no columns match. In that case an empty frame lets jmvcore validate unknown
# names, or lets the analysis show setup guidance for an empty selection.
# Keep the engine's NULL input and frames with any matching columns intact.
.descriptivesInput <- function(data, options) {
    if (is.data.frame(data) && !any(options$varsRequired %in% names(data)))
        return(data.frame())
    data
}

# With R-supplied data, jmvcore leaves the expanded rows on the instance.
# A second run would apply the original weights to those expanded rows.
# Keep the source while init selects columns and run expands frequencies.
# The desktop engine reads and releases its own data on each run.
.descriptivesWithWeights <- function(private, expr, options = NULL) {
    original <- private$.data
    if (isTRUE(private$.dataProvided) && !is.null(attr(original, "jmv-weights", exact = TRUE))) {
        on.exit(private$.data <- original, add = TRUE)
        if (!is.null(options)) {
            required <- as.character(unlist(options$varsRequired, use.names = FALSE))
            keep <- intersect(required, names(original))
            data <- original[, keep, drop = FALSE]
            for (key in c("jmv-weights", "jmv-weights-name"))
                attr(data, key) <- attr(original, key, exact = TRUE)
            private$.data <- data
        }
    }
    force(expr)
}

# An explicit frequency column and dataset weights may describe the same rows.
# Compare the original values before expansion, including the missingness pattern.
.descriptivesSameWeights <- function(data, variable) {
    weights <- attr(data, "jmv-weights", exact = TRUE)
    if (is.null(weights) || !length(variable))
        return(TRUE)
    if (!is.character(variable) || length(variable) != 1L || is.na(variable))
        return(FALSE)
    selected <- data[[variable]]
    source <- attr(data, "jmv-weights-name", exact = TRUE)
    if (length(source) && !identical(as.character(source), as.character(variable)))
        return(FALSE)
    is.numeric(selected) && is.numeric(weights) &&
        length(weights) == nrow(data) &&
        identical(as.numeric(weights), as.numeric(selected))
}

# Compare distances from the quartiles so a large measurement origin cannot
# inflate the tolerance. Allow only roundoff in the IQR-based distance, with
# no absolute floor for tiny values. A zero IQR leaves a single-point fence.
.outsideIqrFences <- function(x, multiplier, quartiles = NULL) {
    if (is.null(quartiles))
        quartiles <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
    width <- multiplier * (quartiles[2] - quartiles[1])
    if (!is.finite(width))
        return(rep(FALSE, length(x)))
    limit <- width + 32 * .Machine$double.eps * width
    (quartiles[1] - x > limit) | (x - quartiles[2] > limit)
}

# Keep labels beginning with e.g. <LOD readable in native table cells.
# Apply only to display strings, never to selection keys or saved values.
.descriptivesCellText <- function(x) {
    gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE)
}

# Percent scale, without the percent sign. A rounded endpoint can otherwise
# make an observed case disappear or imply that every observation qualifies.
.descriptivesPct <- function(pct, digits = 1L, trim = TRUE) {
    vapply(pct, function(p) {
        if (!is.finite(p)) return(NA_character_)
        places <- digits
        if (p > 0 && p < 100 && round(p, digits) %in% c(0, 100)) {
            places <- max(digits, 1L - floor(log10(min(p, 100 - p))))
            if (places > 16L) return(sprintf("%.16g", p))
        }
        text <- sprintf("%.*f", as.integer(places), p)
        if (trim && places > 0L) sub("[.]?$", "", sub("0+$", "", text)) else text
    }, character(1L), USE.NAMES = FALSE)
}
