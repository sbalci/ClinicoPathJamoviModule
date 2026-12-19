# jmvcore::select() copies the source row names onto a zero-row frame when
# no columns match. In that case an empty frame lets jmvcore validate unknown
# names, or lets the analysis show setup guidance for an empty selection.
# Keep the engine's NULL input and frames with any matching columns intact.
.descriptivesInput <- function(data, options) {
    if (is.data.frame(data) && !any(options$varsRequired %in% names(data)))
        return(data.frame())
    data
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
