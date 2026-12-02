encode_knn <-
function (features, centres, scales) 
{
    blocks <- lapply(names(features), function(name) {
        x <- features[[name]]
        if (is.numeric(x)) {
            block <- matrix((x - centres[[name]])/scales[[name]], 
                ncol = 1)
            colnames(block) <- name
            return(block)
        }
        stopifnot(is.factor(x), !anyNA(x))
        block <- outer(as.character(x), levels(x), FUN = "==") * 
            1
        colnames(block) <- paste(name, levels(x), sep = "__")
        block
    })
    result <- do.call(cbind, blocks)
    stopifnot(all(is.finite(result)))
    result
}
vote_knn <-
function (indices, labels, k, classes) 
{
    codes <- as.integer(labels)
    winners <- apply(indices[, seq_len(k), drop = FALSE], 1, 
        function(row) {
            neighbours <- codes[row]
            votes <- tabulate(neighbours, nbins = length(classes))
            tied <- which(votes == max(votes))
            neighbours[which(neighbours %in% tied)[1]]
        })
    factor(classes[winners], levels = classes)
}
