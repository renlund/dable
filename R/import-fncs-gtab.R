##' group table (gtab) functions
##'
##' @param term character; name of a variable in data. Experimental: if a vector
##'     of character names is given, we try to create the corresponding gtab for
##'     all level combinations. If so, all arguments but 'data' is ignored.
##' @param data a data.frame
##' @param all logical; use all rows as one of the groups
##' @param all.first logical; put 'all' first
##' @param all.nm character; name of 'all' column
##' @param rev logical; reverse order of the levels of 'term
##' @name gtab-fncs
NULL

expand.levels <- function(x, data){
    dots <- as.data.frame(data)[, x]
    D <- as.list(NULL)
    for(i in seq_along(dots)){
        nm <- names(dots)[i]
        v <- dots[[nm]]
        u <- if(is.factor(v)) levels(v) else sort(unique(v[!is.na(v)]))
        if(length(u) == 0) next
        D[[nm]] <- factor(u, levels = u)
    }
    if(length(D) == 0){
        expand.grid(NULL)
    } else {
        do.call("expand.grid", args = D)
    }
}

##' @rdname gtab-fncs
##' @details gtab_maker: create grouping table from a term in data
##' @export
gtab_maker <- function(term, data, all = FALSE, all.first = FALSE,
                       all.nm = NULL, rev = FALSE){
    if(is.null(all.nm)) all.nm <- default.gtab.group.name() ## XK manually changed
    properties(term, class = "character", na.ok = FALSE)
    properties(data, class = "data.frame")
    properties(all, class = "logical", length = 1, na.ok = FALSE)
    properties(all.first, class = "logical", length = 1, na.ok = FALSE)
    properties(all.nm, class = "character", length = 1, na.ok = FALSE)
    properties(rev, class = "logical", length = 1, na.ok = FALSE)
    inclusion(names(data), nm = "names of data", include = term)
    if(length(term) == 1){
        y <- data[[term]]
        properties(y, nm = paste0("the variable used ('", term, "') for making groups"),
                   class = c("character", "factor"))
        L <- if(is.factor(y)) levels(y) else sort(unique(y[!is.na(y)]))
        if(rev) L <- rev(L)
        all.nm <- rename(all.nm, avoid = L)
        n <- nrow(data)
        R <- as.list(NULL)
        if(all & all.first) R[[all.nm]] <- rep(TRUE, n)
        for(i in seq_along(L)){
            R[[L[i]]] <- !is.na(y) & y == L[i]
        }
        if(all & !all.first) R[[all.nm]] <- rep(TRUE, n)
    } else {
        el <- expand.levels(term, data)
        d_el <- as.data.frame(data)[, term]
        R <- as.list(NULL)
        for(i in seq_along(el[[1]])){
            f <- rep(TRUE, nrow(d_el))
            for(j in seq_along(d_el)){
                f <- f & d_el[, j] == el[i, j, drop = TRUE]
            }
            R[[i]] <- f
        }
        for(i in seq_along(el)){
            el[[i]] <- paste0(term[i], ":", el[[i]])
        }
        foo <- function(x, y) paste0(x, ";", y)
        names(R) <- Reduce(foo, el)
        test <- unlist(lapply(R, \(x) sum(x)))
        if(length(indx <- which(test == 0)) > 0){
            w <- paste0("rows of only FALSE created for rows: ",
                        paste0(names(R)[indx], collapse = ", "), ".")
            warning(w)
        }
    }
    as.data.frame(R, check.names = FALSE)
}

if(FALSE){

    data <- data.frame(x = factor(LETTERS[c(1,2,2,1,1,2)]),
                       y = letters[c(2,1,2,2,1,1)],
                       z = c(0,0,1,0,1,0))

    R <- gtab_maker(c("x", "y"), data = data)
    ## term <- c("x", "y")
    ## all = FALSE
    ## all.first = FALSE
    ## all.nm = NULL
    ## rev = FALSE

}

## gtab_maker <- function(term, data, all = FALSE, all.first = FALSE,
##                        all.nm = NULL, rev = FALSE){
##     if(is.null(all.nm)) all.nm <- default.gtab.group.name() ## XK manually changed
##     properties(term, class = "character", length = 1, na.ok = FALSE)
##     properties(data, class = "data.frame")
##     properties(all, class = "logical", length = 1, na.ok = FALSE)
##     properties(all.first, class = "logical", length = 1, na.ok = FALSE)
##     properties(all.nm, class = "character", length = 1, na.ok = FALSE)
##     properties(rev, class = "logical", length = 1, na.ok = FALSE)
##     inclusion(names(data), nm = "names of data", include = term)
##     y <- data[[term]]
##     properties(y, nm = paste0("the variable used ('", term, "') for making groups"),
##                class = c("character", "factor"))
##     L <- if(is.factor(y)) levels(y) else sort(unique(y[!is.na(y)]))
##     if(rev) L <- rev(L)
##     all.nm <- rename(all.nm, avoid = L)
##     n <- nrow(data)
##     R <- as.list(NULL)
##     if(all & all.first) R[[all.nm]] <- rep(TRUE, n)
##     for(i in seq_along(L)){
##         R[[L[i]]] <- !is.na(y) & y == L[i]
##     }
##     if(all & !all.first) R[[all.nm]] <- rep(TRUE, n)
##     as.data.frame(R, check.names = FALSE)
## }

# - #' @rdname gtab-fncs
# - #' @details check_gtab: check a grouping table
# - #' @export
check_gtab <- function(gtab, n = NULL){
    properties(gtab, class = "data.frame")
    if(!is.null(n)){
        properties(n, class = c("integer", "numeric"),
                   length = 1, na.ok = FALSE)
        if(nrow(gtab) != n){
            s <- paste0("gtab need to have ", n, " rows.")
            stop(s)
        }
    }
    l <- unlist(lapply(gtab, function(z) class(z)[1] == "logical"))
    if(any(!l)){
        s <- paste0("gtab contains non-logical columns (",
                    paste0(names(l)[!l], collapse= ", "),
                    ")")
        stop(s)
    }
    m <- unlist(lapply(gtab, function(z) any(is.na(z))))
    if(any(m)){
        s <- paste0("gtab has columns (",
                    paste0(names(m)[m], collapse = ", "),
                    ") with missing values")
        stop(s)
    }
    cs <- colSums(gtab)
    if(any(cs==0)){
        s <- paste0("gtab specifies empty subgroup")
        stop(s)
    }
    gtab
}

# - #' @rdname gtab-fncs
# - #' @details gtab_equiv2factor: test if grouping table could be defined by a
# - #'     single factor
# - #' @export
gtab_equiv2factor <- function(gtab, na.ok = FALSE, verbose = TRUE){
    check_gtab(gtab)
    cs <- colSums(gtab)
    if(length(cs) <= 1){
        if(verbose) message("gtab needs to have 2 or more columns")
        FALSE
    }
    if(sum(cs >= 1) <= 1){
        if(verbose) message("gtab needs to specify at least 2 non-empty groups")
        FALSE
    }
    rs <- rowSums(gtab)
    overlap <- any(rs > 1)
    if(overlap){
        if(verbose) message("overlapping groups")
        FALSE
    } else if(na.ok){
        TRUE
    } else {
        if( any(rs == 0) ){
            if(verbose) message("some individuals belongs to no group")
            FALSE
        } else {
            TRUE
        }
    }
}

# - #' @rdname gtab-fncs
# - #' @details gtab2factor: create a factor from a grouping table (if possible)
# - #' @export
gtab2factor <- function(gtab, na.ok = TRUE, verbose = FALSE, ref = NULL){
    equiv <- gtab_equiv2factor(gtab, na.ok = na.ok, verbose = verbose)
    if(equiv){
        L <- names(gtab)
        N <- length(gtab)
        n <- nrow(gtab)
        x <- rep(NA_character_, n)
        for(i in seq_along(gtab)){
            x[which(gtab[[i]])] <- L[i]
        }
        if(!is.null(ref)){
            properties(ref, class = c("numeric", "integer"), length = 1,
                       na.ok = FALSE)
            ## one_of(ref, nm = 'the reference point', set = 1:N)
            if(ref >= 1 & ref <= N){
                factor(x, levels = L[c(ref, setdiff(1:N,ref))])
            } else {
                s <- paste0("gtab2factor has been given a reference ",
                            "point outside the range; it is ignored")
                warning(s)
                factor(x, levels = L)
            }
        } else {
            factor(x, levels = L)
        }
    } else {
        warning("gtab not equivalent to a factor")
        factor(character(0)) ## what should be returned (if anything)?
    }
}
