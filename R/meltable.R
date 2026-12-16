##' make a dable long
##'
##' A dable from a gtab with many entries can become very wide, use meltable to
##' turn it into long format. Will currently only use the desc-part of the
##' dable.
##' @param x a dable
##' @return a long data set corresponding to the desc-part of the input dable
##' @export
meltable <- function(x, simplify = TRUE){
    p <- attr(x, "part")
    rp <- rle(p)
    rpv <- rp$values
    kill <- grepl("(comp)|(test)", rpv)
    set <- rpv[!kill]
    R <- NULL
    for(i in seq_along(set)){ ## i = 3
        v <- set[i]
        if(v == "meta") next
        indx <- which(p %in% c("meta", v))
        r <- cbind(x[, indx], desc = sub("^desc:", "", v))
        R <- rbind(R, r)
    }
    if(simplify & any(grepl(";", R$desc))){
        sp <- strsplit(R$desc, split = ";")
        n <- length(sp[[1]])
        foo <- function(x, i) unlist(lapply(x, \(x) x[i]))
        for(i in 1:n){ ## i = 1
            tmp  <- strsplit(foo(sp, i), split = ":")
            nm <- unique(foo(tmp, 1))
            if(length(nm) == 1){
                R[[nm]] <- type.convert(foo(tmp, 2), as.is = TRUE)
            } else {
                s <- paste0("weirdness in desc-column part ", i, ".")
                warning(s)
            }
        }
    }
    R
}
