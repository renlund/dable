empty <- function(...) NA

## --------------------------------------------------------------------- general
##' general describers
##'
##' functions to describe any variable
##' @param x input vector
##' @param weight case weight
##' @param ... arguments passed
##' @name desc-all
NULL

##' @rdname desc-all
##' @description d.label: variable label
##' @export
d.label <- function(x, ...){
    dots <- list(...)
    l <- dots$.label
    if(is.null(l)) NA_character_ else l
}
attr(d.label, "label") <- "Variable"
attr(d.label, "meta") <- "Variable"

##' @rdname desc-all
##' @description: d.dots: extract all info from dots
##' @export
d.dots <- function(x, weight = NULL, ...){
    dots <- list(...)
    klass <- function(x) class(x)[1]
    data.frame(dot = names(dots),
               what = unlist(lapply(dots, klass)),
               value = unlist(dots))
}
attr(d.dots, "meta") <- c("dot", "what")

##' @rdname desc-all
##' @description d.n: length of non-missing x or sum of weights (if given)
##' @export
d.n <- function(x, weight = NULL, ...){
    if(is.null(weight)) length(x[!is.na(x)]) else sum(weight[!is.na(x)])
}
attr(d.n, "label") <- "N"

##' @rdname desc-all
##' @description d.length: length of vector
##' @export
d.length <- function(x, ...){
    length(x)
}
attr(d.length, "label") <- "Length"

##' @rdname desc-all
##' @description d.sum: (weighted) sum of vector
##' @export
d.sum <- function(x, weight = NULL, ...){
    y <- if(is.null(weight)) x else x * weight
    sum(y, na.rm = TRUE)
}
attr(d.sum, "label") <- "Sum"

##' @rdname desc-all
##' @description n.unique: number of unique non-missing values in x
##' @export
n.unique <- function(x, ...) length(unique(x[!is.na(x)]))
attr(n.unique, "label") <- "Unique"

##' @rdname desc-all
##' @description n.NA: number of missing values in x
##' @export
n.NA <- function(x, ...) sum(is.na(x))
attr(n.NA, "label") <- "Missing"

##' @rdname desc-all
##' @description d.mode: (weighted) mode (most common value(s))
##' @export
d.mode <- function(x, weight = NULL, ...){
    if(is.null(weight)) weight <- rep(1L, length(x))
    count <- tapply(X = weight, INDEX = x, FUN = sum, na.rm = TRUE)
    paste0(names(which.max(count)), collapse = "; ")
}
attr(d.mode, "label") <- "Mode"


## ------------------------------------------------------------------------ real

##' 'real' describers
##'
##' functions to describe real variables
##' @param x input vector
##' @param weight case weight
##' @param sd.weight character; which type of standard deviation is sought?
##' @param probs probabilities
##' @param ... arguments passed
##' @importFrom stats weighted.mean
##' @importFrom Hmisc wtd.quantile
##' @name desc-real
NULL

##' @rdname desc-real
##' @description d.min: minimum
##' @export
d.min <- function(x, ...){
    if(all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
}
attr(d.min, "label") <- "Min"

##' @rdname desc-real
##' @description d.max: maximum
##' @export
d.max <- function(x, ...){
    if(all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}
attr(d.max, "label") <- "Max"

##' @rdname desc-real
##' @description min_max: minimum and maximum
##' @export
min_max <- function(x, ...){
    data.frame(Min = d.min(x),
               Max = d.max(x))
}

##' @rdname desc-real
##' @description d.mean: (weighted) mean value
##' @export
d.mean <- function(x, weight = NULL, ...){
    ## browser()
    if(is.null(weight)){
        mean(x, na.rm = TRUE)
    } else {
        stats::weighted.mean(x, w = weight, na.rm = TRUE)
    }
}
attr(d.mean, "label") <- "Mean"

##' @rdname desc-real
##' @description d.sd: (weighted) standard deviation. Note: unclear to me how
##'     what is the most sensible definition, but the default method is the
##'     approximation proposed by Leslie Kish.
##' @export
d.sd <- function(x, weight = NULL, sd.weight = "kish", ...){
    match.arg(arg = sd.weight, choices = c("kish", "case", "sample"))
    if(is.null(weight)){
        stats::sd(x, na.rm = TRUE)
    } else {
        y <- x[!is.na(x)]
        w <- weight[!is.na(x)]
        n <- length(x)
        if(n < 2){
            NA_real_
        } else {
            if(sd.weight == "case"){
                if(sum(w) == 1){
                    NA_real_
                } else {
                    sqrt( sum( w * (y - d.mean(y, w))^2 ) / (sum(w) - 1) )
                }
            } else if(sd.weight == "sample"){
                sqrt( sum( w * (y - d.mean(y, w))^2 ) / (sum(w)) )
            } else if(sd.weight == "kish"){
                n_eff <- ( sum(w)^2 ) / sum(w^2)
                sqrt( (n_eff / (n_eff - 1)) * sum( w * (y - d.mean(y, w))^2 ) / (sum(w)) )
            }
        }
    }
}
attr(d.sd, "label") <- "SD"

##' @rdname desc-real
##' @description mean_sd: (weighted) mean and standard deviation
##' @export
mean_sd <- function(x, weight = NULL, ...){
    data.frame(Mean = d.mean(x, weight),
               SD = d.sd(x, weight, ...))
}

##' @rdname desc-real
##' @description d.quantile: (weighted) quantiles (wrapper for Hmisc::wtd.quantile)
##' @export
d.quantile <- function(x, weight = NULL, probs = c(.25, .5, .75), ...){
    y <- Hmisc::wtd.quantile(x = x, weights = weight, probs = probs, ...)
    r <- as.data.frame(t(y))
    names(r) <- sprintf("Pct%s", probs)
    r
}

## not rely on Hmisc??
## weighted quantiles
## https://aakinshin.net/posts/weighted-quantiles/

##' @rdname desc-real
##' @description quartile: (weighted) quartiles
##' @export
quartile <- function(x, weight = NULL, ...){
    r <- d.quantile(x = x, weight = weight, probs = c(.25, .5, .75))
    names(r) <- sprintf("Q%s", 1:3)
    r
}


## ------------------------------------------------------------------------ bnry

##' 'bnry' describers
##'
##' functions to describe bnry variables
##' @param x input vector
##' @param weight case weight
##' @param ... arguments passed
##' @name desc-bnry
NULL

##' @rdname desc-bnry
##' @description bnry.count_prop: (weighted) count and proportion of non-reference
##' @export
bnry.count_prop <- function(x, weight = NULL, ...){
    l <- levels(as.factor(x))
    ref <- l[1]
    if(is.null(weight)) weight <- rep(1L, length(x))
    i <- !is.na(x)
    if(any(!i)){
        x <- x[i]
        weight <- weight[i]
    }
    count <- sum(weight[x != ref])
    count[is.na(count)] <- 0 ## bad soution?
    W <- sum(weight)
    data.frame(
        Level = l[2],
        Count = count,
        Proportion = if(W != 0) count / W else NA_real_
    )
}
attr(bnry.count_prop, "meta") <- c("Level")


## ------------------------------------------------------------------------ catg

##' 'catg' describers
##'
##' functions to describe catg variables
##' @param x input vector
##' @param weight case weight
##' @param ... arguments passed
##' @name desc-catg
NULL

##' @rdname desc-catg
##' @description catg.count_prop: (weighted) count and proportion of categorical
##'     levels
##' @export
catg.count_prop <- function(x, weight = NULL, ...){
    if(is.null(weight)) weight <- rep(1L, length(x))
    count <- tapply(X = weight, INDEX = x, FUN = sum, na.rm = TRUE)
    count[is.na(count)] <- 0 ## bad solution?
    W <- sum(weight[!is.na(x)])
    data.frame(Level = attr(count, "dimnames")[[1]],
               Count = as.numeric(count),
               Proportion = if(W != 0) count / W else NA_real_)
}
attr(catg.count_prop, "meta") <- "Level"



## ----------------------------------------------------------------------- lcat

##' 'lcat' describers
##'
##' functions to describe lcat variables
##' @param x input vector
##' @param weight case weight
##' @param ... arguments passed
##' @name desc-lcat
NULL


## ------------------------------------------------------------------------ date

##' 'date' describers
##'
##' functions to describe date variables
##' @param x input vector
##' @param weight case weight
##' @param date.format  the format of dates
##' @param ... arguments passed
##' @name desc-date
NULL

##' @rdname desc-date
##' @description date.min_max: minimum and maximum for dates
##' @export
date.min_max <- function(x, date.format = dpget("date.format"), ...){
    data.frame(min = format(d.min(x), format = date.format),
               max = format(d.max(x), format = date.format))
}

## ------------------------------------------------------------------------ surv

##' 'surv' describers
##'
##' functions to describe surv variables
##' @param time time component of time-to-event variable
##' @param event event component of time-to-event variable
##' @param weight case weight
##' @param time.unit numeric; if provided 'time' will be divided by this number
##' @param km.tp numeric; if provided the KM estimated rate at this time point
##'     will be calculated
##' @param km.perc logical; if TRUE give KM rates as percentages
##' @param ... arguments passed
##' @name desc-surv
NULL

##' @rdname desc-surv
##' @description eventrate: (weighted) time, events and rate thereof
##' @export
eventrate <- function(time, event, weight = NULL, time.unit = NULL,
                      km.tp = NULL, km.perc = FALSE, ...){
    if(!is.null(time.unit)) time <- time / time.unit
    r <- data.frame(Time = d.sum(time, weight = weight),
                    Events = d.sum(event, weight = weight))
    if(is.null(km.tp)){
        r$Rate <- with(r, expr = Events / Time)
    } else {
        if(length(km.tp) == 1){
            r$KM <- KMrate(time = time, event = event, weight = weight,
                           km.tp = km.tp, km.perc = km.perc)
        } else {
            if(is.null(l <- names(km.tp))){
                l <- sprintf("KM %.2f", km.tp)
            }
            for(i in seq_along(km.tp)){
                r[[l[i]]] <- KMrate(time = time, event = event, weight = weight,
                                    km.tp = km.tp[i], km.perc = km.perc)
            }
        }
    }
    r
}

KMrate <- function(time, event, weight = NULL, km.tp, km.perc = FALSE){
    properties(km.perc, class = "logical", length = 1, na.ok = FALSE)
    properties(km.tp, class = c("integer", "numeric"), length = 1, na.ok = FALSE )
    sf <- survival::survfit.formula(survival::Surv(time = time, event = event) ~ 1,
                                    weights = weight)
    d <- with(sf, data.frame(time = time, rate = 1-surv))
    maxt <- max(d$time)
    if(maxt < km.tp){
        w <- paste0("KM rate at ", km.tp, " requested, but time ends at ",
                    maxt, ".")
        warning(w)
        NA_real_
    } else {
        with(subset(d, time <= km.tp), if(km.perc) 100 * max(rate) else max(rate))
    }
}

if(FALSE){

    n = 100
    time = runif(n, 0.1, 2)
    event = rbinom(n, 1, 0.3)
    weight = NULL
    km.tp = 1
    KMrate(time, event, weight, km.tp)
    km.tp = c(0.5, 1.1)
    KMrate(time, event, weight, km.tp)
    time.unit = NULL
    eventrate(time, event, weight, time.unit, km.tp)
    eventrate(time, event, weight, time.unit, setNames(km.tp, nm = c("Foo", "Bar")))
    eventrate(time, event, weight, time.unit, km.perc = TRUE,
              setNames(km.tp, nm = c("Foo", "Bar")))

}
