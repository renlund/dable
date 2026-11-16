.diff <- function() "Difference"
.stddiff <- function() "Standardized difference"
.stddiff_abbr <- function() "Std. diff."

compBaser <- function(fnc, info = NULL, ...){
    if(is.null(info)) info <- attr(fnc, "label")
    data.frame(comp = fnc(...),
               comp.info = info)
}

## --------------------------------------------------------------------- general

##' general comparers
##'
##' functions to compare any variables
##' @param x input vector
##' @param weight case weight
##' @param g grouping variable
##' @param ... arguments passed
##' @name comp-all
NULL

##' @rdname comp-all
##' @description empty.std: empty standardized difference calculated
##' @export
empty.std <- function(...){
    NA_real_
}
attr(empty.std, "label") <- .stddiff_abbr()

##' @rdname comp-all
##' @description empty.std.bl: empty standardized difference calculated (for baseline tables)
##' @export
empty.std.bl <- function(...){
    data.frame(comp = NA_real_, comp.info = .stddiff())
}
attr(empty.std.bl, "meta") <- "comp.info"

##' @rdname comp-all
##' @description empty.diff: empty standardized difference calculated
##' @export
empty.diff <- function(...){
    NA_real_
}
attr(empty.diff, "label") <- .diff()

##' @rdname comp-all
##' @description empty.diff.bl: empty standardized difference calculated (for baseline tables)
##' @export
empty.diff.bl <- function(...){
    data.frame(comp = NA_real_, comp.info = .diff())
}
attr(empty.diff.bl, "meta") <- "comp.info"

## ------------------------------------------------------------------------ real

##' 'real' comparers
##'
##' functions to compare real variables
##' @param x input vector
##' @param weight case weight
##' @param g grouping variable
##' @param ... arguments passed
##' @name comp-real
NULL

##' @rdname comp-real
##' @description real.std: (weighted) 'real' standardized difference
##' @export
real.std <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    ( d.mean(x = x[x_i], weight = weight[x_i]) -
      d.mean(x = x[y_i], weight = weight[y_i]) ) /
        sqrt( (d.sd(x = x[x_i], weight = weight[x_i], ...)^2 +
               d.sd(x = x[y_i], weight = weight[y_i], ...)^2  ) / 2 )
}
attr(real.std, "label") <- .stddiff_abbr()


##' @rdname comp-real
##' @description real.diff: (weighted) difference in mean value
##' @export
real.diff <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    d.mean(x = x[x_i], weight = weight[x_i]) -
        d.mean(x = x[y_i], weight = weight[y_i])
}
attr(real.diff, "label") <- .diff()

##' @rdname comp-real
##' @description real.diff_ci: (weighted) difference in mean value and
##'     confidence interval thereof
##' @export
real.diff_ci <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    nx <- sum(x_i)
    y_i <- g == levels(g)[2]
    ny <- sum(y_i)
    sx <- d.sd(x = x[x_i], weight = weight[x_i], ...)
    sy <- d.sd(x = x[y_i], weight = weight[y_i], ...)
    f <- ( (1/(nx-1))*(ny*sx^2/(ny*sx^2+nx*sy^2))^2 +
           (1/(ny-1))*(nx*sy^2/(nx*sy^2+ny*sx^2))^2 )^(-1)
    ## (sx^2/nx + sy^2/ny)^2 /
    ##     ( sx^4 / (nx^2 * (nx-1)) + sy^4 / (ny^2 * (ny-1)) )
    se <- sqrt( sx^2 / nx  + sy^2 / ny )
    d <- d.mean(x = x[x_i], weight = weight[x_i]) -
        d.mean(x = x[y_i], weight = weight[y_i])
    sprintf("%s (%s - %s)",
            dafonumb1(d),
            dafonumb(d - qt(0.975, df = f) * se),
            dafonumb(d + qt(0.975, df = f) * se))
}
attr(real.diff_ci, "label") <- "Mean (95% CI)"

## ##' @rdname comp-real
## ##' @description real.diff.bl: (weighted) difference in mean value (for baseline tables)
## ##' @export
## real.diff.bl <- function(x, g, weight = NULL, ...){
##     compBaser(real.diff, x = x, g = g, weight = weight, bl = TRUE)
## }
## attr(real.diff.bl, "meta") <- "comp.info"

## ------------------------------------------------------------------------ catg

##' 'catg' comparers
##'
##' functions to compare catg variables
##' @param x input vector
##' @param g grouping variable
##' @param weight case weight
##' @param ... arguments passed
##' @importFrom MASS ginv
##' @name comp-catg
NULL

##' @rdname comp-catg
##' @description catg.std: (weighted) 'catg' standardized difference
##' @export
catg.std <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    p1 <- catg.count_prop(x = x[x_i], weight = weight[x_i])[["Proportion"]]
    p2 <- catg.count_prop(x = x[y_i], weight = weight[y_i])[["Proportion"]]
    k <- length(p1)
    if(k == 1) return(NA_real_)
    S <- matrix(NA, nrow = k, ncol = k)
    for(i in 1:k){
        for(j in 1:k){
            if(i == j){
                S[i, j] <- (p1[i]*(1-p1[i]) + p2[i]*(1-p2[i])) / 2
            } else {
                S[i, j] <- -(p1[i]*p1[j] + p2[i]*p2[j]) / 2
            }
        }
    }
    STDD <- if(all(S == 0)){
             Inf
         } else if(is.null(
                    tryCatch(INV <- MASS::ginv(S), ##solve(S)
                             error = function(e){
                                 NULL
                             })
                )){
             Inf
         } else{
             sqrt(t(p1-p2) %*% INV %*% (p1-p2))
         }
    as.numeric(STDD)
}
attr(catg.std, "label") <- .stddiff_abbr()


##' @rdname comp-catg
##' @description catg.diff: (weighted) difference in proportion
##' @export
catg.diff <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    p1 <- catg.count_prop(x = x[x_i], weight = weight[x_i])#[["Proportion"]]
    p2 <- catg.count_prop(x = x[y_i], weight = weight[y_i])#[["Proportion"]]
    R <- data.frame(Variable = di.Variable(x, ...),
                    B = p1$Proportion - p2$Proportion)
    names(R)[2] <- .diff()
    R
}
attr(catg.diff, "meta") <- "Variable"

## ##' @rdname comp-catg
## ##' @description catg.diff: (weighted) difference in proportion for baseline table
## ##' @export
## catg.diff.bl <- function(x, g, weight = NULL, ...){
##     R <- catg.diff(x = x, g = g, weight = weight, ...)
##     R$B = .diff()
##     names(R)[2:3] <- c("comp", "comp.info")
##     R
## }
## attr(catg.diff.bl, "meta") <- "Variable"

## ------------------------------------------------------------------------ bnry

##' 'lcat' comparers
##'
##' functions to compare lcat variables
##' @param x input vector
##' @param weight case weight
##' @param g grouping variable
##' @param ... arguments passed
##' @name comp-bnry
NULL

lcat.std <- empty.std
## lcat.std.bl <- empty.std.bl
lcat.diff <- empty.diff
##lcat.diff.bl <- empty.diff.bl



## ------------------------------------------------------------------------ bnry

##' 'bnry' comparers
##'
##' functions to compare bnry variables
##' @param x input vector
##' @param weight case weight
##' @param g grouping variable
##' @param ... arguments passed
##' @name comp-bnry
NULL


##' @rdname comp-bnry
##' @description bnry.std: (weighted) standardized difference for 'bnry'
##' @export
bnry.std <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    p1 <- bnry.count_prop(x = x[x_i], weight = weight[x_i])[["Proportion"]]
    p2 <- bnry.count_prop(x = x[y_i], weight = weight[y_i])[["Proportion"]]
    (p1 - p2) / sqrt((p1*(1-p1) + p2*(1-p2)) / 2)
}
attr(bnry.std, "label") <- .stddiff_abbr()


##' @rdname comp-bnry
##' @description bnry.diff: (weighted) risk difference
##' @export
bnry.diff <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    p1 <- bnry.count_prop(x = x[x_i], weight = weight[x_i])[["Proportion"]]
    p2 <- bnry.count_prop(x = x[y_i], weight = weight[y_i])[["Proportion"]]
    p1 - p2
}
attr(bnry.diff, "label") <- .diff()

## ##' @rdname comp-bnry
## ##' @description bnry.diff.bl: (weighted) risk difference (baseline)
## ##' @export
## bnry.diff.bl <- function(x, g, weight = NULL, ...){
##     compBaser(bnry.diff, x = x, g = g, weight = weight)
## }
## attr(bnry.diff.bl, "meta") <- "comp.info"

##' @rdname comp-bnry
##' @description risk_ratio: (weighted) risk ratio
##' @export
risk_ratio <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    p1 <- bnry.count_prop(x = x[x_i], weight = weight[x_i])[["Proportion"]]
    p2 <- bnry.count_prop(x = x[y_i], weight = weight[y_i])[["Proportion"]]
    p1 / p2
}
attr(risk_ratio, "label") <- "Risk ratio"

##' @rdname comp-bnry
##' @description risk_ratio.bl: (weighted) risk ratio (baseline)
##' @export
risk_ratio.bl <- function(x, g, weight = NULL, ...){
    compBaser(risk_ratio, x = x, g = g, weight = weight)
}
attr(risk_ratio.bl, "meta") <- "comp.info"

##' @rdname comp-bnry
##' @description odds_ratio: (weighted) odds ratio
##' @export
odds_ratio <- function(x, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    p1 <- bnry.count_prop(x = x[x_i], weight = weight[x_i])[["Proportion"]]
    p2 <- bnry.count_prop(x = x[y_i], weight = weight[y_i])[["Proportion"]]
    (p1 / (1-p1) ) / (p2 / (1-p2))
}
attr(odds_ratio, "label") <- "Odds ratio"

##' @rdname comp-bnry
##' @description odds_ratio.bl: (weighted) odds ratio (baseline)
##' @export
odds_ratio.bl <- function(x, g, weight = NULL, ...){
    compBaser(odds_ratio, x = x, g = g, weight = weight)
}
attr(odds_ratio.bl, "meta") <- "comp.info"

## ------------------------------------------------------------------------ date

##' 'date' comparers
##'
##' functions to compare date variables
##' @param x input vector
##' @param weight case weight
##' @param g grouping variable
##' @param ... arguments passed
##' @name comp-date
NULL

##' @rdname comp-date
##' @description date.std: (weighted) standardized difference for 'date' ( = real.std
##'     applied to x interpreted as an integer)
##' @export
date.std <- function(x, g, weight = NULL, ...){
    real.std(x = as.integer(x), g = g, weight = weight)
}
attr(date.std, "label") <- .stddiff_abbr()


##' @rdname comp-date
##' @description date.diff: (weighted) difference for 'date' ( = real.diff
##'     applied to x interpreted as an integer)
##' @export
date.diff <- function(x, g, weight = NULL, ...){
    real.diff(x = as.integer(x), g = g, weight = weight)
}
attr(date.diff, "label") <- .diff()

## ##' @rdname comp-date
## ##' @description date.diff.bl: (weighted) difference for 'date' ( = real.diff
## ##'     applied to x interpreted as an integer)
## ##' @export
## date.diff.bl <- function(x, g, weight = NULL, ...){
##     compBaser(date.diff, x = x, g = g, weight = weight)
## }
## attr(date.diff.bl, "meta") <- "comp.info"

## ------------------------------------------------------------------------ surv

##' 'surv' comparers
##'
##' functions to compare surv variables
##' @param time time component of time-to-event variable
##' @param event event component of time-to-event variable
##' @param weight case weight
##' @param g grouping variable
##' @param ... arguments passed
##' @name comp-surv
NULL

##' @rdname comp-surv
##' @description surv.std: (weighted) standardized difference for 'surv'
##' @export
surv.std <- function(time, event, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    n1 <- d.sum(x = event[x_i], weight = weight[x_i])
    n2 <- d.sum(x = event[y_i], weight = weight[y_i])
    t1 <- d.sum(x = time[x_i], weight = weight[x_i])
    t2 <- d.sum(x = time[y_i], weight = weight[y_i])
    (n1 / t1 - n2 / t2) / sqrt((n1 / t1 + n2 / t2) / 2)
}
attr(surv.std, "label") <- .stddiff_abbr()


##' @rdname comp-surv
##' @description surv.diff: (weighted) rate difference for 'surv'
##' @export
surv.diff <- function(time, event, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    n1 <- d.sum(x = event[x_i], weight = weight[x_i])
    n2 <- d.sum(x = event[y_i], weight = weight[y_i])
    t1 <- d.sum(x = time[x_i], weight = weight[x_i])
    t2 <- d.sum(x = time[y_i], weight = weight[y_i])
    (n1 / t1 - n2 / t2)
}
attr(surv.diff, "label") <- .diff()

## ##' @rdname comp-surv
## ##' @description surv.diff.bl: (weighted) difference for 'surv' (baseline)
## ##' @export
## surv.diff.bl <- function(time, event, g, weight = NULL, ...){
##     compBaser(surv.diff, time = time, event = event,
##               g = g, weight = weight)
## }
## attr(surv.diff.bl, "meta") <- "comp.info"

##' @rdname comp-surv
##' @description rate_ratio: ratio of the (weighted) rates
##' @export
rate_ratio <- function(time, event, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    x_i <- g == levels(g)[1]
    y_i <- g == levels(g)[2]
    e1 <- eventrate(time = time[x_i], event = event[x_i], weight = weight[x_i])
    e2 <- eventrate(time = time[y_i], event = event[y_i], weight = weight[y_i])
    e1$Rate / e2$Rate
}
attr(rate_ratio, "label") <- "Rate ratio"

##' @rdname comp-surv
##' @description rate_ratio.bl: ratio of the (weighted) rates (baseline)
##' @export
rate_ratio.bl <- function(time, event, g, weight = NULL, ...){
    compBaser(rate_ratio, time = time, event = event, g = g, weight = weight)
}
attr(rate_ratio.bl, "meta") <- "comp.info"

##' @rdname comp-surv
##' @description hazard_ratio: (weighted) hazard ratio
##' @export
hazard_ratio <- function(time, event, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    g <- factor(g, levels = rev(levels(g)))
    mod <- survival::coxph(survival::Surv(time, event) ~ g, weight = weight)
    as.numeric(exp(mod$coefficients)[1])
}
attr(hazard_ratio, "label") <- "Hazard ratio"

##' @rdname comp-surv
##' @description hazard_ratio.bl: (weighted) hazard ratio (baseline)
##' @export
hazard_ratio.bl <- function(time, event, g, weight = NULL, ...){
    compBaser(hazard_ratio, time = time, event = event, g = g, weight = weight)
}
attr(hazard_ratio.bl, "meta") <- "comp.info"

##' @rdname comp-surv
##' @description hr_ci:  (weighted) hazard ratio and confidence interval
##' @export
hr_ci <- function(time, event, g, weight = NULL, ...){
    if(!is.factor(g)) g <- factor(g)
    g <- factor(g, levels = rev(levels(g)))
    mod <- survival::coxph(survival::Surv(time, event) ~ g, weight = weight)
    v <- exp(as.numeric(c(mod$coefficients[1], stats::confint(mod))))
    do.call(sprintf, args = c(list(fmt = "%s (%s-%s)"), as.list(dafonumb(v))))
}
attr(hr_ci, "label") <- "Hazard Ratio"

##' @rdname comp-surv
##' @description hr_ci.bl: (weighted) hazard ratio and confidence interval (baseline)
##' @export
hr_ci.bl <- function(time, event, g, weight = NULL, ...){
    compBaser(hr_ci, time = time, event = event, g = g, weight = weight)
}
attr(hr_ci.bl, "meta") <- "comp.info"
