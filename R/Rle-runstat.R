### =========================================================================
### Fixed-width running window summaries
### -------------------------------------------------------------------------
###


.runstat_Rle <- function(.NAME, x, k, ..., endrule, na.rm=FALSE)
{
    n <- length(x)
    k <- normargRunK(k=k, n=n, endrule=endrule)
    ans <- .Call2(.NAME, x, as.integer(k), ..., as.logical(na.rm),
                         PACKAGE="S4Vectors")
    if (endrule == "constant") {
        j <- (k + 1L) %/% 2L
        runLength(ans)[1L] <- runLength(ans)[1L] + (j - 1L)
        runLength(ans)[nrun(ans)] <- runLength(ans)[nrun(ans)] + (j - 1L)
    }
    ans
}


### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### runsum()
###

setGeneric("runsum", signature="x",
    function(x, k, endrule=c("drop", "constant"), ...)
        standardGeneric("runsum"))

setMethod("runsum", "Rle",
    function(x, k, endrule=c("drop", "constant"), na.rm=FALSE)
    {
        endrule <- match.arg(endrule)
        .runstat_Rle("C_Rle_runsum", x, k, endrule=endrule, na.rm=na.rm)
    }
)

setGeneric("runwtsum", signature="x",
    function(x, k, wt, endrule=c("drop", "constant"), ...)
        standardGeneric("runwtsum"))

setMethod("runwtsum", "Rle",
    function(x, k, wt, endrule=c("drop", "constant"), na.rm=FALSE)
    {
        wt <- as.numeric(wt)
        endrule <- match.arg(endrule)
        .runstat_Rle("C_Rle_runwtsum", x, k, wt, endrule=endrule, na.rm=na.rm)
    }
)


### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### runq()
###

setGeneric("runq", signature="x",
    function(x, k, i, endrule=c("drop", "constant"), ...)
        standardGeneric("runq"))

setMethod("runq", "Rle",
    function(x, k, i, endrule=c("drop", "constant"), na.rm=FALSE)
    {
        i <- as.integer(i)
        endrule <- match.arg(endrule)
        .runstat_Rle("C_Rle_runq", x, k, i, endrule=endrule, na.rm=na.rm)
    }
)


### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### runmean()
###

setGeneric("runmean", signature="x",
           function(x, k, endrule = c("drop", "constant"), ...)
               standardGeneric("runmean"))

setMethod("runmean", "Rle",
          function(x, k, endrule = c("drop", "constant"), na.rm = FALSE)
          {
              sums <- runsum(x, k, endrule, na.rm)
              if (na.rm) {
                  d <- Rle(rep(1L, length(x)))
                  d[is.na(x)] <- 0L
                  sums / runsum(d, k, endrule, na.rm)
              } else {
                  sums / k
              }
          })


### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### runmed()
###

### FIXME: Remove this in R 3.5
setMethod("smoothEnds", "Rle", function(y, k = 3)
          {
              oldOption <- getOption("dropRle")
              options("dropRle" = TRUE)
              on.exit(options("dropRle" = oldOption))
              callNextMethod(y = y, k = k)
          })

setMethod("runmed", "Rle",
          function(x, k, endrule = c("median", "keep", "drop", "constant"),
                   algorithm = NULL, print.level = 0)
          {
              if (!all(is.finite(runValue(x))))
                  stop("NA/NaN/Inf not supported in runmed,Rle-method")
              endrule <- match.arg(endrule)
              n <- length(x)
              k <- normargRunK(k = k, n = n, endrule = endrule)
              i <- (k + 1L) %/% 2L
              ans <- runq(x, k = k, i = i)
              if (endrule == "constant") {
                  runLength(ans)[1L] <- runLength(ans)[1L] + (i - 1L)
                  runLength(ans)[nrun(ans)] <-
                    runLength(ans)[nrun(ans)] + (i - 1L)
              } else if (endrule != "drop") {
                  ans <- c(head(x, i - 1L), ans, tail(x, i - 1L))
                  if (endrule == "median") {
                      ans <- smoothEnds(ans, k = k)
                  }
              }
              ans
          })

