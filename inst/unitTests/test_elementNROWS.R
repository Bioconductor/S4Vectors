test_elementNROWS_dispatch <- function()
{
    classname <- "S4VectorsNrowsTestMatrix"
    where <- new.env(parent=globalenv())
    setClass(classname, contains="matrix", where=where)
    setMethod("dim", classname, function(x) c(1L, 4L), where=where)
    on.exit({
        removeMethod("dim", classname, where=where)
        removeClass(classname, where=where)
    })

    plain <- matrix(1:4, nrow=2L)
    classed <- new(getClass(classname, where=where), plain)
    frame <- data.frame(x=1:3)
    checkIdentical(elementNROWS(list(plain, classed, frame)), c(2L, 1L, 3L))
}
