if (requireNamespace('regtools', quietly = TRUE)) {
   knnest_fn <- regtools::knnest
} else {
   env <- new.env(parent = globalenv())
   sys.source('R/KNN.R', envir = env)
   knnest_fn <- env$knnest
}

xdata <- list(
   x = matrix(c(1, 2, 3, 4), ncol = 2),
   idxs = matrix(c(1L, 2L, 1L, 2L), nrow = 2, byrow = TRUE)
)
class(xdata) <- 'preknn'

err <- tryCatch(
   {
      knnest_fn(y = c(10, 20), xdata = xdata, k = 2)
      NULL
   },
   error = function(e) conditionMessage(e)
)

stopifnot(!is.null(err))
stopifnot(identical(err, 'Deprecated, use kNN instead'))
