

#' @title Consecutive Modulo
#' 
#' @param e1 non-negative \link[base]{numeric} scalar or \link[base]{vector}
#' 
#' @param e2 named \link[base]{numeric} \link[base]{vector}
#' 
#' @param ... additional parameters of the (unexported) function `mod_()`
#' 
#' @examples
#' c(NA, 0, 29.3) |>
#'  cmod(e2 = consec:::teaspoon) |>
#'  print(n = 3L)
#'  
#' (Sys.Date() - as.Date('2020-01-01')) |>
#'  as.numeric() |>
#'  cmod(e2 = consec:::day)
#'  
#' 82.3753 |>
#'  cmod(e2 = consec:::dms)
#' 
#' @importFrom stats na.omit
#' @importFrom utils head
#' @keywords consecutive modulo
#' @export
cmod <- \(e1, e2, ...) {
  
  if (any(e1 < 0, na.rm = TRUE)) stop('`e1` must be non-negative!')
  
  n1 <- length(e1)
  n2 <- length(e2)
  if (!n2) stop('units (parameter `e2`) must not be NULL')
  #if (!n1) # allow this!!!
  
  id_mult <- e2 |>
    allow_multiple(...)
    
  z <- array(NA_integer_, dim = c(n1, n2), dimnames = list(NULL, names(e2)))
  
  for (i in seq_len(n2)) {
    if (i == 1L) {
      m <- e1 |> 
        mod_(e2 = e2[i], ...)
      z[,i] <- m # drops attr
    } else {
      m <- m |>
        attr(which = 'mod', exact = TRUE) |> 
        mod_(e2 = e2[i], ...)
      z[,i] <- m # drops attr
    }
  }
  
  rm(m)
  
  if (!all(id_mult)) {
    if (any(z[,!id_mult] %notin% c(0L, 1L, NA_integer_))) stop()
  }
  
  z[which(z == 0L)] <- NA_character_
  
  attr(z, which <- 'mult') <- id_mult
  
  class(z) <- c('cmod', class(z)) |>
    unique.default()
  return(z)
}


#' @export
format.cmod <- \(x, n = ncol(x), collapse = ' ', ...) {  
  if (!length(x)) return(character())
  
  x |>
    apply(MARGIN = 1L, FUN = \(i) {
      id <- !is.na(i)
      i <- i[id]
      if (!length(i)) return('') # for human reader
      nm <- names(i)
      ifelse(
        test = attr(x, which = 'mult', exact = TRUE)[id],
        yes = paste0(i, nm), 
        no = nm
      ) |>
        head(n = n) |>
        paste(collapse = collapse) # !length(i) compatible, actually
    }, simplify = TRUE)
  
}


#' @export
print.cmod <- \(x, ...) {
  x |>
    format.cmod(...) |>
    cat(sep = '\n')
}





# @title Allow Multiple?
# @param x \link[base]{numeric} \link[base]{vector}
# @param tol \link[base]{double} scalar, default value is `.Machine$double.eps`
# @param ... additional parameters, currently not in use
allow_multiple <- \(x, tol = .Machine$double.eps, ...) {
  
  if (identical(x, dms)) return(rep(TRUE, times = length(dms)))
  
  n <- length(x)
  if (n < 2L) stop()
  if (anyNA(x)) stop()
  
  nm <- names(x)
  if (!length(nm) || anyNA(nm) || !all(nzchar(nm))) stop()
  
  z <- logical(length = n)
  names(z) <- nm
  z[1L] <- TRUE # first unit always TRUE
  
  for (i in 2:n) {
    z[i] <- (x[i-1L] - 2*x[i] > tol)
  }
  
  az <- nm |>
    grepl(pattern = '^[a-z|A-Z]', x = _)
  if (any((!az) & z)) {
    stop('Unit start with non-alphabet AND allow-multiple')
  }
  #attr(z, which = 'az') <- az
  
  return(z)
  
}

