neEffdecomp.neModel <- function (model, xRef, covLev, ...) 
{
  xFact <- is.factor(model$neModelFit$data[, attr(terms(model), "vartype")$Xexp[[1]]])
  if (xFact) xRefCheck <- levels(model$neModelFit$data[, attr(terms(model), "vartype")$Xexp[[1]]])
  if (missing(xRef)) {
    xRef <- if (xFact) xRefCheck[1:2] else c(0, 1)
  } else {
    if (xFact && !all(xRef %in% xRefCheck)) {
      warning(gettextf("Invalid reference levels! Default reference levels %s were used instead.", 
                       paste0("c(", paste(paste0("'", xRefCheck, "'"), collapse = ", "), ")")))
      xRef <- xRefCheck[1:2]
    }
  }
  calcContr <- function(x, formula, covDat) {
    if (xFact) x <- factor(x, levels = xRefCheck)
    dat1 <- if (nrow(covDat)) data.frame(1, x[1], x[2], covDat) else data.frame(1, x[1], x[2])
    names(dat1) <- all.vars(formula)
    oldVars <- grep("factor\\(", dimnames(attr(terms(formula), "factors"))[[1]], value = TRUE)
    if (length(oldVars)) {
      newVars <- names(which(sapply(all.vars(formula), grep, oldVars)==TRUE))
      tmp <- mgsub(oldVars, newVars, deparse(formula[[3]]), fixed = TRUE)
      formula[[3]] <- as.call(parse(text = tmp))[[1]]
    } #
    modmat1 <- model.matrix(formula, data = dat1)
    dat2 <- if (nrow(covDat)) data.frame(1, x[3], x[4], covDat) else data.frame(1, x[3], x[4])
    names(dat2) <- all.vars(formula)
    modmat2 <- model.matrix(formula, data = dat2)
    return(t(modmat1 - modmat2))
  }
  list <- list(xRef[c(2, 1, 1, 1)],
               xRef[c(2, 2, 1, 2)],
               xRef[c(1, 2, 1, 1)],
               xRef[c(2, 2, 2, 1)],
               xRef[c(2, 2, 1, 1)])
  form <- stats::formula(model$neModelFit)
  vartype <- attr(terms(model), "vartype")
  if (is.na(vartype$Y)) vartype$Y <- as.character(form[[2]])
  cov <- all.vars(form)[!all.vars(form) %in% unlist(vartype[c("Y", "Xexp")])]
  cov <- if(!length(cov)) NULL else cov
  varterms <- dimnames(attr(terms(form), "factors"))[[1]][-1]
  covTerms <- if(!is.null(cov)) varterms[sapply(cov, grep, varterms)] else NULL
  if (identical(cov, covTerms)) {
    dat <- quote(model$neModelFit$data)
  } 
  else {
    modframe <- model.frame(model$neModelFit, data = model$neModelFit$data)
    dat <- quote(modframe)
  }
  if (!missing(covLev) & !length(cov)) warning("As the natural effect model does not encode covariate effects, specified covariate levels are not taken into account.")
  tmp <- attr(terms(form), "factors")[covTerms, which(attr(terms(form), "order") > 1), drop = FALSE]
  covModifier <- if (!is.null(tmp)) cov[unlist(sapply(cov, grep, names(which(rowSums(as.matrix(tmp)) > 0))))] else NULL
  covClass <- sapply(eval(dat)[, covTerms, drop = FALSE], class)
  if (missing(covLev)) {
    covLev <- rep(NA, length(cov))
    names(covLev) <- cov
  }
  if (is.null(names(covLev)) & !is.null(cov)) {
    warning("Please provide names for the covariates! The specified covariate levels were discarded and default levels were used instead.")
  } 
  else {
    if (!all(names(covLev) %in% cov)) warning("For some covariate levels, the corresponding covariate name was either not provided or invalid. These levels were discarded and default levels were used instead.")
  }
  covLev <- covLev[cov]
  covMat <- cbind(covLev, cov, covClass, covTerms)
  covList <- split(covMat, 1:nrow(covMat))
  lapply(covList, function(x) {
    switch(x[3],
           "factor" = {if (all(!is.na(x[1]), !x[1] %in% levels(eval(dat)[, x[4]])))  
             warning(gettextf("Invalid covariate levels for %s! Default levels for this covariate were used instead.", x[2]))},
           "numeric" = {if (all(!is.na(x[1]), is.na(suppressWarnings(as.numeric(x[1])))))
             warning(gettextf("Invalid covariate levels for %s! Default levels for this covariate were used instead.", x[2]))},
           "integer" = {if (all(!is.na(x[1]), is.na(suppressWarnings(as.numeric(x[1])))))
             warning(gettextf("Invalid covariate levels for %s! Default levels for this covariate were used instead.", x[2]))})
  })
  covDat <- as.data.frame(lapply(covList, function(x) {
    switch(x[3],
           "factor" = {factor(if (all(!is.na(x[1]), x[1] %in% levels(eval(dat)[, x[4]]))) x[1] else levels(eval(dat)[, x[4]])[1], 
                              levels = levels(eval(dat)[, x[4]]))},
           "numeric" = {if (all(!is.na(x[1]), !is.na(as.numeric(x[1])))) as.numeric(x[1]) else 0},
           "integer" = {if (all(!is.na(x[1]), !is.na(as.numeric(x[1])))) as.numeric(x[1]) else 0})
  }))
  if (nrow(covDat)) {
    covLev <- as.matrix(covDat)
    colnames(covLev) <- cov
  }
  else {
    covLev <- NULL
  }
  K2 <- t(data.frame(lapply(list, calcContr, form, covDat)))
  K2 <- unique(K2)
  colnames(K2) <- names(coef(model)) #
  rownames <- if (nrow(K2) == 3) {
    c("natural direct effect", "natural indirect effect", "total effect")
  } else {
    c("pure direct effect", "total direct effect", "pure indirect effect", "total indirect effect", "total effect")
  }
  K <- matrix(0, nrow = nrow(K2), ncol = length(coef(model)), dimnames = list(rownames, names(coef(model))))
  K[, colnames(K2)] <- K2
  colnames(K) <- NULL
  effdecomp <- neLht(model, linfct = K)
  class(effdecomp) <- c("neEffdecomp", class(effdecomp))
  attributes(effdecomp) <- c(attributes(effdecomp), list(xRef = xRef, covLev = covLev, covModifier = covModifier))
  return(effdecomp)
}