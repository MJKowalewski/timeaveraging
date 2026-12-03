#' Fit theoretical distribution and assess the temporal incompleteness of multiple sample
#'
#' Fit theoretical distributions and assess temporal incompleteness for
#' multiple samples of dated specimens.
#'
#' @details This wrapper function calls the function \code{\link{tamodels}}
#' to evaluate multiple samples (multiple age distributions of dated specimens)
#' in terms of their fit to theoretical distributions and their temporal incompleteness.
#'
#' @param x A list of vectors of numerical ages of dated specimens.
#' Note: if negative ages are included, the constant (-min(x) + 1) is added
#' to all age values with a warning
#'
#' @param times A numerical value (number of iterations to be
#' used in Monte Carlo models)
#'
#' @param t A numerical value defining bin width in years
#'
#' @param uniform logical (default=FALSE) determines whether uniform
#' distribution should be included in likelihood assessment
#'
#' @return A list with five items:
#'   \item{AIC}{a data frame with AIC values for each sample}
#'   \item{BIC}{a data frame with BIC values for each sample}
#'   \item{AICbest}{best models selected based on AIC}
#'   \item{BICbest}{best models selected based on BIC}
#'   \item{AICcbest}{best models selected based on AICc}
#'   \item{AICc.weights}{AICc weights}
#'   \item{completeness}{observed completeness of each sample at a given time bin  \emph{t}}
#'   \item{model.param}{fitted parameters for all models for each sample}
#'   \item{model.predict}{a list of matrices with each matrix reporting
#'   predicted values for a given sample}
#'   \item{best.predict}{a list of vectors with each vector reporting
#'   predicted values for the best (AIC-selected) model for a given sample}
#'   \item{monte.carlo.all}{a data frame with Monte Carlo estimates
#'   of the one-tailed significance of observed
#'   incompleteness (\emph{p}), relative to model
#'   predictions(\emph{predicted}), incompleteness predicted by
#'   each model (\emph{predicted}), including
#'   the lower (\emph{Ci.lower}) and upper (\emph{CI.upper}) 95\% confidence
#'   intervals, the observed completeness (\emph{observed}),
#'   and \emph{AIC} and \emph{BIC} and \emph{AICc} selected best models}
#'   \item{monte.carlo}{a data frame with estimates limited to the best
#'   model AIC-selected model}
#'   \item{iterations}{number of iterations in Monte Carlo models}
#'   \item{time.bin}{the time bin (\emph{t})}
#'
#' @examples
#'
#' out1 <- postdist(age=florida$post$cal.BP, prob=florida$post$probability,
#' id=florida$post$UniqueID, size=10000)
#'
#' out2 <- postdist(age=bahamas$post$Age, prob=bahamas$post$Probability,
#' id=bahamas$post$Specimen, size=10000)
#'
#' samples <- list(florida=apply(out1, 1, median), bahamas=apply(out2, 1, median))
#'
#' results <- tamodelgroups(samples)
#'
#' @importFrom stats quantile runif rexp rweibull rnorm AIC BIC
#' @importFrom MASS fitdistr
#'
#' @export

tamodelgroups <- function(x, times=1000, t=100, uniform=FALSE) {
  out <- lapply(x, tamodels, times=times, t=t, uniform=uniform)
  sam.est <- sapply(out, `[[`, 'completeness')
  num.obs <- sapply(out, `[[`, 'n')
  models <- do.call(rbind, lapply(out, `[[`, 'models'))
  model.param <- do.call(rbind, lapply(out, function(x) unlist(x[['model.param']])))
  model.predict <- simplify2array(lapply(out, function(el) as.matrix(el[['predicted']])))
  best.predict <- lapply(model.predict,
                         function(m) m[,grep("*", colnames(m), fixed = TRUE)])
  models.AIC <- data.frame(samples=names(out),
                      models[grep('AIC', rownames(models)),],
                      row.names=NULL)
  n.models <- ncol(models.AIC) - 1
  models.BIC <- data.frame(samples=names(out),
                         models[grep('BIC', rownames(models)),],
                         row.names=NULL)
  models.AICc <- data.frame(samples=names(out),
                           models[grep('aicc', rownames(models)),],
                           row.names=NULL)
  AICc.weights <- data.frame(samples=names(out),
                            models[grep('weights', rownames(models)),],
                            row.names=NULL)
  extract.best <- lapply(out, '[[', 'best')
  best.AIC <- sapply(extract.best, function(x) x[rownames(x) == 'AIC',])
  best.BIC <- sapply(extract.best, function(x) x[rownames(x) == 'BIC',])
  best.AICc <- sapply(extract.best, function(x) x[rownames(x) == 'aicc',])
  best.weight <- sapply(extract.best, function(x) x[rownames(x) == 'weights',])
  mc.out <- do.call(rbind, lapply(out, `[[`, 'monte.carlo'))
  mc.estimates <- data.frame(sample = rep(names(out), each=n.models),
                             model = rep(colnames(models.AIC)[-1], length(names(out))),
                             mc.out,
                             BICn=rep(best.BIC, each=n.models),
                             AICn=rep(best.AIC, each=n.models),
                             AICcn=rep(best.AICc, each=n.models),
                             row.names=NULL)
  mc.estimates$AIC <- as.numeric(mc.estimates$model == mc.estimates$AICn)
  mc.estimates$BIC <- as.numeric(mc.estimates$model == mc.estimates$BICn)
  mc.estimates$AICc <- as.numeric(mc.estimates$model == mc.estimates$AICcn)
  mc.all <- mc.estimates[ , !(colnames(mc.estimates) %in% c('AICn', 'BICn', 'AICcn'))]
  mc.final <- cbind(mc.all[which(mc.all$AICc == 1), ], n=num.obs)
  return(list(AIC = models.AIC,
              BIC = models.BIC,
              AICc = models.AICc,
              AICbest = best.AIC,
              BICbest = best.BIC,
              AICcbest = best.AICc,
              AICc.weights = AICc.weights,
              completeness=sam.est,
              model.param = model.param,
              model.predict = model.predict,
              best.predict = best.predict,
              monte.carlo.all=mc.all,
              monte.carlo = mc.final,
              iterations = out[[1]]$iterations,
              time.bin = out[[1]]$time.bin))
}
