\name{CAfA}
\alias{CAfA}
\alias{run_app}
\alias{read_data}
\alias{run_analysis}
\alias{run_path}
\alias{run_latent}
\alias{model_graph}
\alias{model_diagnostics}
\alias{print.cafa_result}
\title{Mediation, moderation and conditional process analysis from a drawn model}
\description{Launch the Turkish or English Shiny interface, import data, or run the built-in engines directly. Observed-variable models use ordinary least squares equations with a bootstrap; latent-variable models are estimated jointly with their measurement model in lavaan. No external macro is required.}
\usage{
run_app(launch.browser = NULL, desktop = FALSE)
read_data(path, type = tools::file_ext(path), sep = ",", dec = ".",
          sheet = 1, encoding = "UTF-8")
model_graph(model, x, y, m = character(), w = NULL, cov = character())
run_analysis(data, graph, latent = FALSE, measurement = "", boot = 5000L,
             conf = 95, seed = 2026L, se = "ols", center = FALSE,
             probe = "sd", ci = "perc", cores = NULL, estimator = "ML")
run_path(data, graph, boot = 5000L, conf = 95, seed = 2026L,
         se = c("ols", "hc3"), center = FALSE, probe = c("sd", "pct"),
         ci = c("perc", "bc"))
run_latent(data, graph, measurement, boot = 5000L, conf = 95, seed = 2026L,
           ci = c("perc", "bc"), cores = NULL,
           estimator = c("ML", "WLSMV", "ULSMV", "MLR"))
model_diagnostics(data, graph, center = FALSE)
\method{print}{cafa_result}(x, ...)
}
\arguments{
\item{launch.browser}{NULL returns a Shiny app object, following the FAfA/RStudio workflow. TRUE or a function explicitly runs the web app; FALSE runs without opening a window.}
\item{desktop}{Open an Electron application window. Run scripts/setup-desktop.ps1 once in the source project.}
\item{path}{Input data file path.}
\item{type}{csv, txt, xls, xlsx or sav.}
\item{sep, dec, encoding}{Delimited text import settings.}
\item{sheet}{Excel sheet name or position.}
\item{model}{Starting template: 1, 4, 6, 7, 8, 14, 15, 58 or 59.}
\item{x}{In \code{model_graph}, the single predictor name. In \code{print}, a result returned by an analysis function.}
\item{y}{Continuous outcome name.}
\item{m}{Mediator names, in causal order for the serial template 6.}
\item{w}{Moderator name for templates with a moderated path.}
\item{cov}{Covariate names; they enter every equation.}
\item{data}{Data frame. Rows with missing values on the model variables are omitted.}
\item{graph}{Version 1 CAfA graph with nodes, edges, moderations and optional covariances, as drawn in the app, saved as JSON or created by \code{model_graph}. Acyclic graphs support one to five X variables, one to five Y variables, up to ten mediators and at most one W. Drawn X--X covariances and Y--Y residual covariances in latent models are estimated freely. Undrawn pairs within those roles are fixed to zero.}
\item{latent}{Estimate a full latent model instead of an observed-variable model.}
\item{measurement}{One construct per line with at least three distinct indicators per construct, e.g. \code{X =~ X1 + X2 + X3}.}
\item{boot}{Bootstrap resamples, from 100 to 100000.}
\item{conf}{Confidence percentage, from 80 to 99.9.}
\item{seed}{Nonnegative integer random seed.}
\item{se}{"ols" for classical or "hc3" for heteroscedasticity-consistent standard errors of regression coefficients.}
\item{center}{Mean center the variables that form interactions in the observed path analysis or its diagnostics.}
\item{probe}{Moderator values for conditional effects: "sd" for the mean and plus/minus one standard deviation, "pct" for the 16th, 50th and 84th percentiles. A dichotomous moderator is probed at its two values.}
\item{ci}{"perc" for percentile or "bc" for bias-corrected bootstrap intervals.}
\item{cores}{Cores used by the latent bootstrap; NULL chooses automatically.}
\item{estimator}{Latent models only. "ML" and "MLR" treat indicators as continuous. "MLR" reports Huber--White standard errors and the Yuan--Bentler scaled chi-square, with the CFI, TLI and RMSEA derived from the scaled statistic. Bootstrap intervals and bootstrap standard errors for effects use the same ML point estimates. "WLSMV" and "ULSMV" declare all construct indicators ordered (integers with at most ten categories) and report the mean-and-variance adjusted chi-square with the CFI, TLI and RMSEA derived from it, as Mplus does. Their bootstrap intervals use DWLS or ULS for the same point estimates. Fits use \code{mimic = "Mplus"}.}
\item{...}{Unused.}
}
\value{Analysis functions return a \code{cafa_result}: a list with \code{tables} (model summary, coefficients, total, direct, indirect and conditional effects, index of moderated mediation, Johnson-Neyman regions, and for latent models loadings and fit), labels for the path diagram, settings and bootstrap bookkeeping. \code{model_diagnostics} returns a summary, fitted equations and the specification. \code{read_data} returns a data frame and \code{model_graph} a graph.}
\details{Observed-variable models: each endogenous variable is regressed on its parents, the covariates and, for moderated paths, the moderator and the product term. Indirect effects are products of path coefficients along every route from X to Y; their intervals come from a nonparametric bootstrap of cases. For observed-variable Model 4, \code{tables$xmtest} tests X-by-M terms in an auxiliary outcome regression using the selected standard-error method. With parallel mediators it also reports a joint test. This is analogous to the PROCESS \code{xmtest} check for X-by-M interaction (\url{https://afhayes.com/faq.html}).

\code{tables$descriptives} uses the model's complete cases and contains means, standard deviations, adjusted sample skewness and excess kurtosis, and Pearson correlations with two-sided p values. For latent models these summaries describe unweighted item means, with Cronbach's alpha calculated from raw item covariances.

Latent interactions use matched double-mean-centered product indicators with marker scaling; conditional effects are probed at the mean and one standard deviation either side of the latent moderator. Design assumptions such as independence and lack of unmeasured confounding cannot be established by the diagnostics.}
\examples{
set.seed(1)
d <- data.frame(X = rnorm(200), W = rnorm(200))
d$M <- .5 * d$X + .3 * d$X * d$W + rnorm(200)
d$Y <- .3 * d$X + .5 * d$M + rnorm(200)
run_analysis(d, model_graph(7, "X", "Y", "M", "W"), boot = 1000)
}
