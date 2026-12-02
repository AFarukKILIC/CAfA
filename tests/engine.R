.libPaths(c(".library",.libPaths()))
for(f in list.files("R",pattern="[.]R$",full.names=TRUE)) source(f,encoding="UTF-8")
set.seed(119); n <- 300
X <- rnorm(n); W <- rnorm(n); C <- rnorm(n)
M <- .5*X+.3*X*W+.2*C+rnorm(n); M2 <- .3*X+.4*M+rnorm(n)
Y <- .3*X+.5*M+.2*M2+.25*M*W+rnorm(n,sd=.5+abs(X)/2)
d <- data.frame(X,W,C,M,M2,Y); d$X[1] <- NA
near <- function(a,b,tol=1e-8) isTRUE(all.equal(unname(a),unname(b),tolerance=tol))

# Descriptives use the analysis sample, and the joint X-by-M test matches
# the classical nested-model F test with OLS standard errors.
g <- model_graph(4L, "X", "Y", c("M", "M2"), cov = "C")
r <- run_path(d, g, boot = 100)
sample_data <- d[-1L, c("X", "M", "M2", "Y", "C")]
desc <- r$tables$descriptives
ref_cor <- cor.test(sample_data$X, sample_data$M)
ref_test <- anova(lm(Y ~ X + M + M2 + C, sample_data),
                  lm(Y ~ X * (M + M2) + C, sample_data))
joint <- r$tables$xmtest[nrow(r$tables$xmtest), ]
stopifnot(near(desc$stats$Mean, colMeans(sample_data)),
          near(desc$correlation, cor(sample_data)),
          near(desc$p["M", "X"], ref_cor$p.value),
          near(joint$F, ref_test$F[2L]), near(joint$p, ref_test[2L, "Pr(>F)"]),
          result_sections(r, "en")$descriptives$table[1L, "2"] == "")

# Coefficients, classical and HC3 standard errors equal an independent lm().
g <- model_graph(59L,"X","Y","M","W",cov="C")
r <- run_path(d,g,boot=1000); h <- run_path(d,g,boot=1000,se="hc3")
fit <- lm(Y~X+M+W+X:W+M:W+C,d); cf <- r$tables$coefficients; cy <- cf[cf$Outcome=="Y",]
order <- c("(Intercept)","X","M","W","X:W","M:W","C"); mine <- c("(Intercept)","X","M","W","X × W","M × W","C")
stopifnot(r$omitted==1L,r$n==n-1L,near(cy$b[match(mine,cy$Term)],coef(fit)[order]),near(cy$SE[match(mine,cy$Term)],coef(summary(fit))[order,"Std. Error"]))
Xm <- model.matrix(fit); bread <- solve(crossprod(Xm)); hc3 <- sqrt(diag(bread%*%crossprod(Xm*as.numeric(residuals(fit)/(1-hatvalues(fit))))%*%bread))
hy <- h$tables$coefficients; hy <- hy[hy$Outcome=="Y",]
stopifnot(near(hy$SE[match(mine,hy$Term)],hc3[order]),near(r$tables$models$R2[2],summary(fit)$r.squared),near(r$tables$models$F[2],summary(fit)$fstatistic[1]))
cat("PASS coefficients, OLS and HC3 standard errors match lm()\n")

# Conditional effects and the index follow from the coefficients.
a <- coef(lm(M~X+W+X:W+C,d)); b <- coef(fit); ef <- r$tables$effects; w <- mean(d$W[-1])+c(-1,0,1)*sd(d$W[-1])
ind <- ef[ef$type=="indirect",]
stopifnot(near(ind$w,w),near(ind$Est,(a["X"]+a["X:W"]*w)*(b["M"]+b["M:W"]*w)),near(ef$Est[ef$type=="direct"],b["X"]+b["X:W"]*w),
          all(ind$LLCI<ind$Est & ind$Est<ind$ULCI),"nonlinear_index" %in% r$notes,is.null(r$tables$index))
r7 <- run_path(d,model_graph(7L,"X","Y","M","W",cov="C"),boot=1000)
stopifnot(near(r7$tables$index$Est,a["X"]*0+a["X:W"]*coef(lm(Y~X+M+C,d))["M"]))
sl <- r$tables$slopes; V <- vcov(fit); s1 <- sl[sl$path=="M → Y",]
stopifnot(near(s1$SE,sqrt(V["M","M"]+2*w*V["M","M:W"]+w^2*V["M:W","M:W"])))
# Johnson-Neyman boundaries are exactly where p crosses alpha.
jn <- r$tables$jn; cut <- jn$W_to[jn$path=="M → Y"][1]
if(cut<max(d$W[-1])) {t <- (b["M"]+b["M:W"]*cut)/sqrt(V["M","M"]+2*cut*V["M","M:W"]+cut^2*V["M:W","M:W"]); stopifnot(near(abs(t),qt(.975,fit$df.residual),1e-6))}
cat("PASS conditional effects, index of moderated mediation, Johnson-Neyman\n")

linear <- johnson_neyman(1, 1, 1, 0, 1, 1, -2:2)
tangent <- johnson_neyman(0, 2, 0, 0, 1, 1, -2:2)
stopifnot(identical(linear$Significant, c(FALSE,TRUE)), linear$W_to[1L]==0,
          nrow(tangent)==2L, all(tangent$W_from < tangent$W_to),
          conditional_se(1,1,-1,1-.Machine$double.eps)==0)
leverage_data <- data.frame(X=c(rep(0,19),1),Y=seq_len(20))
leverage_graph <- model_graph(4L,"X","Y","M")
leverage_data$M <- d$M[seq_len(20)]
hc3_error <- tryCatch(ols_fit(list(y="Y",terms="X"),as.matrix(leverage_data),se="hc3"),
                      error=conditionMessage)
leverage_diag <- model_diagnostics(leverage_data,leverage_graph)
stopifnot(is.character(hc3_error), grepl("HC3",hc3_error,fixed=TRUE),
          all(is.finite(leverage_diag$summary$Cook_4n)), all(is.finite(leverage_diag$summary$Artik_3)))
cat("PASS exact leverage and Johnson-Neyman linear and repeated roots\n")

# Mediation: total = direct + indirect, standardisation, contrasts, reproducibility.
g6 <- model_graph(6L,"X","Y",c("M","M2")); r6 <- run_path(d,g6,boot=2000); e6 <- r6$tables$effects
tot <- coef(lm(Y~X,d[-1,]))["X"]
stopifnot(near(e6$Est[e6$type=="total"],tot),near(e6$Est[e6$type=="total"],e6$Est[e6$type=="direct"]+e6$Est[e6$type=="total_indirect"]),
          sum(e6$type=="indirect")==3L,sum(e6$type=="contrast")==3L,near(e6$Std[e6$type=="total"],tot*sd(d$X[-1])/sd(d$Y[-1])),
          identical(run_path(d,g6,boot=2000)$tables,r6$tables),!identical(run_path(d,g6,boot=2000,seed=7)$tables$effects$LLCI,e6$LLCI))
bc <- run_path(d,g6,boot=2000,ci="bc")$tables$effects
stopifnot(near(bc$Est,e6$Est),!near(bc$LLCI,e6$LLCI),all(bc$LLCI<bc$ULCI))
# Centering changes lower-order coefficients but neither the interaction nor conditional effects.
cc <- run_path(d,g,boot=1000,center=TRUE)$tables
stopifnot(near(cc$effects$Est,r$tables$effects$Est),near(cc$slopes$Est,r$tables$slopes$Est),near(cc$coefficients$b[cc$coefficients$Term=="M × W"],b["M:W"]))
pc <- run_path(d,g,boot=1000,probe="pct")$tables$effects
stopifnot(near(unique(pc$w[!is.na(pc$w)]),quantile(d$W[-1],c(.16,.5,.84))))
d$B <- as.numeric(d$W>0); rb <- run_path(d,model_graph(1L,"X","Y",w="B"),boot=500)
stopifnot(near(rb$tables$effects$w,c(0,1)),is.null(rb$tables$jn))
cat("PASS total/direct/indirect, contrasts, BC, centering, percentiles, dichotomous W\n")

# Compare the global fit of a restricted serial mediation to its lavaan model.
gfit <- g6
gfit$edges <- gfit$edges[-c(1L, 3L)]
rfit <- run_analysis(d, gfit, boot = 100, conf = 99, se = "hc3")
fm <- rfit$tables$fit
ref <- lavaan::sem("M ~ X\nM2 ~ M\nY ~ M + M2", data = d[-1L, ],
                   fixed.x = TRUE, auto.cov.y = FALSE)
measures <- setdiff(names(fm), "chisq_df")
stopifnot(fm$df == 2L, near(unlist(fm[measures]), as.numeric(lavaan::fitMeasures(ref, measures)), 1e-6),
          near(fm$chisq_df, fm$chisq / fm$df))
tr_fit <- result_sections(rfit, "tr")$fit$table
en_fit <- result_sections(rfit, "en")$fit$table
stopifnot(identical(names(tr_fit), c("\u03c7\u00b2", "sd", "p", "\u03c7\u00b2/sd", "CFI", "TLI", "SRMR", "RMSEA [%90 GA]")),
          identical(en_fit[["RMSEA [90% CI]"]], tr_fit[["RMSEA [%90 GA]"]]),
          "MODEL FIT (ML)" %in% format_result(rfit, "en"),
          r6$tables$fit$df == 0L, is.na(r6$tables$fit$chisq_df),
          result_sections(r6, "en")$fit$table[["RMSEA [90% CI]"]] == "\u2014",
          r7$tables$fit$df > 0L,
          identical(r$tables$fit$status, "endogenous_interaction"), is.null(result_sections(r, "en")$fit$table))
rfit_singular <- run_path(transform(d, Y = X + M + M2), gfit, boot = 100)
stopifnot(identical(rfit_singular$tables$fit$status, "unavailable"),
          all(is.finite(rfit_singular$tables$coefficients$b)))
cat("PASS observed path fit, localized fit tables, and saturated, moderated and singular models\n")

# Constant bootstrap outcomes must be redrawn before standardizing.
sparse <- data.frame(X=1:20,Y=c(rep(0,18),1,2),W=rep(c(0,1),10))
rs <- run_path(sparse,model_graph(1L,"X","Y",w="W"),boot=300,seed=42)
stopifnot(rs$bootstrap$redrawn>0L,all(is.finite(rs$tables$effects$StdULCI)))

# Summary decisions agree with the displayed confidence level and drawn interactions.
rf <- r
cf <- rf$tables$coefficients
ix <- which(cf$Outcome=="M" & cf$Term=="X \u00d7 W")
stopifnot(length(ix)==1L)
rf$tables$coefficients$p[ix] <- .075
rf$tables$slopes$p[1L] <- .075
f95 <- extract_findings_facts(rf)
rf$settings$conf <- 90
f90 <- extract_findings_facts(rf)
stopifnot(!f95$interactions[[1L]]$supported,f90$interactions[[1L]]$supported,
          !f95$slopes[[1L]]$supported,f90$slopes[[1L]]$supported,
          result_sections(rf)$coefficients$sig[ix])
cat("PASS finite bootstrap scaling and confidence-level decisions in summaries\n")

named_data <- d
names(named_data)[match(c("M","W"),names(named_data))] <- c("M {1}","W {2}")
named_result <- run_path(named_data,model_graph(59L,"X","Y","M {1}","W {2}"),boot=100)
for (language in c("tr","en")) {
  findings <- generate_summary_findings(named_result, language, polish=FALSE)
  if (language=="tr") {
    stopifnot(grepl("M {1}",findings$scientific[1L],fixed=TRUE),
              grepl("W {2}",findings$plain[1L],fixed=TRUE))
  }
  for (paragraphs in list(findings$scientific, findings$plain)) {
    stopifnot(any(grepl("M {1}", paragraphs, fixed=TRUE)),
              sum(grepl("W {2} =", paragraphs, fixed=TRUE))==3L)
  }
}
cat("PASS literal variable names and conditional indirect effects in both summary languages\n")

# Bootstrap intervals agree with lavaan's own bootstrap within Monte Carlo error.
if(requireNamespace("lavaan",quietly=TRUE)) {
  lv <- lavaan::sem("M~a*X\nY~b*M+X\nab:=a*b",d[-1,],se="bootstrap",bootstrap=1000,iseed=1)
  pe <- lavaan::parameterEstimates(lv,boot.ci.type="perc"); pe <- pe[pe$label=="ab",]
  me <- run_path(d,model_graph(4L,"X","Y","M"),boot=5000)$tables$effects; me <- me[me$type=="indirect",]
  stopifnot(near(me$Est,pe$est,1e-6),abs(me$LLCI-pe$ci.lower)<.02,abs(me$ULCI-pe$ci.upper)<.02)
  cat("PASS indirect effect and percentile interval agree with lavaan\n")
}
dg <- model_diagnostics(d,g)
stopifnot(nrow(dg$summary)==2L,dg$summary$Atlanan[1]==1L,near(coef(dg$fits$Y)[-1],b[c("X","M","W","X:W","M:W","C")]))
stopifnot(inherits(try(run_path(d,g,boot=50),silent=TRUE),"try-error"),inherits(try(run_path(transform(d,Y=as.numeric(Y>0)),g),silent=TRUE),"try-error"))
timing <- system.time(run_path(d,g,boot=5000))[["elapsed"]]
cat(sprintf("PASS diagnostics and validation; 5000 bootstraps in %.2f s\n",timing))
