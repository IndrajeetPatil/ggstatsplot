# ggcoefstats

------------------------------------------------------------------------

Lifecycle:
[![lifecycle](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html)

The function `ggcoefstats` generates **dot-and-whisker plots** for
regression models (or for data frames containing estimates). For model
objects, the tidy data frames are prepared using
[`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html).
Additionally, if available, the model summary indices are also extracted
from
[`performance::model_performance()`](https://easystats.github.io/performance/reference/model_performance.html).

Unlike other [ggstatsplot](https://www.indrapatil.com/ggstatsplot/)
functions,
[`ggcoefstats()`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)
does not have a `type` argument or a `grouped_` variant. Instead, it has
model-specific controls such as `effectsize.type` (for ANOVA-type
models), `meta.analytic.effect` and `meta.type` (for meta-analysis),
`sort` (to order the terms by their estimates), and `only.significant`
(to label only significant terms).

In this vignette, we will see examples of how to use this function. We
will try to cover as many classes of objects as possible. Unfortunately,
there is no single dataset that will be helpful for carrying out all
types of regression analyses and, therefore, we will use various
datasets to explore data-specific hypotheses using regression models.

## General structure of the plots

Although the statistical models displayed in the plot may differ based
on the class of models being investigated, there are a few aspects of
the plot that will be invariant across models:

- The dot-whisker plot contains a dot representing the **estimate** and
  their **confidence intervals** (`95%` is the default). The estimate
  can either be effect sizes (for tests that depend on the
  `F`-statistic) or regression coefficients (for tests with `t`-,
  $`\chi^{2}`$-, and `z`-statistic), etc. The confidence intervals can
  sometimes be asymmetric if bootstrapping was used.

- The label attached to each dot will provide more details from the
  statistical test carried out and it will typically contain estimate,
  statistic, and *p*-value.

- The caption will contain diagnostic information, if available, about
  models that can be useful for model selection: The smaller the
  Akaike’s Information Criterion (**AIC**) and the Bayesian Information
  Criterion (**BIC**) values, the “better” the model is.

- The output of this function will be a
  [ggplot2](https://ggplot2.tidyverse.org) object and, thus, it can be
  further modified (e.g., change themes, etc.) with
  [ggplot2](https://ggplot2.tidyverse.org) functions.

## Supported models

Most of the regression models that are supported in the underlying
packages are also supported by
[`ggcoefstats()`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md).

\
`insight``::`[`supported_models`](https://easystats.github.io/insight/reference/is_model_supported.html)`(``)`\
`#>   [1] "aareg"                   "afex_aov"               `\
`#>   [3] "AGGTEobj"                "AKP"                    `\
`#>   [5] "Anova.mlm"               "anova.rms"              `\
`#>   [7] "aov"                     "aovlist"                `\
`#>   [9] "Arima"                   "asym"                   `\
`#>  [11] "averaging"               "bamlss"                 `\
`#>  [13] "bamlss.frame"            "bartisan_fit"           `\
`#>  [15] "bayesQR"                 "bayesx"                 `\
`#>  [17] "BBmm"                    "BBreg"                  `\
`#>  [19] "bcplm"                   "betamfx"                `\
`#>  [21] "betaor"                  "betareg"                `\
`#>  [23] "BFBayesFactor"           "bfsl"                   `\
`#>  [25] "BGGM"                    "bife"                   `\
`#>  [27] "bifeAPEs"                "bigglm"                 `\
`#>  [29] "biglm"                   "blavaan"                `\
`#>  [31] "blrm"                    "bracl"                  `\
`#>  [33] "brglm"                   "brmsfit"                `\
`#>  [35] "brmultinom"              "btergm"                 `\
`#>  [37] "censReg"                 "cgam"                   `\
`#>  [39] "cgamm"                   "cglm"                   `\
`#>  [41] "clm"                     "clm2"                   `\
`#>  [43] "clmm"                    "clmm2"                  `\
`#>  [45] "clogit"                  "coeftest"               `\
`#>  [47] "complmrob"               "confusionMatrix"        `\
`#>  [49] "coxme"                   "coxph"                  `\
`#>  [51] "coxph_weightit"          "coxph.penal"            `\
`#>  [53] "coxr"                    "cpglm"                  `\
`#>  [55] "cpglmm"                  "crch"                   `\
`#>  [57] "crq"                     "crqs"                   `\
`#>  [59] "crr"                     "dep.effect"             `\
`#>  [61] "DirichletRegModel"       "draws"                  `\
`#>  [63] "drc"                     "earth"                  `\
`#>  [65] "eglm"                    "elm"                    `\
`#>  [67] "emmGrid"                 "epi.2by2"               `\
`#>  [69] "ergm"                    "estimate_contrasts"     `\
`#>  [71] "estimate_means"          "estimate_slopes"        `\
`#>  [73] "externVar"               "externX"                `\
`#>  [75] "fastglm"                 "fastglm_hurdle"         `\
`#>  [77] "fastglm_multinom"        "fastglm_nb"             `\
`#>  [79] "fastglm_ordinal"         "fastglm_ordinal_partial"`\
`#>  [81] "fastglm_ordinal_stream"  "fastglm_stream"         `\
`#>  [83] "fastglm_truncated"       "fastglm_twopart"        `\
`#>  [85] "fastglm_zi"              "fastglmFit"             `\
`#>  [87] "fdm"                     "feglm"                  `\
`#>  [89] "feis"                    "felm"                   `\
`#>  [91] "fitdistr"                "fixest"                 `\
`#>  [93] "flac"                    "flexsurvreg"            `\
`#>  [95] "flic"                    "gam"                    `\
`#>  [97] "Gam"                     "gamlss"                 `\
`#>  [99] "gamm"                    "gamm4"                  `\
`#> [101] "garch"                   "gbm"                    `\
`#> [103] "gee"                     "geeglm"                 `\
`#> [105] "ggcomparisons"           "glht"                   `\
`#> [107] "glimML"                  "glm"                    `\
`#> [109] "Glm"                     "glm_weightit"           `\
`#> [111] "glmerMod"                "glmgee"                 `\
`#> [113] "glmm"                    "glmmadmb"               `\
`#> [115] "glmmPQL"                 "glmmTMB"                `\
`#> [117] "glmrob"                  "glmRob"                 `\
`#> [119] "glmx"                    "gls"                    `\
`#> [121] "gmnl"                    "H2OModel"               `\
`#> [123] "hglm"                    "HLfit"                  `\
`#> [125] "htest"                   "hurdle"                 `\
`#> [127] "inla"                    "iv_robust"              `\
`#> [129] "ivFixed"                 "ivprobit"               `\
`#> [131] "ivreg"                   "joint"                  `\
`#> [133] "lavaan"                  "lcmm"                   `\
`#> [135] "lm"                      "lm_robust"              `\
`#> [137] "lme"                     "lmerMod"                `\
`#> [139] "lmerModLmerTest"         "lmodel2"                `\
`#> [141] "lmrob"                   "lmRob"                  `\
`#> [143] "logistf"                 "logitmfx"               `\
`#> [145] "logitor"                 "logitr"                 `\
`#> [147] "LORgee"                  "lqm"                    `\
`#> [149] "lqmm"                    "lrm"                    `\
`#> [151] "manova"                  "MANOVA"                 `\
`#> [153] "marginaleffects"         "marginaleffects.summary"`\
`#> [155] "margins"                 "maxLik"                 `\
`#> [157] "mblogit"                 "mclogit"                `\
`#> [159] "mcmc"                    "mcmc.list"              `\
`#> [161] "MCMCglmm"                "mcp1"                   `\
`#> [163] "mcp12"                   "mcp2"                   `\
`#> [165] "mdl_ts"                  "med1way"                `\
`#> [167] "mediate"                 "merMod"                 `\
`#> [169] "merModList"              "meta_bma"               `\
`#> [171] "meta_fixed"              "meta_random"            `\
`#> [173] "metaplus"                "mhurdle"                `\
`#> [175] "mipo"                    "mira"                   `\
`#> [177] "mixed"                   "MixMod"                 `\
`#> [179] "mixor"                   "mjoint"                 `\
`#> [181] "mle"                     "mle2"                   `\
`#> [183] "mlm"                     "mlogit"                 `\
`#> [185] "mmclogit"                "mmlogit"                `\
`#> [187] "mmrm"                    "mmrm_fit"               `\
`#> [189] "mmrm_tmb"                "model_fit"              `\
`#> [191] "MP"                      "multinom"               `\
`#> [193] "multinom_weightit"       "mvord"                  `\
`#> [195] "negbinirr"               "negbinmfx"              `\
`#> [197] "nestedLogit"             "nlme"                   `\
`#> [199] "nlrob"                   "nls"                    `\
`#> [201] "ols"                     "onesampb"               `\
`#> [203] "oohbchoice"              "ordinal_weightit"       `\
`#> [205] "orm"                     "pgmm"                   `\
`#> [207] "phyloglm"                "phylolm"                `\
`#> [209] "plm"                     "PMCMR"                  `\
`#> [211] "poissonirr"              "poissonmfx"             `\
`#> [213] "polr"                    "probitmfx"              `\
`#> [215] "psm"                     "Rchoice"                `\
`#> [217] "ridgelm"                 "riskRegression"         `\
`#> [219] "rjags"                   "rlm"                    `\
`#> [221] "rlmerMod"                "RM"                     `\
`#> [223] "rma"                     "rma.uni"                `\
`#> [225] "rms"                     "robmixglm"              `\
`#> [227] "robtab"                  "rq"                     `\
`#> [229] "rqs"                     "rqss"                   `\
`#> [231] "rvar"                    "SaemixObject"           `\
`#> [233] "Sarlm"                   "scam"                   `\
`#> [235] "sdmTMB"                  "selection"              `\
`#> [237] "sem"                     "SemiParBIV"             `\
`#> [239] "semLm"                   "semLme"                 `\
`#> [241] "seqanova.svyglm"         "serp"                   `\
`#> [243] "slm"                     "speedglm"               `\
`#> [245] "speedlm"                 "stanfit"                `\
`#> [247] "stanmvreg"               "stanreg"                `\
`#> [249] "summary.lm"              "survfit"                `\
`#> [251] "survreg"                 "svy_vglm"               `\
`#> [253] "svy2lme"                 "svychisq"               `\
`#> [255] "svycoxph"                "svyglm"                 `\
`#> [257] "svyolr"                  "svysurvreg"             `\
`#> [259] "systemfit"               "t1way"                  `\
`#> [261] "tobit"                   "trimcibt"               `\
`#> [263] "truncreg"                "ulam"                   `\
`#> [265] "unmarkedFit"             "vgam"                   `\
`#> [267] "vglm"                    "wbgee"                  `\
`#> [269] "wblm"                    "wbm"                    `\
`#> [271] "wmcpAKP"                 "yuen"                   `\
`#> [273] "yuend"                   "zcpglm"                 `\
`#> [275] "zeroinfl"                "zerotrunc"`

## Examples of supported models

The following examples are organized by statistics type.

There used to be a much longer vignette with examples of a wide
collection of regression models, but for the sake of maintainability, I
have removed it. The old version can be found
[here](https://github.com/IndrajeetPatil/ggstatsplot/blob/423d06e9d71db8c7bdd2b7c008bcc68c6bc6adb5/old/ggcoefstats_old.Rmd).

### *t*-statistic

linear model (`lm`) and linear mixed-effects model (`lmer`/`lmerMod`)

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`lme4`](https://github.com/lme4/lme4/)`)`\
\
`# lm model`\
`mod1`` ``<-`` ``stats``::`[`lm`](https://rdrr.io/r/stats/lm.html)`(``formula ``=`` ``Reaction`` ``~`` ``Days``, data ``=`` ``sleepstudy``)`\
\
`# merMod model`\
`mod2`` ``<-`` ``lme4``::`[`lmer`](https://rdrr.io/pkg/lme4/man/lmer.html)`(``Reaction`` ``~`` ``Days`` ``+`` ``(``Days`` ``|`` ``Subject``)``, ``sleepstudy``)`\
\
`# combining the two different plots`\
[`combine_plots`](https://www.indrapatil.com/ggstatsplot/reference/combine_plots.md)`(`\
`  plotlist ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod1``)`` ``+`\
`      ``ggplot2``::`[`labs`](https://ggplot2.tidyverse.org/reference/labs.html)`(``x ``=`` `[`parse`](https://rdrr.io/r/base/parse.html)`(``text ``=`` ``"'regression coefficient' ~italic(beta)"``)``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod2``)`` ``+`\
`      ``ggplot2``::`[`labs`](https://ggplot2.tidyverse.org/reference/labs.html)`(``x ``=`` `[`parse`](https://rdrr.io/r/base/parse.html)`(``text ``=`` ``"'regression coefficient' ~italic(beta)"``)``)`\
`  ``)``,`\
`  plotgrid.args ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``nrow ``=`` ``2L``)``,`\
`  annotation.args ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``title ``=`` ``"Relationship between reaction time and sleep deprivation"``)`\
`)`

![](ggcoefstats_files/figure-html/lmer1-1.png)

Note that, for mixed-effects models, the random effects variance
components (e.g., `SD (Intercept)`) are also shown, but without
statistical details or confidence intervals, because these are not
computed by
[`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
by default. For more details about these terms, you can use
[`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
directly.

### *z*-statistic

Aalen’s additive regression model for censored data (`aareg`)

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`survival`](https://github.com/therneau/survival)`)`\
\
`# model`\
`afit`` ``<-`` ``survival``::`[`aareg`](https://rdrr.io/pkg/survival/man/aareg.html)`(`\
`  formula ``=`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``time``, ``status``)`` ``~`` ``age`` ``+`` ``sex`` ``+`` ``ph.ecog``,`\
`  data ``=`` ``lung``,`\
`  dfbeta ``=`` ``TRUE`\
`)`\
\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`  x ``=`` ``afit``,`\
`  title ``=`` ``"Aalen's additive regression model"``,`\
`  subtitle ``=`` ``"(for censored data)"``,`\
`  digits ``=`` ``3`\
`)`

![](ggcoefstats_files/figure-html/aareg-1.png)

### $`\chi^2`$-statistic

Cox proportional hazards regression model (`coxph`)

\
`# create the simplest-test data set`\
`test1`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`  time ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``4``, ``3``, ``1``, ``1``, ``2``, ``2``, ``3``)``,`\
`  status ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``1``, ``1``, ``0``, ``1``, ``1``, ``0``)``,`\
`  x ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``2``, ``1``, ``1``, ``1``, ``0``, ``0``)``,`\
`  sex ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``0``, ``0``, ``0``, ``1``, ``1``, ``1``)`\
`)`\
\
`# fit a stratified model`\
`mod_coxph`` ``<-`\
`  ``survival``::`[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`\
`    formula ``=`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``time``, ``status``)`` ``~`` ``x`` ``+`` `[`strata`](https://rdrr.io/pkg/survival/man/strata.html)`(``sex``)``,`\
`    data ``=`` ``test1`\
`  ``)`\
\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`  x ``=`` ``mod_coxph``,`\
`  title ``=`` ``"Cox proportional hazards regression model"`\
`)`

![](ggcoefstats_files/figure-html/coxph-1.png)

Another example with `frailty` term.

\
`# model`\
`mod_coxph`` ``<-`` ``survival``::`[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`\
`  formula ``=`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``time``, ``status``)`` ``~`` ``age`` ``+`` ``sex`` ``+`` `[`frailty`](https://rdrr.io/pkg/survival/man/frailty.html)`(``inst``)``,`\
`  data ``=`` ``lung`\
`)`\
\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`  x ``=`` ``mod_coxph``,`\
`  title ``=`` ``"Proportional Hazards Regression Model\nwith Frailty penalty function"`\
`)`

![](ggcoefstats_files/figure-html/coxph.penal-1.png)

### *F*-statistic

omnibus ANOVA (`aov`)

\
`mod_aov`` ``<-`` ``stats``::`[`aov`](https://rdrr.io/r/stats/aov.html)`(``formula ``=`` ``rating`` ``~`` ``mpaa`` ``*`` ``genre``, data ``=`` ``movies_long``)`\
\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`  x ``=`` ``mod_aov``,`\
`  effectsize.type ``=`` ``"eta"``, ``# changing the effect size estimate being displayed`\
`  point.args ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``color ``=`` ``"red"``, size ``=`` ``4``, shape ``=`` ``15``)``, ``# changing the point geom`\
`  palette ``=`` ``"dutchmasters::milkmaid"``, ``# color palette for labels`\
`  title ``=`` ``"omnibus ANOVA"``, ``# title for the plot`\
`  exclude.intercept ``=`` ``TRUE`\
`)`` ``+`\
`  ``# further modification with the ggplot2 commands`\
`  ``ggplot2``::`[`scale_y_discrete`](https://ggplot2.tidyverse.org/reference/scale_discrete.html)`(`\
`    labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``mpaa ``=`` ``"MPAA"``, genre ``=`` ``"Genre"``` , `mpaa:genre`  ```=`` ``"Interaction term"``)`\
`  ``)`` ``+`\
`  ``ggplot2``::`[`labs`](https://ggplot2.tidyverse.org/reference/labs.html)`(``x ``=`` ``"effect size estimate (partial eta-squared)"``, y ``=`` ``NULL``)`

![](ggcoefstats_files/figure-html/aov1-1.png)

Note that we can also use this function for model selection. You can try
out different models with the code below and see how the AIC and BIC
values change.

\
[`combine_plots`](https://www.indrapatil.com/ggstatsplot/reference/combine_plots.md)`(`\
`  plotlist ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    ``# model 1`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`      x ``=`` ``stats``::`[`aov`](https://rdrr.io/r/stats/aov.html)`(``formula ``=`` ``rating`` ``~`` ``mpaa``, data ``=`` ``movies_long``)``,`\
`      title ``=`` ``"1. Only MPAA ratings"`\
`    ``)``,`\
`    ``# model 2`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`      x ``=`` ``stats``::`[`aov`](https://rdrr.io/r/stats/aov.html)`(``formula ``=`` ``rating`` ``~`` ``genre``, data ``=`` ``movies_long``)``,`\
`      title ``=`` ``"2. Only genre"`\
`    ``)``,`\
`    ``# model 3`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`      x ``=`` ``stats``::`[`aov`](https://rdrr.io/r/stats/aov.html)`(``formula ``=`` ``rating`` ``~`` ``mpaa`` ``+`` ``genre``, data ``=`` ``movies_long``)``,`\
`      title ``=`` ``"3. Additive effect of MPAA and genre"`\
`    ``)``,`\
`    ``# model 4`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`      x ``=`` ``stats``::`[`aov`](https://rdrr.io/r/stats/aov.html)`(``formula ``=`` ``rating`` ``~`` ``mpaa`` ``*`` ``genre``, data ``=`` ``movies_long``)``,`\
`      title ``=`` ``"4. Multiplicative effect of MPAA and genre"`\
`    ``)`\
`  ``)``,`\
`  annotation.args ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``title ``=`` ``"Model selection using ggcoefstats"``)`\
`)`

![](ggcoefstats_files/figure-html/aov2-1.png)

### Bayesian models - no statistic

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`BayesFactor`](https://richarddmorey.github.io/BayesFactor/)`)`\
\
`# one sample t-test`\
`mod1`` ``<-`` `[`ttestBF`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html)`(``mtcars``$``wt``, mu ``=`` ``3``)`\
\
`# independent t-test`\
`mod2`` ``<-`` `[`ttestBF`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html)`(``formula ``=`` ``wt`` ``~`` ``am``, data ``=`` ``mtcars``)`\
\
`# paired t-test`\
`mod3`` ``<-`` `[`ttestBF`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html)`(``x ``=`` ``sleep``$``extra``[``1``:``10``]``, y ``=`` ``sleep``$``extra``[``11``:``20``]``, paired ``=`` ``TRUE``)`\
\
`# correlation`\
`mod4`` ``<-`` `[`correlationBF`](https://rdrr.io/pkg/BayesFactor/man/correlationBF.html)`(``y ``=`` ``iris``$``Sepal.Length``, x ``=`` ``iris``$``Sepal.Width``)`\
\
`# contingency table (needs an effect size type to be specified)`\
[`data`](https://rdrr.io/r/utils/data.html)`(``"raceDolls"``)`\
`mod5`` ``<-`` `[`contingencyTableBF`](https://rdrr.io/pkg/BayesFactor/man/contingencyTableBF.html)`(`\
`  ``raceDolls``,`\
`  sampleType ``=`` ``"indepMulti"``,`\
`  fixedMargin ``=`` ``"cols"`\
`)`\
\
`# anova`\
[`data`](https://rdrr.io/r/utils/data.html)`(``"puzzles"``)`\
`mod6`` ``<-`` `[`anovaBF`](https://rdrr.io/pkg/BayesFactor/man/anovaBF.html)`(`\
`  formula ``=`` ``RT`` ``~`` ``shape`` ``*`` ``color`` ``+`` ``ID``,`\
`  data ``=`` ``puzzles``,`\
`  whichRandom ``=`` ``"ID"``,`\
`  whichModels ``=`` ``"top"``,`\
`  progress ``=`` ``FALSE`\
`)`\
\
`# regression-1`\
`mod7`` ``<-`` `[`regressionBF`](https://rdrr.io/pkg/BayesFactor/man/regressionBF.html)`(``rating`` ``~`` ``.``, data ``=`` ``attitude``, progress ``=`` ``FALSE``)`\
\
`# meta-analysis`\
`t`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``-``0.15``, ``2.39``, ``2.42``, ``2.43``, ``-``0.15``, ``2.39``, ``2.42``, ``2.43``)`\
`N`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``100``, ``150``, ``97``, ``99``, ``99``, ``97``, ``100``, ``150``)`\
`mod8`` ``<-`` `[`meta.ttestBF`](https://rdrr.io/pkg/BayesFactor/man/meta.ttestBF.html)`(``t``, ``N``, rscale ``=`` ``1``, nullInterval ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``Inf``)``)`\
\
`# proportion test`\
`mod9`` ``<-`` `[`proportionBF`](https://rdrr.io/pkg/BayesFactor/man/proportionBF.html)`(``y ``=`` ``15``, N ``=`` ``25``, p ``=`` ``0.5``)`\
\
`# list of plots`\
[`combine_plots`](https://www.indrapatil.com/ggstatsplot/reference/combine_plots.md)`(`\
`  plotlist ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod1``, title ``=`` ``"one sample t-test"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod2``, title ``=`` ``"independent t-test"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod3``, title ``=`` ``"paired t-test"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod4``, title ``=`` ``"correlation"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod5``, title ``=`` ``"contingency table"``, effectsize.type ``=`` ``"cramers_v"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod6``, title ``=`` ``"anova"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod7``, title ``=`` ``"regression-1"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod8``, title ``=`` ``"meta-analysis"``)``,`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``mod9``, title ``=`` ``"proportion test"``)`\
`  ``)``,`\
`  annotation.args ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``title ``=`` ``` "Example from `{BayesFactor}` package" ```)`\
`)`

![](ggcoefstats_files/figure-html/BFBayesFactor-1.png)

### Regression models with `list` outputs

Note that a number of regression models will return an object of class
`list`, in which case this function will fail. But often you can extract
the object of interest from this list and use it to plot the regression
coefficients.

\
[`library`](https://rdrr.io/r/base/library.html)`(``gamm4``)`\
\
`# data`\
`dat`` ``<-`` ``gamSim``(``1``, n ``=`` ``400``, scale ``=`` ``2``)`\
\
`` # now add 20 level random effect `fac'... ``\
`dat``$``fac`` ``<-`` ``fac`` ``<-`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(`[`sample`](https://rdrr.io/r/base/sample.html)`(``1``:``20``, ``400``, replace ``=`` ``TRUE``)``)`\
`dat``$``y`` ``<-`` ``dat``$``y`` ``+`` `[`model.matrix`](https://rdrr.io/r/stats/model.matrix.html)`(``~`` ``fac`` ``-`` ``1``)`` `[`%*%`](https://rdrr.io/r/base/matmult.html)` `[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``20``)`` ``*`` ``.5`\
\
`# model object`\
`br`` ``<-`` ``gamm4``::``gamm4``(`\
`  formula ``=`` ``y`` ``~`` ``s``(``x0``)`` ``+`` ``x1`` ``+`` ``s``(``x2``)``,`\
`  data ``=`` ``dat``,`\
`  random ``=`` ``~`` ``(``1`` ``|`` ``fac``)`\
`)`\
\
`# looking at the classes of the objects contained in the list`\
`purrr``::`[`map`](https://purrr.tidyverse.org/reference/map.html)`(``br``, ``class``)`\
\
[`combine_plots`](https://www.indrapatil.com/ggstatsplot/reference/combine_plots.md)`(`\
`  plotlist ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    ``# first object plot (only parametric terms are shown)`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`      x ``=`` ``br``$``gam``,`\
`      title ``=`` ``"generalized additive model (parametric terms)"``,`\
`      digits ``=`` ``3`\
`    ``)``,`\
`    ``# second object plot`\
`    `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`      x ``=`` ``br``$``mer``,`\
`      title ``=`` ``"linear mixed-effects model"``,`\
`      digits ``=`` ``3`\
`    ``)`\
`  ``)``,`\
`  plotgrid.args ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``nrow ``=`` ``1``)`\
`)`

## Meta-analysis

In case the estimates you are displaying come from multiple studies, you
can also use this function to carry out random-effects meta-analysis by
setting `meta.analytic.effect = TRUE`. The type of meta-analysis is
chosen with `meta.type` (`"parametric"`, `"robust"`, or `"bayes"`). The
data frame you enter **must** contain the following two columns-

- `estimate`: a column with the observed effect sizes or outcomes
- `std.error`: a column with the corresponding standard errors

An optional `term` column with names/identifiers annotates each
study/effect.

### parametric

\
[`library`](https://rdrr.io/r/base/library.html)`(``metaplus``)`\
\
`# renaming to what the function expects`\
`df`` ``<-`` ``dplyr``::`[`rename`](https://dplyr.tidyverse.org/reference/rename.html)`(``mag``, estimate ``=`` ``yi``, std.error ``=`` ``sei``, term ``=`` ``study``)`\
\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`  x ``=`` ``df``,`\
`  meta.analytic.effect ``=`` ``TRUE``,`\
`  meta.type ``=`` ``"parametric"``,`\
`  title ``=`` ``"parametric random-effects meta-analysis"`\
`)`

![](ggcoefstats_files/figure-html/meta1-1.png)

### robust

\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`  x ``=`` ``df``,`\
`  meta.analytic.effect ``=`` ``TRUE``,`\
`  meta.type ``=`` ``"robust"``,`\
`  title ``=`` ``"robust random-effects meta-analysis"`\
`)`

![](ggcoefstats_files/figure-html/meta2-1.png)

### Bayesian

\
`# suppress Stan's divergent transitions warning (not under our control)`\
[`suppressWarnings`](https://rdrr.io/r/base/warning.html)`(`\
`  `[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`    x ``=`` ``df``,`\
`    meta.analytic.effect ``=`` ``TRUE``,`\
`    meta.type ``=`` ``"bayes"``,`\
`    title ``=`` ``"Bayesian random-effects meta-analysis"`\
`  ``)`\
`)`

![](ggcoefstats_files/figure-html/meta3-1.png)

## Data frames

Sometimes you don’t have a model object but a custom data frame that you
want to display using this function. If a data frame is to be plotted,
it **must** contain an `estimate` column. The optional `term` column
names the predictors; otherwise, names such as `term_1` are generated.
See the [`x` argument in the function
reference](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.html#arguments)
for the columns needed for confidence intervals, labels, and
meta-analysis. Specify `statistic` (`"t"`, `"z"`, `"f"`, or `"chi"`) to
display statistical labels for a data frame.

\
`# let's create a data frame`\
`df_full`` ``<-`` ``tibble``::`[`tribble`](https://tibble.tidyverse.org/reference/tribble.html)`(`\
`  ``~``term``, ``~``statistic``, ``~``estimate``, ``~``std.error``, ``~``p.value``, ``~``df.error``,`\
`  ``"study1"``, ``0.158``, ``0.0665``, ``0.778``, ``0.875``, ``5L``,`\
`  ``"study2"``, ``1.33``, ``0.542``, ``0.280``, ``0.191``, ``10L``,`\
`  ``"study3"``, ``1.24``, ``0.045``, ``0.030``, ``0.001``, ``12L``,`\
`  ``"study4"``, ``0.156``, ``0.500``, ``0.708``, ``0.885``, ``8L``,`\
`  ``"study5"``, ``0.33``, ``0.032``, ``0.280``, ``0.101``, ``2L``,`\
`  ``"study6"``, ``1.04``, ``0.085``, ``0.030``, ``0.001``, ``3L`\
`)`\
\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(`\
`  x ``=`` ``df_full``,`\
`  meta.analytic.effect ``=`` ``TRUE``,`\
`  statistic ``=`` ``"t"``,`\
`  palette ``=`` ``"LaCroixColoR::paired"`\
`)`

![](ggcoefstats_files/figure-html/dataframe-1.png)

## Non-plot outputs

The data frames underlying the plot can be extracted with
[`extract_stats()`](https://www.indrapatil.com/ggstatsplot/reference/extract_stats.md):
`tidy_data` contains the estimates and statistical details for each
term, while `glance_data` contains the model performance indices (e.g.,
AIC and BIC). That said, if you only need these data frames, it is
preferable to use the underlying functions
([`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
and
[`performance::model_performance()`](https://easystats.github.io/performance/reference/model_performance.html))
directly.

\
`# data`\
`DNase1`` ``<-`` `[`subset`](https://rdrr.io/r/base/subset.html)`(``DNase``, ``Run`` ``==`` ``1``)`\
\
`# using a selfStart model`\
`nlmod`` ``<-`` ``stats``::`[`nls`](https://rdrr.io/r/stats/nls.html)`(``density`` ``~`` `[`SSlogis`](https://rdrr.io/r/stats/SSlogis.html)`(`[`log`](https://rdrr.io/r/base/Log.html)`(``conc``)``, ``Asym``, ``xmid``, ``scal``)``, ``DNase1``)`\
\
`# data frames`\
[`ggcoefstats`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md)`(``nlmod``)`` ``|>`` `[`extract_stats`](https://www.indrapatil.com/ggstatsplot/reference/extract_stats.md)`(``)`\
`#> $subtitle_data`\
`#> NULL`\
`#> `\
`#> $caption_data`\
`#> NULL`\
`#> `\
`#> $pairwise_comparisons_data`\
`#> NULL`\
`#> `\
`#> $descriptive_data`\
`#> NULL`\
`#> `\
`#> $one_sample_data`\
`#> NULL`\
`#> `\
`#> $tidy_data`\
`#> ``# A tibble: 3 × 11`\
`#>   ``term``  ``estimate`` ``std.error`` ``conf.level`` ``conf.low`` ``conf.high`` ``statistic`` ``df.error`\
`#>   ``<fct>``    ``<dbl>``     ``<dbl>``      ``<dbl>``    ``<dbl>``     ``<dbl>``     ``<dbl>``    ``<int>`\
`#> ``1`` Asym      2.35    ``0.0``78``2``       ``0.``95    2.18       2.51      30.0       13`\
`#> ``2`` xmid      1.48    ``0.0``81``4``       ``0.``95    1.31       1.66      18.2       13`\
`#> ``3`` scal      1.04    ``0.0``32``3``       ``0.``95    ``0.``972      1.11      32.3       13`\
`#>    ``p.value`` ``conf.method`` ``expression`\
`#>      ``<dbl>`` ``<chr>``       ``<list>``    `\
`#> ``1`` 2.17``e``-13`` Wald        ``<language>`\
`#> ``2`` 1.22``e``-10`` Wald        ``<language>`\
`#> ``3`` 8.51``e``-14`` Wald        ``<language>`\
`#> `\
`#> $glance_data`\
`#> ``# A tibble: 1 × 6`\
`#>     ``AIC``   ``BIC``    ``R2``   ``RMSE``  ``Sigma`` ``expression``  `\
`#>   ``<dbl>`` ``<dbl>`` ``<dbl>``  ``<dbl>``  ``<dbl>`` ``<list>``      `\
`#> ``1`` -``76.4`` -``73.3`` ``0.``999 ``0.0``17``3`` ``0.0``19``2`` ``<expression>`\
`#> `\
`#> attr(,"class")`\
`#> [1] "ggstatsplot_stats" "list"`

## Summary of graphics and tests

| graphical element | `geom` used | argument for further modification |
|:---|:---|:---|
| regression estimate | [`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html) | `point.args` |
| error bars | [`ggplot2::geom_errorbar()`](https://ggplot2.tidyverse.org/reference/geom_linerange.html) | `errorbar.args` |
| vertical line | [`ggplot2::geom_vline()`](https://ggplot2.tidyverse.org/reference/geom_abline.html) | `vline.args` |
| label with statistical details | [`ggrepel::geom_label_repel()`](https://ggrepel.slowkow.com/reference/geom_text_repel.html) | `stats.label.args` |

More details about the statistical details displayed for different
models can be found in the function documentation:
<https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.html>

## Not supported

The list of supported models will keep expanding as additional tidiers
are added to the `parameters` and `performance` packages. Note that not
**all** models supported in these packages will be supported by
[`ggcoefstats()`](https://www.indrapatil.com/ggstatsplot/reference/ggcoefstats.md).
In particular, classes of objects for which there is no column for
`estimate` (e.g., `kmeans`, `optim`, `muhaz`, `survdiff`, `zoo`, etc.)
are not supported.

## Suggestions

If you find any bugs or have any suggestions/remarks, please file an
issue on GitHub: <https://github.com/IndrajeetPatil/ggstatsplot/issues>

## Citation

You can cite this package/vignette as:

    To cite package 'ggstatsplot' in publications use:

      Patil, I. (2021). Visualizations with statistical details: The
      'ggstatsplot' approach. Journal of Open Source Software, 6(61), 3167,
      doi:10.21105/joss.03167

    A BibTeX entry for LaTeX users is

      @Article{,
        doi = {10.21105/joss.03167},
        url = {https://doi.org/10.21105/joss.03167},
        year = {2021},
        publisher = {{The Open Journal}},
        volume = {6},
        number = {61},
        pages = {3167},
        author = {Indrajeet Patil},
        title = {{Visualizations with statistical details: The {'ggstatsplot'} approach}},
        journal = {{Journal of Open Source Software}},
      }
