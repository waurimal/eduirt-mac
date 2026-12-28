# 방금 만든 모듈로 책의 분석을 하나씩 돌려 Windows에서 얻은 값과 견준다 (인자: 모듈 라이브러리, 데이터 폴더, jamovi Contents 폴더)
a <- commandArgs(TRUE); app <- a[3]
.libPaths(c(a[1], file.path(app, "Resources/modules/base/R"), file.path(app, "Resources/modules/jmv/R"), .libPaths()))
library(eduirt)
rd <- function(f) read.csv(file.path(a[2], f), fileEncoding = "UTF-8-BOM")
run <- function(cls, d, ...) { x <- get(paste0(cls, "Class"))$new(options = get(paste0(cls, "Options"))$new(...), data = d); x$run(); x$results }
kids <- function(r) if (inherits(r, "Array")) r$items else lapply(r$itemNames, function(n) r$get(n))   # 결과 표 이름이 items인 분석이 있어 $items로 꺼내지 않는다
vals <- function(r) { o <- NULL; for (it in kids(r)) if (inherits(it, "Table")) o <- c(o, unlist(it$asDF)) else if (inherits(it, c("Group", "Array"))) o <- c(o, vals(it)); o }
I <- function(n) sprintf("item_%02d", seq_len(n))
CODE <- paste(readLines(file.path(a[2], "cdm_math_Q.txt"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
R <- list(
  int = function() run("irtint", rd("irt_binary.csv"), factors = list(list(label = "F1", vars = I(20)))),
  syn = function() run("irtsyn", rd("irt_binary.csv"), items = I(20), code = "F = 1-20", itemtype = "2PL"),
  cmp = function() run("irtcompare", rd("irt_poly.csv"), items = I(20)),
  rasch = function() run("irtrasch", rd("irt_binary.csv"), items = I(20)),
  mfrm = function() run("irtmfrm", rd("irt_rater.csv"), person = "student", facets = "rater", items = c("content", "organization", "expression", "mechanics")),
  mg = function() run("irtmg", rd("irt_dif.csv"), items = I(20), group = "group"),
  link = function() run("irtlink", rd("irt_link.csv"), items = I(40), form = "form", anchors = sprintf("item_%02d", 16:25)),
  expl = function() run("irtexpl", rd("irt_explain.csv"), items = I(20), covs = c("gender", "pretest")),
  mix = function() run("irtmix", rd("irt_mixture.csv"), items = I(20), itemtype = "Rasch"),
  cat = function() run("irtcat", rd("irt_bank60.csv"), items = I(60), nsim = 300),
  mst = function() run("irtmst", rd("irt_bank60.csv"), items = I(60), nsim = 1000, seed = 1919),
  cdm = function() run("cdm", rd("cdm_math.csv"), items = I(20), code = CODE),
  npcd = function() run("npcd", rd("cdm_math.csv")[1:100, ], items = I(20), code = CODE))
if ("dump" %in% a) { for (n in (if (length(a) > 4) a[-(1:4)] else names(R))) { x <- try(R[[n]](), silent = TRUE); cat("\n#####", n, "\n"); if (inherits(x, "try-error")) print(x) else if (FALSE) print(class(x)) else for (it in kids(x)) if (inherits(it, "Table")) { d <- it$asDF; if (NROW(d)) { cat("-", it$name, "\n"); print(utils::head(d, 6), digits = 7) } } }; quit() }
near <- function(n, y, tol = .0005) {
  t0 <- Sys.time(); v <- tryCatch(suppressMessages(suppressWarnings(as.numeric(vals(R[[n]]())))), error = function(e) { cat("ERR", n, conditionMessage(e), "\n"); NA })
  ok <- all(vapply(y, function(k) any(abs(v - k) < tol, na.rm = TRUE), TRUE))
  cat(n, ok, round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "s\n"); ok
}
ok <- c(
  int = near("int", c(1.28044, 145.811, .84897)),
  syn = near("syn", c(1.28044, 10817.01), .01),
  cmp = near("cmp", c(-11046.13, -10818.49, -10814.33), .02),
  rasch = near("rasch", c(-1.436144, -1.430626, -1.445968)),
  mfrm = near("mfrm", c(-1.343003, .982904, .857152)),
  mg = near("mg", c(21611.06, 22.0928), .02),
  link = near("link", c(1.175804, .223745, .231722), .002),
  expl = near("expl", c(.198690, .037014)),
  mix = near("mix", c(-10994.04, .5758), .02),
  cat = near("cat", c(.315353, .384406)),
  mst = near("mst", c(.344237, .322730, .358911, .252798)),
  cdm = near("cdm", c(21692.2, .680416, .351361), .05),
  npcd = near("npcd", c(.691489, .559140, .369565)))
cat("SMOKE", paste(names(ok), ok, collapse = " "), if (all(ok)) "SMOKE_OK" else "SMOKE_FAILED", "\n")
