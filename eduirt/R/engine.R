# EduIRT 공통 엔진 — irtint(인터랙티브)·irtsyn(syntax)가 함께 쓰는 추정·출력·그래프
# 각 분석 클래스는 .items()와 .buildModel(X)만 따로 정의하고 나머지는 .irtPrivate를 쓴다.

# ------------------------------------------------------------------ 일반 도우미
.MIRT_KEYWORDS <- c("COV", "MEAN", "CONSTRAIN", "CONSTRAINB", "PRIOR", "LBOUND", "UBOUND", "START",
                    "FIXED", "FREE", "NEXPLORE", "THETA")

# "1-5, item_07, item_09~item_12" → 문항 이름 (못 찾은 토큰은 attr bad)
.irtParseItems <- function(txt, items) {
    bad <- character()
    toks <- trimws(strsplit(txt, ",", fixed = TRUE)[[1]])
    toks <- toks[nzchar(toks)]
    g <- character()
    for (tk in toks) {
        if (tk %in% items) {
            g <- c(g, tk)
        } else if (grepl("^[0-9]+$", tk)) {
            i <- as.integer(tk)
            if (i >= 1 && i <= length(items)) g <- c(g, items[i]) else bad <- c(bad, tk)
        } else if (grepl("^[0-9]+\\s*[-~:]\\s*[0-9]+$", tk)) {
            ab <- as.integer(strsplit(tk, "\\s*[-~:]\\s*")[[1]])
            idx <- seq(ab[1], ab[2])
            if (any(idx < 1 | idx > length(items))) bad <- c(bad, tk)
            g <- c(g, items[idx[idx >= 1 & idx <= length(items)]])
        } else if (grepl("[~:]", tk)) {
            ab <- trimws(strsplit(tk, "\\s*[~:]\\s*")[[1]])
            ia <- match(ab[1], items); ib <- match(ab[length(ab)], items)
            if (length(ab) == 2 && !is.na(ia) && !is.na(ib)) g <- c(g, items[seq(ia, ib)]) else bad <- c(bad, tk)
        } else {
            bad <- c(bad, tk)
        }
    }
    structure(unique(g), bad = unique(bad))
}

# 문항별 모형 벡터. spec 예: "3PL: 1-5; graded: item_11~item_20"
.irtItemtypes <- function(X, itemtype, specTxt) {
    ncat <- vapply(X, function(x) length(unique(stats::na.omit(x))), 1L)
    specTxt <- if (is.null(specTxt)) "" else trimws(specTxt)
    if (itemtype == "auto" && !nzchar(specTxt))
        return(list(it = NULL, bad = character()))
    it <- if (itemtype == "auto") ifelse(ncat <= 2, "2PL", "graded") else rep(itemtype, ncol(X))
    bad <- character()
    if (nzchar(specTxt)) {
        parts <- trimws(strsplit(specTxt, ";", fixed = TRUE)[[1]])
        for (p in parts[nzchar(parts)]) {
            k <- regexpr(":", p, fixed = TRUE)
            if (k < 1) { bad <- c(bad, p); next }
            ty <- trimws(substr(p, 1, k - 1))
            its <- .irtParseItems(substr(p, k + 1, nchar(p)), names(X))
            bad <- c(bad, attr(its, "bad"))
            it[match(its, names(X))] <- ty
        }
    }
    list(it = unname(it), bad = unique(bad))
}

# 정답 키로 채점 (선다형 원자료 → 0/1). 키는 쉼표·공백 구분 숫자, 문항 수와 같아야 함
.irtApplyKey <- function(X, keyTxt) {
    keyTxt <- if (is.null(keyTxt)) "" else trimws(keyTxt)
    if (!nzchar(keyTxt)) return(X)
    k <- trimws(strsplit(keyTxt, "[,[:space:]]+")[[1]])
    k <- suppressWarnings(as.numeric(k[nzchar(k)]))
    if (any(is.na(k))) stop("정답 키는 숫자만 쓸 수 있습니다(예: 3,1,4,2).")
    if (length(k) != ncol(X)) stop("정답 키 개수(", length(k), ")가 문항 수(", ncol(X), ")와 다릅니다.")
    out <- as.data.frame(mirt::key2binary(as.matrix(X), k))
    names(out) <- names(X)
    out
}

# 추정 인자 (mirt / bfactor / multipleGroup 공통)
.irtEstArgs <- function(o, unidim = TRUE, dentype = NULL) {
    a <- list(method = o$method, verbose = FALSE, technical = list(NCYCLES = o$ncycles))
    if (isTRUE(o$se)) {
        a$SE <- TRUE
        a$SE.type <- if (o$method == "MHRM" && o$setype == "Oakes") "MHRM" else o$setype
    }
    if (!is.null(o$quadpts) && o$quadpts > 0) a$quadpts <- o$quadpts
    if (!is.null(o$tol) && o$tol > 0) a$TOL <- o$tol
    if (!is.null(dentype) && dentype != "Gaussian" && unidim) a$dentype <- dentype
    a
}

# 결측 응답 분류: 미도달 = 마지막 응답 뒤에 이어지는 빈칸, 생략 = 그 앞의 빈칸
.irtMissKind <- function(X) {
    M <- is.na(as.matrix(X))
    J <- ncol(M)
    last <- apply(!M, 1, function(r) if (any(r)) max(which(r)) else 0L)
    NR <- M & (col(M) > matrix(last, nrow(M), J))
    list(omit = M & !NR, nr = NR)
}

# 결측 처리: asis = 그대로, zero = 모두 0점, omitzero = 생략만 0점(미도달은 결측)
.irtMissing <- function(X, mode) {
    if (is.null(mode) || mode == "asis" || !anyNA(X)) return(X)
    k <- .irtMissKind(X)
    Z <- as.matrix(X)
    lo <- apply(Z, 2, function(v) suppressWarnings(min(v, na.rm = TRUE)))
    fill <- if (mode == "zero") k$omit | k$nr else k$omit
    Z[fill] <- matrix(lo, nrow(Z), ncol(Z), byrow = TRUE)[fill]
    out <- as.data.frame(Z)
    names(out) <- names(X)
    out
}

.irtX <- function(data, items) {
    X <- .numdf(data[, items, drop = FALSE])
    keep <- rowSums(!is.na(X)) > 0
    list(X = X[keep, , drop = FALSE], rn = rownames(data)[keep])
}

.irtNum <- function(f) {
    v <- try(f, silent = TRUE)
    if (inherits(v, "try-error") || length(v) == 0) NA else as.numeric(v)[1]
}

.irtErr <- function(e) {
    m <- if (inherits(e, "try-error")) attr(e, "condition")$message else as.character(e)
    gsub("\\s+", " ", m)
}

# 축 하나만 움직이는 θ 격자 (나머지 0)
.irtGrid <- function(nf, f, lim = c(-4, 4), n = 161) {
    Th <- matrix(0, n, nf)
    Th[, f] <- seq(lim[1], lim[2], length.out = n)
    Th
}

.irtDeg <- function(nf, f) if (nf == 1) NULL else ifelse(seq_len(nf) == f, 0, 90)

.irtLineScales <- function(n) {
    if (n <= 6)
        list(ggplot2::scale_colour_grey(start = 0, end = 0.6),
             ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")[seq_len(n)]))
    else
        list(ggplot2::scale_colour_hue(), ggplot2::scale_linetype_manual(values = rep("solid", n)))
}

.irtFacet <- function(d) {
    if (length(unique(d$fac)) > 1) ggplot2::facet_wrap(~fac, labeller = ggplot2::label_both) else NULL
}

# ------------------------------------------------------------------ 분석 공통 private 메서드
.irtPrivate <- list(

    .howto = function() {
        paste0('<div style="line-height:1.6">',
            '<p><b>EduIRT — IRT 분석</b> (mirt ', utils::packageVersion("mirt"), ')</p>',
            '<ul><li>문항(0/1 또는 순서 범주 점수)을 넣으면 모형을 추정합니다. 결측 응답은 그대로 두면 됩니다(완전정보 추정).</li>',
            '<li><b>인터랙티브</b>: 요인 상자에 문항을 끌어 넣습니다. 상자 하나면 일차원, 여럿이면 다차원(확인적) 모형입니다. ',
            '모형 구조에서 탐색적·이중요인을 고를 수 있습니다.</li>',
            '<li><b>syntax</b>: 문항을 넣고 mirt.model 문법으로 모형을 씁니다. 예) <code>F1 = 1-10</code>, ',
            '<code>F2 = item_11-item_20</code>, <code>COV = F1*F2</code>, <code>CONSTRAIN = (1-10, a1)</code>, ',
            '<code>PRIOR = (1-20, g, expbeta, 2, 17)</code>. 비우면 일차원 모형입니다.</li>',
            '<li>문항별 모형 지정: <code>3PL: 1-5; graded: item_11~item_20</code></li></ul></div>')
    },

    .groupList = function(items) {
        o <- self$options
        n <- length(items)
        if (n == 0 || o$groupMode == "none") return(list())
        if (o$groupMode == "all") return(list(items))
        if (o$groupMode == "chunk") {
            s <- max(1L, as.integer(o$groupSize))
            return(unname(split(items, ceiling(seq_len(n) / s))))
        }
        parts <- trimws(strsplit(if (is.null(o$groupSpec)) "" else o$groupSpec, ";", fixed = TRUE)[[1]])
        out <- lapply(parts[nzchar(parts)], function(p) as.character(.irtParseItems(p, items)))
        Filter(function(g) length(g) > 0, out)
    },

    .groupLabel = function(g, items) {
        pos <- match(g, items)
        if (length(g) > 2 && all(diff(pos) == 1)) paste0(g[1], " ~ ", g[length(g)]) else paste(g, collapse = ", ")
    },

    .init = function() {
            .apaVis(self)
        r <- self$results
        r$instructions$setContent(private$.howto())
        items <- private$.items()
        o <- self$options
        for (v in items) {
            if (o$plotTrace) r$itemTrace$addItem(key = v)
            if (o$plotInfo) r$itemInfo$addItem(key = v)
            if (o$plotItemScore) r$itemScore$addItem(key = v)
            if (o$plotEmp) r$itemEmp$addItem(key = v)
        }
        gr <- private$.groupList(items)
        for (i in seq_along(gr)) {
            key <- paste0("g", i)
            lab <- private$.groupLabel(gr[[i]], items)
            if (o$groupTrace) { r$groupTrace$addItem(key = key); r$groupTrace$get(key = key)$setTitle(lab) }
            if (o$groupInfo) { r$groupInfo$addItem(key = key); r$groupInfo$get(key = key)$setTitle(lab) }
        }
    },

    # 모형 추정 (결과 state에 저장해 출력 옵션만 바꿀 때는 다시 추정하지 않음)
    .fit = function(X, spec, itype) {
        o <- self$options
        args <- c(list(data = X, itemtype = itype), .irtEstArgs(o, unidim = isTRUE(spec$unidim), dentype = o$dentype))
        if (nzchar(trimws(o$wald)) && !isTRUE(args$SE)) {
            args$SE <- TRUE
            args$SE.type <- if (o$method == "MHRM") "MHRM" else "Oakes"
        }
        key <- list(names(X), nrow(X), sum(X, na.rm = TRUE), sum(is.na(X)), spec$key, itype, isTRUE(args$SE))
        st <- self$results$mstate$state
        if (!is.null(st) && identical(st$key, key))
            return(st$mod)
        if (!is.null(spec$specific)) {
            args$model <- spec$specific
            if (!is.null(spec$model2)) args$model2 <- spec$model2
            args$method <- NULL   # bfactor는 EM(차원 축소 구적)만 쓴다
            mod <- try(.withMirtMH(suppressMessages(suppressWarnings(do.call(mirt::bfactor, args)))), silent = TRUE)
        } else {
            args$model <- spec$model
            mod <- try(.withMirtMH(suppressMessages(suppressWarnings(do.call(mirt::mirt, args)))), silent = TRUE)
        }
        if (inherits(mod, "try-error"))
            stop("모형을 추정하지 못했습니다: ", .irtErr(mod),
                if (grepl("subscript out of bounds", .irtErr(mod))) " (모형에 쓴 문항 번호·이름이 넣은 문항 범위 안에 있는지 확인하세요)" else "")
        self$results$mstate$setState(list(key = key, mod = mod))
        mod
    },

    .run = function() {
        o <- self$options
        r <- self$results
        .apaVis(self)
        items <- private$.items()
        if (length(items) < 2)
            return()
        r$instructions$setVisible(FALSE)
        dd <- .irtX(self$data, items)
        X <- dd$X
        rn <- dd$rn
        if (nrow(X) < 10)
            stop("응답이 있는 사례가 너무 적습니다.")
        const <- names(X)[vapply(X, function(x) length(unique(stats::na.omit(x))) < 2, TRUE)]
        if (length(const) > 0)
            stop("응답이 한 가지뿐인 문항은 추정할 수 없습니다: ", paste(const, collapse = ", "))

        X <- .irtApplyKey(X, o$answerKey)
        X0 <- X
        if (isTRUE(o$missTab)) private$.missTab(X0)
        X <- .irtMissing(X, o$missing)
        spec <- private$.buildModel(X)
        it <- .irtItemtypes(X, o$itemtype, o$itemtypeSpec)
        mod <- private$.fit(X, spec, it$it)

        nf <- mirt::extract.mirt(mod, "nfact")
        fn <- mirt::extract.mirt(mod, "factorNames")
        if (length(fn) != nf) fn <- paste0("F", seq_len(nf))
        itypes <- mirt::extract.mirt(mod, "itemtype")
        poly <- any(vapply(X, function(x) length(unique(stats::na.omit(x))) > 2, TRUE))
        uni <- nf == 1
        rot <- if (isTRUE(spec$efa)) o$rotate else "none"
        hasNA <- anyNA(X)

        # ---------------- 모형 정보
        info <- r$info
        tt <- table(itypes)
        conv <- isTRUE(mirt::extract.mirt(mod, "converged"))
        rows <- list(
            c("자료", paste0("N = ", nrow(X), ", 문항 ", ncol(X), "개",
                           if (hasNA) paste0(", 결측 응답 ", sum(is.na(X)), "칸 (완전정보 추정)") else "")),
            c("모형", spec$desc),
            c("문항 모형", paste(paste0(names(tt), " ", as.integer(tt), "개"), collapse = ", ")),
            c("추정", paste0(if (!is.null(spec$specific)) "EM (이중요인 차원 축소)" else o$method, ", 반복 ", .irtNum(mirt::extract.mirt(mod, "iterations")), "회, ",
                           if (conv) "수렴함" else "수렴하지 않음 — 최대 반복 수를 늘리거나 모형을 바꿔 보세요")))
        if (isTRUE(o$se))
            rows[[length(rows) + 1]] <- c("표준오차", paste0(if (o$method == "MHRM" && o$setype == "Oakes") "MHRM" else o$setype,
                if (isTRUE(mod@OptimInfo$secondordertest)) " (정보행렬 양정치)" else " (정보행렬이 양정치가 아님 — SE 해석 주의)"))
        if (!is.null(o$dentype) && o$dentype != "Gaussian")
            rows[[length(rows) + 1]] <- c("잠재 분포", if (uni && is.null(spec$specific)) o$dentype else "정규 (비정규 분포는 일차원에서만)")
        if (length(it$bad) > 0)
            rows[[length(rows) + 1]] <- c("문항별 모형 지정", paste0("해석하지 못한 부분: ", paste(it$bad, collapse = ", ")))
        if (anyNA(X0)) {
            mk <- .irtMissKind(X0)
            rows[[length(rows) + 1]] <- c("결측 응답", paste0("생략 ", sum(mk$omit), "칸, 미도달 ", sum(mk$nr), "칸(",
                sum(rowSums(mk$nr) > 0), "명) → ",
                switch(if (is.null(o$missing)) "asis" else o$missing, asis = "그대로 결측으로 두고 추정",
                    zero = "모두 0점(최저 범주)으로 처리", omitzero = "생략은 0점, 미도달은 결측으로 처리")))
        }
        if (!is.null(spec$note))
            rows[[length(rows) + 1]] <- c("참고", spec$note)
        for (i in seq_along(rows))
            info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))

        # ---------------- 적합도
        r$fit$setRow(rowNo = 1, values = list(n = nrow(X), npar = .irtNum(mirt::extract.mirt(mod, "nest")),
            ll = .irtNum(mirt::extract.mirt(mod, "logLik")), aic = .irtNum(mirt::extract.mirt(mod, "AIC")),
            bic = .irtNum(mirt::extract.mirt(mod, "BIC")), sabic = .irtNum(mirt::extract.mirt(mod, "SABIC")),
            hq = .irtNum(mirt::extract.mirt(mod, "HQ"))))

        if (o$m2) private$.m2(mod, poly)
        private$.pars(mod, uni && is.null(spec$specific), itypes)
        if (o$loadings) private$.loadings(mod, rot, nf, fn)
        if (o$groupPars) private$.gpars(mod)

        # ---------------- 능력 추정
        sm <- o$scoreMethod
        fs <- NULL
        if (o$scores || o$reliability || o$personfit || o$plotTheta || o$plotWright ||
            isTRUE(o$thetaOut) || isTRUE(o$seOut) || isTRUE(o$apaOut)) {
            fs <- try(suppressMessages(suppressWarnings(mirt::fscores(mod, method = sm, full.scores = TRUE,
                full.scores.SE = sm != "plausible", rotate = rot, verbose = FALSE))), silent = TRUE)
            if (inherits(fs, "try-error")) {
                r$scoreTab$setNote("e", paste0(sm, " 능력 추정을 할 수 없습니다: ", .irtErr(fs)))
                fs <- NULL
            }
        }
        th <- se <- NULL
        if (!is.null(fs)) {
            fs <- as.matrix(fs)
            thc <- grep("^SE_", colnames(fs), invert = TRUE)
            th <- fs[, thc, drop = FALSE]
            colnames(th) <- fn[seq_len(ncol(th))]
            sec <- grep("^SE_", colnames(fs))
            se <- if (length(sec) > 0) fs[, sec, drop = FALSE] else NULL
            th[!is.finite(th)] <- NA
            if (!is.null(se)) se[!is.finite(se)] <- NA
        }
        if (o$scores && !is.null(th)) {
            for (f in seq_len(ncol(th))) {
                x <- th[, f]
                r$scoreTab$addRow(rowKey = f, values = list(f = colnames(th)[f], n = sum(!is.na(x)),
                    mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE), min = min(x, na.rm = TRUE),
                    max = max(x, na.rm = TRUE), mse = if (is.null(se)) NA else mean(se[, f], na.rm = TRUE)))
            }
            ninf <- sum(is.na(th[, 1]))
            r$scoreTab$setNote("m", paste0(sm, " 추정",
                if (sm == "ML" && ninf > 0) paste0(". 모두 맞히거나 모두 틀린 ", ninf, "명은 ML 추정값이 무한대라 제외") else "",
                if (sm == "plausible") ". 유의측정값은 표준오차가 없습니다" else "", "."))
        }
        if (o$reliability) private$.rel(mod, fs, uni && is.null(spec$specific), fn)
        if (isTRUE(o$thetaOut) && !is.null(th) && r$thetaOut$isNotFilled()) {
            r$thetaOut$set(keys = colnames(th), titles = if (ncol(th) == 1) "θ" else paste0("θ_", colnames(th)),
                descriptions = rep(paste0(sm, " 능력 추정값 (EduIRT)"), ncol(th)),
                measureTypes = rep("continuous", ncol(th)))
            r$thetaOut$setRowNums(rn)
            for (f in seq_len(ncol(th))) r$thetaOut$setValues(key = colnames(th)[f], th[, f])
        }
        if (isTRUE(o$seOut) && !is.null(se) && r$seOut$isNotFilled()) {
            r$seOut$set(keys = colnames(th), titles = if (ncol(th) == 1) "SE_θ" else paste0("SE_", colnames(th)),
                descriptions = rep(paste0(sm, " 능력 추정 표준오차 (EduIRT)"), ncol(th)),
                measureTypes = rep("continuous", ncol(th)))
            r$seOut$setRowNums(rn)
            for (f in seq_len(ncol(th))) r$seOut$setValues(key = colnames(th)[f], se[, f])
        }
        if (o$sumTable) private$.sumtab(mod, uni && is.null(spec$specific))

        if (o$itemfit) private$.itemfit(mod, uni, hasNA)
        if (o$ld) private$.ld(mod, X)
        if (o$personfit || isTRUE(o$personList) || isTRUE(o$zhOut)) private$.personfit(mod, rn)

        if (nzchar(trimws(o$wald))) private$.wald(mod) else r$waldtab$setVisible(FALSE)
        if (o$boot) private$.boot(mod)
        if (o$areaInfo) private$.area(mod, nf)
        if (o$multiIdx) private$.mdisc(mod, nf)

        # ---------------- 그래프
        private$.plots(mod, X, nf, fn, items, th)
        if (o$plotEmp) private$.empData(mod, X, nf, items)

        # ---------------- 논문용 결과 (APA)
        private$.apaRun(function(cn) private$.apaEngine(cn, mod, X, spec, nf, fn, uni, th, se, poly, hasNA))
    },

    .m2 = function(mod, poly) {
        o <- self$options
        t2 <- self$results$m2tab
        type <- if (o$m2type == "auto") (if (poly) "C2" else "M2*") else o$m2type
        m <- try(suppressWarnings(mirt::M2(mod, type = type)), silent = TRUE)
        if (inherits(m, "try-error") && type != "C2") {
            m2 <- try(suppressWarnings(mirt::M2(mod, type = "C2")), silent = TRUE)
            if (!inherits(m2, "try-error")) {
                t2$setNote("c", paste0(type, "를 계산할 수 없어(자유도 부족 등) C2로 대신했습니다."))
                m <- m2; type <- "C2"
            }
        }
        if (inherits(m, "try-error")) {
            t2$setNote("e", paste0("제한정보 적합도를 계산할 수 없습니다: ", .irtErr(m)))
            return()
        }
        t2$getColumn("stat")$setTitle(type)
        g <- function(nm) if (nm %in% names(m)) as.numeric(m[[nm]][1]) else NA
        t2$setRow(rowNo = 1, values = list(stat = as.numeric(m[1, 1]), df = g("df"), p = g("p"),
            rmsea = g("RMSEA"), rmseaLo = g("RMSEA_5"), rmseaHi = g("RMSEA_95"), srmsr = g("SRMSR"),
            tli = g("TLI"), cfi = g("CFI")))
        t2$setNote("r", "RMSEA ≤ .05·SRMSR ≤ .05면 잘 맞는 편(Maydeu-Olivares & Joe, 2014). 결측이 있으면 계산되지 않을 수 있습니다.")
    },

    .pars = function(mod, uniIRT, itypes) {
        o <- self$options
        pt <- self$results$pars
        irt <- o$parType == "irt" && uniIRT
        cf <- if (irt) try(mirt::coef(mod, IRTpars = TRUE, printSE = TRUE), silent = TRUE) else NULL
        note <- NULL
        if (is.null(cf) || inherits(cf, "try-error")) {
            if (irt) note <- "일부 문항 모형은 IRT 모수화를 지원하지 않아 기울기-절편으로 표시합니다."
            if (o$parType == "irt" && !uniIRT) note <- "다차원·이중요인 모형은 기울기-절편(a, d)으로 표시합니다."
            irt <- FALSE
            cf <- mirt::coef(mod, printSE = TRUE)
        }
        ni <- mirt::extract.mirt(mod, "nitems")
        inames <- mirt::extract.mirt(mod, "itemnames")
        cf <- cf[seq_len(ni)]
        est <- lapply(cf, function(m) { m <- as.matrix(m); v <- m[1, ]; names(v) <- colnames(m); v })
        ses <- lapply(cf, function(m) { m <- as.matrix(m); if ("SE" %in% rownames(m)) { v <- m["SE", ]; names(v) <- colnames(m); v } else NULL })
        cols <- unique(unlist(lapply(est, names)))
        val <- function(lst, j, p) { v <- lst[[j]]; if (is.null(v) || !(p %in% names(v))) NA else as.numeric(v[[p]]) }
        allv <- function(p) vapply(seq_len(ni), function(j) val(est, j, p), 1)
        keep <- vapply(cols, function(p) {
            v <- allv(p)
            if (p %in% c("g") && all(v[!is.na(v)] == 0)) return(FALSE)
            if (p %in% c("u") && all(v[!is.na(v)] == 1)) return(FALSE)
            !all(is.na(v))
        }, TRUE)
        cols <- cols[keep]
        hasSE <- isTRUE(o$se) && any(!vapply(ses, is.null, TRUE))
        for (p in cols) {
            if (hasSE) {
                pt$addColumn(name = p, title = "추정값", type = "number", superTitle = p)
                pt$addColumn(name = paste0(p, "__se"), title = "SE", type = "number", superTitle = p)
            } else {
                pt$addColumn(name = p, title = p, type = "number")
            }
        }
        for (j in seq_len(ni)) {
            vals <- list(item = inames[j], itype = itypes[j])
            for (p in cols) {
                vals[[p]] <- val(est, j, p)
                if (hasSE) vals[[paste0(p, "__se")]] <- val(ses, j, p)
            }
            pt$addRow(rowKey = j, values = vals)
        }
        pt$setNote("p", if (irt)
            "IRT 모수: a = 변별도, b = 난이도(다분은 범주 경계 b1, b2, …), g = 추측도, u = 상한. 척도 θ ~ N(0, 1)."
            else "기울기-절편 모수: a1, a2, … = 요인별 기울기, d = 절편(다분은 d1, d2, …). 쉬운 문항일수록 d가 큼.")
        if (!is.null(note)) pt$setNote("n", note)
    },

    .loadings = function(mod, rot, nf, fn) {
        s <- try(suppressMessages(mirt::summary(mod, rotate = rot, verbose = FALSE)), silent = TRUE)
        if (inherits(s, "try-error")) {
            self$results$load$setNote("e", paste0("요인부하량을 계산할 수 없습니다: ", .irtErr(s)))
            return()
        }
        L <- as.matrix(s$rotF)
        lt <- self$results$load
        for (f in seq_len(ncol(L))) lt$addColumn(name = paste0("f", f), title = colnames(L)[f], type = "number")
        lt$addColumn(name = "h2", title = "h²", type = "number")
        for (i in seq_len(nrow(L))) {
            vals <- list(item = rownames(L)[i], h2 = as.numeric(s$h2[i]))
            for (f in seq_len(ncol(L))) vals[[paste0("f", f)]] <- L[i, f]
            lt$addRow(rowKey = i, values = vals)
        }
        lt$setNote("n", paste0("문항 응답을 연속 잠재 반응의 범주화로 본 표준화 부하량(정규 오자이브 근사)",
            if (rot != "none") paste0(", ", rot, " 회전") else "", "."))
        ft <- self$results$fcor
        if (ncol(L) > 1 && !is.null(s$fcor)) {
            Fc <- as.matrix(s$fcor)
            for (f in seq_len(ncol(Fc))) ft$addColumn(name = paste0("f", f), title = colnames(L)[f], type = "number")
            for (i in seq_len(nrow(Fc))) {
                vals <- list(f = colnames(L)[i])
                for (f in seq_len(ncol(Fc))) vals[[paste0("f", f)]] <- Fc[i, f]
                ft$addRow(rowKey = i, values = vals)
            }
        } else {
            ft$setVisible(FALSE)
        }
    },

    .gpars = function(mod) {
        cf <- mirt::coef(mod, printSE = TRUE)
        gp <- as.matrix(cf$GroupPars)
        tb <- self$results$gpars
        for (k in seq_len(ncol(gp)))
            tb$addRow(rowKey = k, values = list(par = colnames(gp)[k], est = gp[1, k],
                se = if ("SE" %in% rownames(gp)) gp["SE", k] else NA))
        tb$setNote("n", "MEAN_k = k번째 요인의 평균, COV_kl = 요인 공분산(COV_kk는 분산). 식별을 위해 고정된 값은 SE가 없습니다.")
    },

    .rel = function(mod, fs, uniIRT, fn) {
        tb <- self$results$rel
        mr <- if (uniIRT) .irtNum(mirt::marginal_rxx(mod)) else NA
        er <- rep(NA, length(fn))
        if (!is.null(fs) && any(grepl("^SE_", colnames(fs)))) {
            e <- try(mirt::empirical_rxx(fs), silent = TRUE)
            if (!inherits(e, "try-error")) er[seq_along(e)] <- as.numeric(e)
        }
        for (f in seq_along(fn))
            tb$addRow(rowKey = f, values = list(f = fn[f], marg = if (f == 1) mr else NA, emp = er[f]))
        tb$setNote("n", paste0("주변 신뢰도: 능력 분포 전체에 대한 기대 신뢰도(일차원만). ",
            "경험적 신뢰도: 능력 추정값의 분산 / (분산 + 평균 오차분산), 선택한 능력 추정 방법 기준."))
    },

    .sumtab = function(mod, uniIRT) {
        tb <- self$results$sumtab
        if (!uniIRT) { tb$setNote("e", "합산점수 변환표는 일차원 모형에서만 만듭니다."); return() }
        s <- try(suppressMessages(suppressWarnings(mirt::fscores(mod, method = "EAPsum", full.scores = FALSE,
            verbose = FALSE))), silent = TRUE)
        if (inherits(s, "try-error")) { tb$setNote("e", paste0("변환표를 만들 수 없습니다: ", .irtErr(s))); return() }
        s <- as.data.frame(s)
        for (i in seq_len(nrow(s)))
            tb$addRow(rowKey = i, values = list(sum = s[i, 1], theta = s[i, 2], se = s[i, 3],
                obs = if ("observed" %in% names(s)) s$observed[i] else NA,
                exp = if ("expected" %in% names(s)) s$expected[i] else NA))
        fit <- attr(s, "fit")
        tb$setNote("n", paste0("합산점수마다 EAP θ(Thissen 외, 1995).",
            if (!is.null(fit)) paste0(" 관찰·기대 빈도 χ²(", fit$df, ") = ", .fmt(fit$X2), ", p = ", .fmt(fit$p.X2, 3), ".") else ""))
    },

    .itemfit = function(mod, uni, hasNA) {
        o <- self$options
        tb <- self$results$ifit
        stats <- o$fitStats
        if (length(stats) == 0) { tb$setNote("e", "문항 적합도 통계를 하나 이상 고르세요."); return() }
        res <- NULL
        bad <- character()
        for (s in stats) {
            if (s %in% c("X2", "G2") && !uni) { bad <- c(bad, paste0(s, "(일차원만)")); next }
            f <- try(suppressMessages(suppressWarnings(mirt::itemfit(mod, fit_stats = s, p.adjust = o$padjust,
                na.rm = hasNA))), silent = TRUE)
            if (inherits(f, "try-error")) { bad <- c(bad, s); next }
            f <- as.data.frame(f)
            res <- if (is.null(res)) f else merge(res, f, by = "item", sort = FALSE)
        }
        if (is.null(res)) { tb$setNote("e", paste0("문항 적합도를 계산할 수 없습니다: ", paste(bad, collapse = ", "))); return() }
        group <- function(cn) {
            for (s in c("S_X2", "PV_Q1", "X2", "G2")) if (grepl(paste0("\\.", s, "$"), cn) || cn == s) return(s)
            if (cn %in% c("outfit", "z.outfit", "infit", "z.infit")) return("infit")
            if (cn == "Zh") return("Zh")
            ""
        }
        sup <- c(S_X2 = "S-X²", PV_Q1 = "PV-Q1", X2 = "X²", G2 = "G²", infit = "infit·outfit", Zh = "Zh")
        cols <- setdiff(names(res), "item")
        for (cn in cols) {
            g <- group(cn)
            ttl <- sub("\\..*$", "", cn)
            ttl <- switch(ttl, S_X2 = "S-X²", X2 = "χ²", G2 = "G²", PV_Q1 = "Q1", z = sub("^z\\.", "z ", cn), ttl)
            if (cn %in% c("outfit", "infit")) ttl <- paste0(cn, " MNSQ")
            nm <- gsub("[^A-Za-z0-9]", "_", cn)
            tb$addColumn(name = nm, title = ttl, type = if (grepl("^df", cn)) "integer" else "number",
                format = if (grepl("^p\\.", cn)) "zto,pvalue" else "", superTitle = if (nzchar(g)) sup[[g]] else NULL)
        }
        for (i in seq_len(nrow(res))) {
            vals <- list(item = as.character(res$item[i]))
            for (cn in cols) vals[[gsub("[^A-Za-z0-9]", "_", cn)]] <- as.numeric(res[[cn]][i])
            tb$addRow(rowKey = i, values = vals)
        }
        notes <- c(if (o$padjust != "none") paste0("p값은 ", o$padjust, " 보정."),
                   if (hasNA) "결측이 있는 사례는 적합도 계산에서 뺐습니다(na.rm).",
                   if ("infit" %in% stats) "infit·outfit MNSQ는 0.5~1.5가 흔히 쓰는 허용 범위(Rasch 모형 기준).",
                   if ("Zh" %in% stats) "Zh < −1.96이면 반응 패턴이 모형과 어긋남.",
                   if (length(bad) > 0) paste0("계산하지 못한 통계: ", paste(bad, collapse = ", "), "."))
        if (length(notes) > 0) tb$setNote("n", paste(notes, collapse = " "))
    },

    .ld = function(mod, X) {
        o <- self$options
        tb <- self$results$ldtab
        k <- ncol(X)
        cut <- o$ldCut
        if (o$ldType == "Q3") {
            Q <- try(suppressMessages(mirt::residuals(mod, type = "Q3", verbose = FALSE)), silent = TRUE)
            if (inherits(Q, "try-error")) { tb$setNote("e", paste0("Q3를 계산할 수 없습니다: ", .irtErr(Q))); return() }
            Q <- as.matrix(Q)
            tb$getColumn("val")$setTitle("Q3")
            tb$getColumn("x2")$setVisible(FALSE)
            tb$getColumn("p")$setVisible(FALSE)
            v <- Q[upper.tri(Q)]
            idx <- which(upper.tri(Q), arr.ind = TRUE)
            ord <- order(-abs(v))
            n <- 0
            for (w in ord) {
                if (abs(v[w]) < cut) break
                n <- n + 1
                tb$addRow(rowKey = n, values = list(i1 = names(X)[idx[w, 1]], i2 = names(X)[idx[w, 2]], val = v[w]))
            }
            tb$setNote("n", paste0("Yen의 Q3 (잔차 상관). |Q3| ≥ ", cut, "인 쌍만 표시(", n, "쌍). 전체 평균 ",
                .fmt(mean(v), 3), ", 최댓값 ", .fmt(max(v), 3), ". 평균보다 0.2 이상 크면 지역 의존을 의심(Christensen 외, 2017)."))
        } else {
            L <- try(suppressMessages(mirt::residuals(mod, type = "LD", verbose = FALSE)), silent = TRUE)
            if (inherits(L, "try-error")) { tb$setNote("e", paste0("LD를 계산할 수 없습니다: ", .irtErr(L))); return() }
            L <- as.matrix(L)
            tb$getColumn("val")$setTitle("Cramér V")
            ncat <- vapply(X, function(x) length(unique(stats::na.omit(x))), 1L)
            idx <- which(upper.tri(L), arr.ind = TRUE)
            V <- L[idx]
            X2 <- L[idx[, c(2, 1), drop = FALSE]]
            dfs <- (ncat[idx[, 1]] - 1) * (ncat[idx[, 2]] - 1)
            ord <- order(-abs(V))
            n <- 0
            for (w in ord) {
                if (abs(V[w]) < cut) break
                n <- n + 1
                tb$addRow(rowKey = n, values = list(i1 = names(X)[idx[w, 1]], i2 = names(X)[idx[w, 2]], val = V[w],
                    x2 = X2[w], p = stats::pchisq(X2[w], dfs[w], lower.tail = FALSE)))
            }
            tb$setNote("n", paste0("Chen & Thissen(1997) LD χ²와 부호 있는 Cramér V. |V| ≥ ", cut, "인 쌍만 표시(", n, "쌍)."))
        }
        if (n == 0) tb$setNote("z", "기준 이상인 문항 쌍이 없습니다.")
    },

    .personfit = function(mod, rn) {
        o <- self$options
        pf <- try(suppressMessages(suppressWarnings(mirt::personfit(mod, method = if (o$scoreMethod %in% c("EAP", "MAP", "ML", "WLE")) o$scoreMethod else "EAP"))), silent = TRUE)
        if (inherits(pf, "try-error") || is.null(pf$Zh))
            pf <- try(suppressMessages(suppressWarnings(mirt::personfit(mod))), silent = TRUE)
        tb <- self$results$pfit
        if (inherits(pf, "try-error")) { tb$setNote("e", paste0("피험자 적합도를 계산할 수 없습니다: ", .irtErr(pf))); return() }
        z <- pf$Zh
        z[!is.finite(z)] <- NA
        gv <- function(nm) if (!is.null(pf[[nm]])) { v <- pf[[nm]]; v[!is.finite(v)] <- NA; v } else rep(NA_real_, length(z))
        outf <- gv("outfit"); inf <- gv("infit")
        if (o$personfit) {
            rows <- list(c("Zh 평균", mean(z, na.rm = TRUE)), c("Zh 표준편차", stats::sd(z, na.rm = TRUE)),
                c("Zh 최솟값", min(z, na.rm = TRUE)), c("Zh < −1.96 (명)", sum(z < -1.96, na.rm = TRUE)),
                c("Zh < −1.96 (%)", 100 * mean(z < -1.96, na.rm = TRUE)))
            if (any(!is.na(outf)))
                rows <- c(rows, list(c("outfit 평균", mean(outf, na.rm = TRUE)), c("infit 평균", mean(inf, na.rm = TRUE)),
                    c("outfit > 1.5 (명)", sum(outf > 1.5, na.rm = TRUE)), c("outfit < 0.5 (명)", sum(outf < 0.5, na.rm = TRUE))))
            for (i in seq_along(rows)) tb$addRow(rowKey = i, values = list(stat = rows[[i]][1], value = as.numeric(rows[[i]][2])))
            tb$setNote("n", paste0("Zh(lz): Drasgow 외(1985)의 표준화 로그우도, 크게 음수면 모형으로 설명되지 않는 반응 패턴(부주의·추측·부정행위·속도). ",
                "outfit·infit(평균제곱): 1에서 크면 예상 밖 응답(outfit은 쉬운 문항 틀림·어려운 문항 맞힘에 민감), 0.5보다 작으면 지나치게 예측 가능한 패턴."))
        }
        if (isTRUE(o$personList)) {
            pl <- self$results$pflag
            X <- mirt::extract.mirt(mod, "data")
            th <- try(as.numeric(mirt::fscores(mod, method = "EAP", verbose = FALSE)[, 1]), silent = TRUE)
            if (inherits(th, "try-error")) th <- rep(NA_real_, length(z))
            ord <- order(z, na.last = NA)
            ord <- ord[seq_len(min(length(ord), o$personN))]
            for (k in seq_along(ord)) {
                i <- ord[k]
                pl$addRow(rowKey = k, values = list(row = as.integer(rn[i]), sum = sum(X[i, ], na.rm = TRUE),
                    nresp = sum(!is.na(X[i, ])), theta = th[i], zh = z[i], outfit = outf[i], infit = inf[i]))
            }
            pl$setNote("n", paste0("Zh가 낮은 순서로 ", length(ord), "명. '행'은 jamovi 자료의 행 번호. θ는 EAP. ",
                "목록은 의심 사례를 살펴보라는 신호이지 자동으로 지울 근거가 아닙니다 — 응답지를 확인하고, 제외한다면 제외 전후 결과를 함께 보고하세요."))
        }
        if (isTRUE(o$zhOut) && self$results$zhOut$isNotFilled()) {
            self$results$zhOut$setRowNums(rn)
            self$results$zhOut$setValues(z)
        }
    },

    .missTab = function(X) {
        tb <- self$results$misstab
        if (!anyNA(X)) { tb$setNote("z", "결측 응답이 없습니다."); return() }
        k <- .irtMissKind(X)
        for (j in seq_len(ncol(X)))
            tb$addRow(rowKey = j, values = list(item = names(X)[j], n = sum(!is.na(X[[j]])), omit = sum(k$omit[, j]),
                nr = sum(k$nr[, j]), pct = 100 * mean(is.na(X[[j]]))))
        tb$setNote("n", paste0("미도달 = 마지막 응답 뒤로 이어진 빈칸(시간 부족 등), 생략 = 그 앞의 빈칸(건너뜀). ",
            "생략을 오답으로, 미도달을 결측으로 두는 처리가 대규모 평가에서 흔합니다(예: 생략 = 0점, 미도달 = 결측)."))
    },


    # ---------------- Wald 검정: "item_01.a1 = item_02.a1; item_03.d = 0; 2*item_04.a1 - item_05.a1 = 0"
    .wald = function(mod) {
        tb <- self$results$waldtab
        v <- mirt::mod2values(mod)
        est <- v[v$est, , drop = FALSE]
        est <- est[order(est$parnum), , drop = FALSE]
        keyn <- paste0(ifelse(est$item == "GROUP", "GROUP", est$item), ".", est$name)
        eqs <- trimws(strsplit(gsub("\n", ";", self$options$wald), ";", fixed = TRUE)[[1]])
        eqs <- eqs[nzchar(eqs)]
        Ls <- list(); Cs <- numeric(); labs <- character(); bad <- character()
        parseSide <- function(s) {
            s <- gsub("\\s+", "", s)
            if (!grepl("^[+-]", s)) s <- paste0("+", s)
            terms <- regmatches(s, gregexpr("[+-][^+-]+", s))[[1]]
            row <- numeric(nrow(est)); const <- 0
            for (tm in terms) {
                sg <- if (substr(tm, 1, 1) == "-") -1 else 1
                body <- substr(tm, 2, nchar(tm))
                cf <- 1
                if (grepl("\\*", body)) { pr <- strsplit(body, "*", fixed = TRUE)[[1]]; cf <- as.numeric(pr[1]); body <- pr[2] }
                num <- suppressWarnings(as.numeric(body))
                if (!is.na(num)) { const <- const + sg * cf * num; next }
                j <- match(body, keyn)
                if (is.na(j) || is.na(cf)) return(NULL)
                row[j] <- row[j] + sg * cf
            }
            list(row = row, const = const)
        }
        for (e in eqs) {
            sides <- strsplit(e, "=", fixed = TRUE)[[1]]
            if (length(sides) != 2) { bad <- c(bad, e); next }
            l <- parseSide(sides[1]); rr <- parseSide(sides[2])
            if (is.null(l) || is.null(rr)) { bad <- c(bad, e); next }
            Ls[[length(Ls) + 1]] <- l$row - rr$row
            Cs <- c(Cs, rr$const - l$const)
            labs <- c(labs, e)
        }
        if (length(bad) > 0)
            tb$setNote("b", paste0("해석하지 못한 제약(자유 모수 이름은 '문항이름.모수', 예: item_01.a1, item_01.d, GROUP.COV_11 — 고정된 모수는 쓸 수 없음): ",
                paste(bad, collapse = " ; ")))
        if (length(Ls) == 0) return()
        L <- do.call(rbind, Ls)
        res <- function(Lm, Cm) {
            w <- try(mirt::wald(mod, Lm, Cm), silent = TRUE)
            if (inherits(w, "try-error")) return(NULL)
            w <- as.data.frame(w)
            list(w = as.numeric(w$W[1]), df = as.numeric(w$df[1]), p = as.numeric(w$p[1]))
        }
        k <- 0
        if (length(Ls) > 1) {
            a <- res(L, Cs)
            if (!is.null(a)) { k <- k + 1; tb$addRow(rowKey = k, values = c(list(test = "전체 (동시 검정)"), a)) }
        }
        for (i in seq_along(Ls)) {
            a <- res(L[i, , drop = FALSE], Cs[i])
            k <- k + 1
            tb$addRow(rowKey = k, values = c(list(test = labs[i]), if (is.null(a)) list() else a))
        }
        tb$setNote("n", "Wald χ² 검정(H0: 제약식 성립). 모수는 기울기-절편 표기(a1, a2, d, d1, …, g, u)로 쓴다. SE는 자동으로 계산한다.")
    },

    # ---------------- 부트스트랩 (결과 state에 저장)
    .boot = function(mod) {
        o <- self$options
        tb <- self$results$boottab
        st <- tb$state
        if (is.null(st)) {
            set.seed(20261205)
            b <- try(suppressMessages(suppressWarnings(mirt::boot.mirt(mod, R = o$bootR))), silent = TRUE)
            if (inherits(b, "try-error")) { tb$setNote("e", paste0("부트스트랩을 할 수 없습니다: ", .irtErr(b))); return() }
            st <- list(t0 = b$t0, t = b$t)
            tb$setState(st)
        }
        v <- mirt::mod2values(mod)
        est <- v[v$est, , drop = FALSE]
        est <- est[order(est$parnum), , drop = FALSE]
        np <- min(length(st$t0), nrow(est))
        for (i in seq_len(np)) {
            x <- st$t[, i]; x <- x[is.finite(x)]
            tb$addRow(rowKey = i, values = list(item = est$item[i], par = est$name[i], est = as.numeric(st$t0[i]),
                se = stats::sd(x), lo = as.numeric(stats::quantile(x, .025)), hi = as.numeric(stats::quantile(x, .975))))
        }
        tb$setNote("n", paste0("재표집(비모수) 부트스트랩 ", o$bootR, "회(boot.mirt). 기울기-절편 표기. ",
            "반복 수를 바꾸거나 모형을 바꾸기 전까지는 결과를 다시 계산하지 않습니다."))
    },

    .area = function(mod, nf) {
        o <- self$options
        tb <- self$results$areatab
        if (nf > 1) { tb$setNote("e", "구간 정보량은 일차원 모형에서만 계산합니다."); return() }
        if (o$areaHi <= o$areaLo) { tb$setNote("e", "구간 상한이 하한보다 커야 합니다."); return() }
        lim <- c(o$areaLo, o$areaHi)
        tot <- try(mirt::areainfo(mod, lim), silent = TRUE)
        if (inherits(tot, "try-error")) { tb$setNote("e", paste0("계산할 수 없습니다: ", .irtErr(tot))); return() }
        tb$addRow(rowKey = 0, values = list(item = "검사 전체", info = tot$Info, total = tot$TotalInfo, prop = tot$Proportion))
        nm <- mirt::extract.mirt(mod, "itemnames")
        for (j in seq_along(nm)) {
            a <- try(mirt::areainfo(mod, lim, which.items = j), silent = TRUE)
            if (inherits(a, "try-error")) next
            tb$addRow(rowKey = j, values = list(item = nm[j], info = a$Info, total = a$TotalInfo, prop = a$Proportion))
        }
        tb$setNote("n", paste0("θ ", o$areaLo, " ~ ", o$areaHi, " 구간의 정보함수 아래 넓이와 전체(−∞ ~ ∞) 대비 비율."))
    },

    .mdisc = function(mod, nf) {
        tb <- self$results$mdtab
        if (nf == 1) { tb$setNote("e", "MDISC·MDIFF는 다차원 모형의 지수입니다(일차원이면 a·b와 같음)."); return() }
        md <- try(mirt::MDISC(mod), silent = TRUE)
        mf <- try(as.matrix(mirt::MDIFF(mod)), silent = TRUE)
        if (inherits(md, "try-error")) { tb$setNote("e", paste0("계산할 수 없습니다: ", .irtErr(md))); return() }
        if (!inherits(mf, "try-error"))
            for (c in seq_len(ncol(mf))) tb$addColumn(name = paste0("mdiff", c), title = if (ncol(mf) == 1) "MDIFF" else paste0("MDIFF ", c), type = "number")
        nm <- mirt::extract.mirt(mod, "itemnames")
        for (j in seq_along(nm)) {
            vals <- list(item = nm[j], mdisc = as.numeric(md[j]))
            if (!inherits(mf, "try-error")) for (c in seq_len(ncol(mf))) vals[[paste0("mdiff", c)]] <- mf[j, c]
            tb$addRow(rowKey = j, values = vals)
        }
        tb$setNote("n", "Reckase(2009): MDISC = 다차원 변별도(기울기 벡터의 길이), MDIFF = 다차원 난이도(가장 변별력이 큰 방향의 위치).")
    },

    # ---------------- 경험적 문항특성곡선 자료 (일차원: EAP θ 분위 구간별 관찰 평균 vs 모형 기대점수)
    .empData = function(mod, X, nf, items) {
        o <- self$options
        r <- self$results
        if (nf > 1) {
            for (v in items) r$itemEmp$get(key = v)$setVisible(FALSE)
            return()
        }
        th <- try(mirt::fscores(mod, method = "EAP", verbose = FALSE)[, 1], silent = TRUE)
        if (inherits(th, "try-error")) return()
        br <- unique(stats::quantile(th, seq(0, 1, length.out = o$empBins + 1)))
        bin <- cut(th, br, include.lowest = TRUE)
        Th <- matrix(seq(-4, 4, length.out = 161))
        for (j in seq_along(items)) {
            x <- X[[j]]
            mn <- min(x, na.rm = TRUE)
            obs <- data.frame(theta = tapply(th, bin, mean), y = tapply(x - mn, bin, mean, na.rm = TRUE),
                n = tapply(!is.na(x), bin, sum))
            sdv <- tapply(x - mn, bin, stats::sd, na.rm = TRUE)
            obs$lo <- obs$y - 1.96 * sdv / sqrt(obs$n); obs$hi <- obs$y + 1.96 * sdv / sqrt(obs$n)
            ei <- mirt::extract.item(mod, j)
            mdl <- data.frame(theta = Th[, 1], y = mirt::expected.item(ei, Th, min = 0))
            r$itemEmp$get(key = items[j])$setState(list(obs = obs, mdl = mdl, maxs = max(x, na.rm = TRUE) - mn))
        }
    },

    .plotItemEmp = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        p <- ggplot2::ggplot() +
            ggplot2::geom_line(data = s$mdl, ggplot2::aes(theta, y), linewidth = 1) +
            ggplot2::geom_errorbar(data = s$obs, ggplot2::aes(theta, ymin = lo, ymax = hi), width = 0.08, colour = "grey40") +
            ggplot2::geom_point(data = s$obs, ggplot2::aes(theta, y), size = 2.2, shape = 21, fill = "white") +
            ggplot2::coord_cartesian(ylim = c(0, s$maxs)) +
            ggplot2::labs(x = expression(theta ~ "(EAP)"), y = if (s$maxs == 1) "Proportion correct" else "Mean item score",
                subtitle = "Line: model  ·  Points: observed (95% CI)") + ggtheme
        print(p)
        TRUE
    },

    # ---------------- 그래프 자료 만들기
    .plots = function(mod, X, nf, fn, items, th) {
        o <- self$options
        r <- self$results
        need <- o$plotTrace || o$plotInfo || o$plotItemScore || o$groupMode != "none" ||
            o$plotTif || o$plotTcc || o$plotRxx || o$plotTheta || o$plotWright
        if (!need) return()
        sl <- as.matrix(mirt::coef(mod, simplify = TRUE)$items)
        acol <- grep("^a[0-9]+$", colnames(sl))
        loads <- if (length(acol) == nf) abs(sl[, acol, drop = FALSE]) > 1e-8 else matrix(TRUE, ncol(X), nf)
        if (nf == 1) loads[] <- TRUE
        grids <- lapply(seq_len(nf), function(f) .irtGrid(nf, f))
        xs <- grids[[1]][, 1]
        if (nf > 1) xs <- seq(-4, 4, length.out = 161)
        mins <- vapply(X, function(x) min(x, na.rm = TRUE), 1)
        fac <- function(f) fn[f]

        itemData <- function(j, what) {
            ei <- mirt::extract.item(mod, j)
            out <- list()
            for (f in which(loads[j, ])) {
                Th <- grids[[f]]
                if (what == "trace") {
                    P <- mirt::probtrace(ei, Th)
                    if (ncol(P) == 2) {
                        out[[f]] <- data.frame(theta = xs, y = P[, 2], cat = "1", fac = fac(f))
                    } else {
                        cats <- sort(unique(stats::na.omit(X[[j]])))
                        lab <- if (length(cats) == ncol(P)) as.character(cats) else as.character(seq_len(ncol(P)) - 1)
                        out[[f]] <- do.call(rbind, lapply(seq_len(ncol(P)), function(cc)
                            data.frame(theta = xs, y = P[, cc], cat = lab[cc], fac = fac(f))))
                    }
                } else if (what == "info") {
                    out[[f]] <- data.frame(theta = xs, y = mirt::iteminfo(ei, Th, degrees = .irtDeg(nf, f)), fac = fac(f))
                } else {
                    out[[f]] <- data.frame(theta = xs, y = mirt::expected.item(ei, Th, min = mins[j]), fac = fac(f))
                }
            }
            do.call(rbind, out)
        }

        for (j in seq_along(items)) {
            v <- items[j]
            if (o$plotTrace) {
                d <- itemData(j, "trace")
                r$itemTrace$get(key = v)$setState(list(d = d, poly = length(unique(d$cat)) > 1))
            }
            if (o$plotInfo) r$itemInfo$get(key = v)$setState(list(d = itemData(j, "info"), ylab = "Information"))
            if (o$plotItemScore) r$itemScore$get(key = v)$setState(list(d = itemData(j, "score"), ylab = "Expected item score"))
        }

        gr <- private$.groupList(items)
        for (i in seq_along(gr)) {
            key <- paste0("g", i)
            tr <- list(); inf <- list()
            for (v in gr[[i]]) {
                j <- match(v, items)
                ei <- mirt::extract.item(mod, j)
                for (f in which(loads[j, ])) {
                    Th <- grids[[f]]
                    P <- mirt::probtrace(ei, Th)
                    y <- if (ncol(P) == 2) P[, 2] else mirt::expected.item(ei, Th, min = mins[j])
                    tr[[length(tr) + 1]] <- data.frame(theta = xs, y = y, item = v, fac = fac(f))
                    inf[[length(inf) + 1]] <- data.frame(theta = xs, y = mirt::iteminfo(ei, Th, degrees = .irtDeg(nf, f)),
                        item = v, fac = fac(f))
                }
            }
            poly <- any(vapply(gr[[i]], function(v) length(unique(stats::na.omit(X[[v]]))) > 2, TRUE))
            if (o$groupTrace)
                r$groupTrace$get(key = key)$setState(list(d = do.call(rbind, tr),
                    ylab = if (poly) "Expected item score" else "P(θ)", prob = !poly))
            if (o$groupInfo)
                r$groupInfo$get(key = key)$setState(list(d = do.call(rbind, inf), ylab = "Information", prob = FALSE))
        }

        vars <- rep(1, nf)
        gp <- try(mirt::coef(mod, simplify = TRUE)$cov, silent = TRUE)
        if (!inherits(gp, "try-error") && !is.null(gp)) vars <- diag(as.matrix(gp))
        if (o$plotTif || o$plotRxx || o$plotTcc) {
            ti <- list(); tc <- list()
            for (f in seq_len(nf)) {
                I <- mirt::testinfo(mod, grids[[f]], degrees = .irtDeg(nf, f))
                ti[[f]] <- data.frame(theta = xs, info = I, rxx = vars[f] * I / (vars[f] * I + 1), fac = fac(f))
                if (o$plotTcc) tc[[f]] <- data.frame(theta = xs, y = mirt::expected.test(mod, grids[[f]]), fac = fac(f))
            }
            ti <- do.call(rbind, ti)
            if (o$plotTif) r$tif$setState(list(d = ti))
            if (o$plotRxx) r$rxx$setState(list(d = ti))
            if (o$plotTcc) r$tcc$setState(list(d = do.call(rbind, tc), max = sum(vapply(X, function(x) max(x, na.rm = TRUE) - min(x, na.rm = TRUE), 1))))
        }
        if (o$plotTheta && !is.null(th))
            r$thetaHist$setState(list(d = data.frame(theta = as.vector(th),
                fac = rep(colnames(th), each = nrow(th)))[!is.na(as.vector(th)), ], meth = o$scoreMethod))
        if (o$plotWright) {
            if (nf > 1 || is.null(th)) {
                r$wright$setVisible(FALSE)
            } else {
                cf <- try(mirt::coef(mod, IRTpars = TRUE, simplify = TRUE)$items, silent = TRUE)
                if (inherits(cf, "try-error")) {
                    cf <- mirt::coef(mod, simplify = TRUE)$items
                    dc <- grep("^d[0-9]*$", colnames(cf))
                    B <- -cf[, dc, drop = FALSE] / cf[, "a1"]
                } else {
                    B <- cf[, grep("^b[0-9]*$", colnames(cf)), drop = FALSE]
                }
                loc <- do.call(rbind, lapply(seq_len(nrow(B)), function(i) {
                    b <- B[i, ]; b <- b[is.finite(b)]
                    if (length(b) == 0) return(NULL)
                    data.frame(item = rownames(B)[i], b = as.numeric(b),
                        lab = if (length(b) > 1) paste0(rownames(B)[i], ".", seq_along(b)) else rownames(B)[i])
                }))
                r$wright$setState(list(th = stats::na.omit(th[, 1]), loc = loc))
            }
        }
    },

    # ---------------- 그래프 그리기
    .plotItemTrace = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        d <- s$d
        if (s$poly) {
            d$cat <- factor(d$cat, levels = unique(d$cat))
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, y, colour = cat, linetype = cat)) +
                ggplot2::geom_line(linewidth = 0.9) + .irtLineScales(nlevels(d$cat)) +
                ggplot2::labs(colour = "Category", linetype = "Category", y = "P(X = k | θ)")
        } else {
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, y)) + ggplot2::geom_line(linewidth = 1) +
                ggplot2::labs(y = "P(X = 1 | θ)")
        }
        p <- p + ggplot2::coord_cartesian(ylim = c(0, 1)) + ggplot2::labs(x = expression(theta)) + .irtFacet(d) + ggtheme
        print(p)
        TRUE
    },

    .plotItemInfo = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        p <- ggplot2::ggplot(s$d, ggplot2::aes(theta, y)) + ggplot2::geom_line(linewidth = 1) +
            ggplot2::labs(x = expression(theta), y = s$ylab) + .irtFacet(s$d) + ggtheme
        print(p)
        TRUE
    },

    .plotItemScore = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        p <- ggplot2::ggplot(s$d, ggplot2::aes(theta, y)) + ggplot2::geom_line(linewidth = 1) +
            ggplot2::labs(x = expression(theta), y = s$ylab) + .irtFacet(s$d) + ggtheme
        print(p)
        TRUE
    },

    .plotGroup = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        d <- s$d
        d$item <- factor(d$item, levels = unique(d$item))
        p <- ggplot2::ggplot(d, ggplot2::aes(theta, y, colour = item, linetype = item)) +
            ggplot2::geom_line(linewidth = 0.9) + .irtLineScales(nlevels(d$item)) +
            ggplot2::labs(x = expression(theta), y = s$ylab, colour = "Item", linetype = "Item") + .irtFacet(d)
        if (isTRUE(s$prob)) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
        print(p + ggtheme)
        TRUE
    },

    .plotTif = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        d <- s$d
        d$se <- 1 / sqrt(d$info)
        k <- max(d$info) / max(d$se[abs(d$theta) <= 3])
        p <- ggplot2::ggplot(d, ggplot2::aes(theta)) +
            ggplot2::geom_line(ggplot2::aes(y = info, linetype = "Information"), linewidth = 1) +
            ggplot2::geom_line(ggplot2::aes(y = se * k, linetype = "SE"), linewidth = 0.8) +
            ggplot2::scale_y_continuous(name = "Test information", sec.axis = ggplot2::sec_axis(~ . / k, name = "SE = 1/sqrt(I)")) +
            ggplot2::scale_linetype_manual(values = c(Information = "solid", SE = "dashed"), name = NULL) +
            ggplot2::coord_cartesian(xlim = c(-3.5, 3.5), ylim = c(0, max(d$info) * 1.05)) +
            ggplot2::labs(x = expression(theta)) + .irtFacet(d) + ggtheme
        print(p)
        TRUE
    },

    .plotTcc = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        p <- ggplot2::ggplot(s$d, ggplot2::aes(theta, y)) + ggplot2::geom_line(linewidth = 1) +
            ggplot2::labs(x = expression(theta), y = "Expected total score") + .irtFacet(s$d) + ggtheme
        print(p)
        TRUE
    },

    .plotRxx = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        p <- ggplot2::ggplot(s$d, ggplot2::aes(theta, rxx)) + ggplot2::geom_line(linewidth = 1) +
            ggplot2::geom_hline(yintercept = c(0.7, 0.8, 0.9), linetype = "dotted", colour = "grey50") +
            ggplot2::coord_cartesian(ylim = c(0, 1)) +
            ggplot2::labs(x = expression(theta), y = expression(r[xx](theta))) + .irtFacet(s$d) + ggtheme
        print(p)
        TRUE
    },

    .plotThetaHist = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        p <- ggplot2::ggplot(s$d, ggplot2::aes(theta)) +
            ggplot2::geom_histogram(bins = 30, fill = "grey70", colour = "grey30") +
            ggplot2::labs(x = bquote(theta ~ "(" * .(s$meth) * ")"), y = "Count") + .irtFacet(s$d) + ggtheme
        print(p)
        TRUE
    },

    .plotWright = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        h <- graphics::hist(s$th, breaks = seq(floor(min(c(s$th, s$loc$b), na.rm = TRUE) * 4) / 4 - 0.25,
            ceiling(max(c(s$th, s$loc$b), na.rm = TRUE) * 4) / 4 + 0.25, by = 0.25), plot = FALSE)
        pd <- data.frame(x = h$mids, n = h$counts / max(h$counts))
        loc <- s$loc[order(s$loc$b), ]
        bin <- cut(loc$b, breaks = h$breaks, include.lowest = TRUE)
        loc$y <- -0.12 * stats::ave(seq_along(bin), bin, FUN = seq_along)
        p <- ggplot2::ggplot() +
            ggplot2::geom_col(data = pd, ggplot2::aes(x, n), width = 0.25, fill = "grey70", colour = "grey30") +
            ggplot2::geom_hline(yintercept = 0) +
            ggplot2::geom_point(data = loc, ggplot2::aes(b, y), shape = 18, size = 2) +
            ggplot2::geom_text(data = loc, ggplot2::aes(b, y, label = lab), size = 2.6, hjust = -0.15) +
            ggplot2::scale_y_continuous(breaks = NULL) +
            ggplot2::labs(x = expression(theta ~ "/ item location (b)"), y = NULL,
                subtitle = "Top: persons (theta)   Bottom: item locations (b / thresholds)") + ggtheme
        print(p)
        TRUE
    }
)
