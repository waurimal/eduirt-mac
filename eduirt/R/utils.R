# 공통 도우미 함수 (설치본에서 복원)

`.alpha` <- function (m) 
{
    m <- as.matrix(m)
    m <- m[stats::complete.cases(m), , drop = FALSE]
    k <- ncol(m)
    if (k < 2 || nrow(m) < 3) 
        return(NA_real_)
    vt <- stats::var(rowSums(m))
    if (is.na(vt) || vt == 0) 
        return(NA_real_)
    (k/(k - 1)) * (1 - sum(apply(m, 2, stats::var))/vt)
}

`.fmt` <- function (x, d = 2) 
formatC(x, format = "f", digits = d)

`.has` <- function (x) 
!is.null(x) && length(x) > 0 && !all(is.na(x)) && nchar(x[1]) > 0

`.itemPars` <- function (data, opts) 
{
    b <- .num(data[[opts$b]])
    n <- length(b)
    a <- if (.has(opts$a)) 
        .num(data[[opts$a]])
    else rep(1, n)
    c <- if (.has(opts$c)) 
        .num(data[[opts$c]])
    else rep(0, n)
    lab <- if (.has(opts$label)) 
        as.character(data[[opts$label]])
    else paste0("item_", seq_len(n))
    keep <- !is.na(b)
    a[is.na(a)] <- 1
    c[is.na(c)] <- 0
    data.frame(item = lab[keep], a = a[keep], b = b[keep], c = c[keep], stringsAsFactors = FALSE)
}

`.num` <- function (x) 
{
    if (is.factor(x)) {
        v <- suppressWarnings(as.numeric(as.character(x)))
        if (all(is.na(v[!is.na(x)]))) 
            v <- as.numeric(x)
        return(v)
    }
    suppressWarnings(as.numeric(x))
}

`.numdf` <- function (df) 
{
    out <- as.data.frame(lapply(df, .num))
    names(out) <- names(df)
    out
}

`.p3` <- function (theta, a, b, c, D = 1) 
c + (1 - c)/(1 + exp(-D * a * (theta - b)))

`.tcc` <- function (theta, a, b, c, D = 1) 
sum(.p3(theta, a, b, c, D))

`.thetaRP` <- function (a, b, c, rp, D = 1) 
{
    out <- b + log((rp - c)/(1 - rp))/(D * a)
    out[rp <= c] <- NA
    out
}

# 그래프 라벨 겹침 피하기: 값(y)이 gap보다 가까운 라벨은 옆 열로 보낸다. 열 번호(1, 2, ...)를 돌려준다.
`.irtStackCols` <- function (y, gap)
{
    col <- integer(length(y))
    last <- numeric(0)
    for (i in order(y)) {
        k <- which(last <= y[i] - gap)[1]
        if (is.na(k)) {
            last <- c(last, y[i])
            k <- length(last)
        }
        else last[k] <- y[i]
        col[i] <- k
    }
    col
}

# jamovi 2.7.41은 stats::as.formula에 보안 검사(jmvcore::validateSafeFormula)를 걸어 두는데,
# mirt의 MH-RM(mixedmirt)이 후보 분산을 고를 때 부르는 mirt:::update_cand.var가 lm(plogis(PAs) ~ CTVs)를 써서
# "Unsafe function 'plogis'"로 멈춘다. 보안 검사는 그대로 두고, 이 함수만 식을 쓰지 않는 같은 계산
# (plogis(PAs)를 CTVs에 단순 회귀 → 목표 수락률이 되는 CTV를 nlm으로 찾기)으로 잠시 바꿔 끼운다.
.updCandVarNoFormula <- function(PAs, CTVs, target = 0.5) {
    pick <- max(which(!is.na(PAs)))
    if (PAs[pick] < 0.4 & PAs[pick] > 0.3) return(CTVs[pick])
    if (PAs[pick] < 0.01) return(min(CTVs, na.rm = TRUE) / 10)
    if (PAs[pick] > 0.99) return(max(CTVs, na.rm = TRUE) * 5)
    if (length(unique(CTVs)) < 4L) return(CTVs[pick] * ifelse(PAs[pick] > 0.5, 1.1, 0.8))
    ok <- !is.na(PAs) & !is.na(CTVs)
    y <- stats::plogis(PAs[ok]); x <- CTVs[ok]
    b1 <- sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)
    b0 <- mean(y) - b1 * mean(x)
    fn <- function(v) (target - stats::qlogis(b0 + b1 * v))^2
    root <- stats::nlm(f = fn, p = CTVs[pick])$estimate
    if (root < 0) root <- min(CTVs, na.rm = TRUE) / 2
    root
}
.withMirtMH <- function(expr) {
    ns <- asNamespace("mirt")
    old <- get0("update_cand.var", envir = ns, inherits = FALSE)
    if (is.null(old)) return(expr)
    ok <- try({ unlockBinding("update_cand.var", ns); assign("update_cand.var", .updCandVarNoFormula, envir = ns); lockBinding("update_cand.var", ns) }, silent = TRUE)
    if (!inherits(ok, "try-error"))
        on.exit({ unlockBinding("update_cand.var", ns); assign("update_cand.var", old, envir = ns); lockBinding("update_cand.var", ns) }, add = TRUE)
    expr
}
