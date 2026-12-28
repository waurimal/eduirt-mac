# IRT 분석 (인터랙티브) — 요인 상자로 모형을 만든다. 추정·출력은 engine.R의 .irtPrivate.
irtintClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtintClass",
    inherit = irtintBase,
    private = c(.irtPrivate, .apaPrivate, .apaEnginePrivate, list(

        .boxes = function() {
            fs <- self$options$factors
            out <- list()
            for (i in seq_along(fs)) {
                v <- unlist(fs[[i]]$vars)
                if (length(v) == 0) next
                lab <- trimws(if (is.null(fs[[i]]$label)) "" else fs[[i]]$label)
                if (!nzchar(lab)) lab <- paste0("F", i)
                lab <- gsub("[^[:alnum:]_.]", "_", lab)
                if (grepl("^[0-9_.]", lab) || toupper(lab) %in% .MIRT_KEYWORDS) lab <- paste0("F_", lab)
                out[[length(out) + 1]] <- list(label = lab, vars = v)
            }
            labs <- make.unique(vapply(out, `[[`, "", "label"), sep = "_")
            for (i in seq_along(out)) out[[i]]$label <- labs[i]
            out
        },

        .items = function() unique(unlist(lapply(private$.boxes(), `[[`, "vars"))),

        .buildModel = function(X) {
            o <- self$options
            bx <- private$.boxes()
            nm <- names(X)
            if (o$structure == "efa") {
                return(list(model = as.integer(o$nfact), efa = TRUE, unidim = o$nfact == 1,
                    key = c("efa", o$nfact), desc = paste0("탐색적 ", o$nfact, "요인 (", o$rotate, " 회전, 요인 상자 구분은 무시)")))
            }
            if (o$structure == "bifactor") {
                if (length(bx) < 2)
                    stop("이중요인 모형은 특수요인 상자가 두 개 이상 필요합니다.")
                cnt <- table(unlist(lapply(bx, `[[`, "vars")))
                if (any(cnt > 1))
                    stop("이중요인 모형에서는 한 문항이 특수요인 하나에만 속해야 합니다: ",
                        paste(names(cnt)[cnt > 1], collapse = ", "))
                specific <- rep(NA_integer_, length(nm))
                for (i in seq_along(bx)) specific[match(bx[[i]]$vars, nm)] <- i
                tt <- trimws(gsub(";", "
", gsub("
", "", if (is.null(o$twoTier)) "" else o$twoTier), fixed = TRUE))
                rasch <- identical(o$itemtype, "Rasch")
                spDesc <- paste(vapply(bx, function(b) paste0(b$label, " ", length(b$vars)), ""), collapse = ", ")
                if (nzchar(tt)) {
                    m2 <- try(mirt::mirt.model(tt, itemnames = nm), silent = TRUE)
                    if (inherits(m2, "try-error")) stop("Two-tier 일반 요인 syntax를 해석할 수 없습니다: ", .irtErr(m2))
                    gf <- setdiff(as.character(m2$x[, 1]), .MIRT_KEYWORDS)
                    return(list(specific = specific, model2 = m2, unidim = FALSE, key = c("tt", specific, tt),
                        desc = paste0("Two-tier: 일반 요인 ", length(gf), "개(", paste(gf, collapse = ", "), ") + 특수요인 ", length(bx), "개 (", spDesc, ")"),
                        note = paste0("일반 요인은 입력한 syntax 이름, 특수요인은 S1, S2, … (요인 상자 순서). ",
                            if (rasch) "Rasch 문항 모형이므로 기울기 1 고정·요인 분산 추정 = Rasch testlet 모형." else "")))
                }
                return(list(specific = specific, unidim = FALSE, key = c("bf", specific),
                    desc = paste0(if (rasch) "Rasch testlet: 일반요인 G + testlet 요인 " else "이중요인: 일반요인 G + 특수요인 ", length(bx), "개 (", spDesc, ")"),
                    note = paste0("특수요인 이름은 S1, S2, … 순서로 요인 상자 순서와 같습니다.",
                        if (rasch) " Rasch 문항 모형이면 기울기를 1로 고정하고 testlet 요인 분산을 추정합니다(Rasch testlet 모형, Wang & Wilson, 2005). testlet 분산이 클수록 지문 안 문항 간 의존이 큼." else
                            " 특수요인 = 지문(testlet)으로 두면 testlet 효과 모형으로 읽을 수 있습니다.")))
            }
            lines <- vapply(bx, function(b) paste0(b$label, " = ", paste(match(b$vars, nm), collapse = ",")), "")
            if (length(bx) > 1 && isTRUE(o$factorCor))
                lines <- c(lines, paste0("COV = ", paste(vapply(bx, `[[`, "", "label"), collapse = "*")))
            txt <- paste(lines, collapse = "\n")
            m <- try(mirt::mirt.model(txt, itemnames = nm), silent = TRUE)
            if (inherits(m, "try-error"))
                stop("모형을 만들 수 없습니다: ", .irtErr(m))
            list(model = m, unidim = length(bx) == 1, key = c("cfa", txt),
                note = if (length(bx) > 1) "요인 상자에서는 한 문항이 한 요인에만 들어갑니다(다른 요인에 넣으면 원래 요인에서 빠짐). 교차 부하(한 문항이 여러 요인에 걸림)는 IRT 분석 (syntax)에서 지정하세요." else NULL,
                desc = if (length(bx) == 1) paste0("일차원 (", bx[[1]]$label, ")")
                       else paste0("확인적 ", length(bx), "요인: ",
                            paste(vapply(bx, function(b) paste0(b$label, " ", length(b$vars), "문항"), ""), collapse = ", "),
                            if (isTRUE(o$factorCor)) ", 요인 간 상관 추정" else ", 요인 간 상관 0으로 고정"))
        }
    ))
)
