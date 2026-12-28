# IRT 분석 (syntax) — mirt.model 문법으로 모형을 쓴다. 추정·출력은 engine.R의 .irtPrivate.
irtsynClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtsynClass",
    inherit = irtsynBase,
    private = c(.irtPrivate, .apaPrivate, .apaEnginePrivate, list(

        .items = function() unlist(self$options$items),

        .buildModel = function(X) {
            code <- if (is.null(self$options$code)) "" else self$options$code
            code <- gsub("\r", "", code)
            code <- gsub(";", "\n", code, fixed = TRUE)
            lines <- trimws(strsplit(code, "\n", fixed = TRUE)[[1]])
            lines <- sub("#.*$", "", lines)
            lines <- trimws(lines)
            lines <- lines[nzchar(lines)]
            if (length(lines) == 0)
                return(list(model = 1L, unidim = TRUE, key = "uni", desc = "일차원 (syntax 비어 있음)"))
            txt <- paste(lines, collapse = "\n")
            m <- try(mirt::mirt.model(txt, itemnames = names(X)), silent = TRUE)
            if (inherits(m, "try-error"))
                stop("syntax를 해석할 수 없습니다: ", .irtErr(m))
            types <- as.character(m$x[, 1])
            facs <- setdiff(types, .MIRT_KEYWORDS)
            list(model = m, unidim = length(facs) <= 1, key = c("syn", txt),
                desc = paste0("syntax 모형: ", length(facs), "요인 (", paste(facs, collapse = ", "), ")",
                    if (length(setdiff(types, facs)) > 0) paste0(" + ", paste(unique(setdiff(types, facs)), collapse = ", ")) else ""),
                # 논문용 결과 문단에 쓰는 설명: "요인 F1, F2의 2요인 구조(요인 간 공분산 추정)"
                apa = { kw <- unique(setdiff(types, facs))
                    kwt <- c(COV = "요인 간 공분산 추정", MEAN = "요인 평균 추정", CONSTRAIN = "집단 안 모수 동일 제약", CONSTRAINB = "집단 간 모수 동일 제약",
                        PRIOR = "모수 사전분포", FIXED = "고정 모수", START = "시작값 지정", LBOUND = "모수 하한", UBOUND = "모수 상한", FREE = "자유 모수")
                    ex <- unname(ifelse(kw %in% names(kwt), kwt[kw], kw))
                    paste0("요인 ", paste(facs, collapse = ", "), "의 ", length(facs), "요인 구조", if (length(ex)) paste0("(", paste(ex, collapse = ", "), ")") else "") })
        }
    ))
)
