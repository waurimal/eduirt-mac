# EduIRT

「jamovi와 EduIRT 모듈로 함께 하는 문항반응이론」(곽현석)의 분석을 jamovi 메뉴에서 할 수 있게 만든 무료 모듈의 소스이다. Rasch 모형, 다국면 Rasch 모형, 이분·다분 문항 모형, 다차원 IRT, 차별기능문항(DIF), 연계화·동등화, 설명적 IRT, 혼합 IRT, CAT·MST 시뮬레이션, 인지진단 등 분석 13개와 예제 데이터 15개가 들어 있다.

*EduIRT is a free jamovi module with 13 item response theory analyses, written for a Korean graduate textbook. The interface is in Korean.*

## 설치

바로 설치할 수 있는 `.jmo` 파일은 [책의 자료실](https://drive.google.com/drive/folders/1ASzwS0L9wPBotydbT5x0yOj3VOJFPdKp?usp=sharing)에 있다. 운영체제와 jamovi의 판에 맞는 파일을 내려받아 jamovi의 Modules(＋) → jamovi library → Sideload에서 고른다.

## 폴더

| 자리 | 내용 |
|---|---|
| `eduirt/R` | 분석 코드 |
| `eduirt/jamovi` | 메뉴와 결과표의 정의(yaml) |
| `eduirt/data` | 예제 데이터(CSV, 모두 책을 위해 만든 모의 자료) |
| `eduirt/tools` | yaml과 예제 데이터를 만드는 스크립트 |
| `build_windows.sh` | Windows용 빌드 |
| `build_mac.sh`, `smoke.R`, `.github/workflows` | Mac용 빌드와 점검 |

## 직접 빌드하기

`.jmo` 파일은 운영체제, 칩, jamovi의 판(2.7 = R 4.5.0, 28 = R 4.6.0)마다 따로 만든다.

- **Windows**(Git Bash): `bash build_windows.sh "C:/Program Files/jamovi 2.7.41.0/bin"`
- **Mac**: jamovi와 R을 설치하고 `bash build_mac.sh eduirt ~/Desktop`
- **GitHub Actions**(Mac 4종): Actions → EduIRT macOS → Run workflow

`smoke.R`은 Mac에서 만든 모듈로 분석 13개를 돌려 Windows의 값과 견준다.

## 라이선스

EduIRT의 소스는 **GNU 일반 공중 사용 허가서(GPL) 3판**으로 배포한다. 전문은 [LICENSE](LICENSE)에 있다. 아무런 보증도 하지 않는다. `.jmo` 파일에는 mirt, TAM, eRm, psychotools, GDINA, CDM과 이들이 쓰는 R 패키지가 함께 들어 있으며, 저마다의 라이선스를 따른다. 소스는 [CRAN](https://cran.r-project.org)에서 구할 수 있다.
