# TrafficFlow_Intersections

교차로(Intersection) 기반 교통 데이터 분석 스크립트 모음. `R` 기반으로 DSRC/RSE 로그를 읽어 처리하고, 통행량·속도·교통량·통행시간 및 구간별 지표를 계산·시각화합니다.

## Project Overview

This repository contains exploratory and analysis scripts for traffic-flow studies around intersections. It includes multiple R scripts written over time for data cleaning, merge/join preparation, statistical summary, and plotting of traffic metrics.

## Folder Contents

### RSE 분석 스크립트
- `1_20190523_20180405 ANA.R`
- `20190926_RSE 분석(대상지#3).R`
- `20191205_RSE 분석(교차로별 교통량 속도 통행시간).R`
- `20191205_RSE 분석(교차로별 교통량 속도 통행시간) (1).R`
- `20191209_RSE 분석(교차로별 교통량 속도 통행시간).R`
- `20200503_RSE링크별 분석지표별 표 & 그래프_mnist 데이터 추출.R`
- `20200520_RSE링크별 분석지표별 표 & 그래프_mnist 데이터 추출(5분단위).R`

### DSRC 분석 스크립트
- `20191210_DSRC 데이터 분석_9시30분_11시.R`
- `20191210_DSRC 데이터 분석_9시30분~11시.R`
- `20200112_DSRC 데이터 분석.R`
- `20200112_DSRC 데이터 분석_9시30분~11시.R`

### 결합/변환 유틸
- `dis 구하기.R`
  - 행렬/키 기반 병합과 보간/거리 계산 처리 흐름이 포함된 유틸성 스크립트
- `[결과] data4(에러 비제거).R`

### 시각화 실험
- `histogram.R`, `histogram(original).R`
- `boxplot.R`, `boxplot(송부본).R`, `boxplot(송부본) (2).R`

### 기타/보조
- `adsp_finish.R` : 기본 R 문법/데이터 처리 예시성 코드
- `20220622.R` : 군집/지표 분석 관련 고급 실험 스크립트

### Data
- `RData` : 분석 입력/중간 산출 데이터(대용량 바이너리 객체)

## Notes

- 대부분의 스크립트는 파일 경로를 하드코딩하고 있으며, 실행 전 경로를 로컬 환경에 맞게 수정해야 합니다.
- 일부 결과 및 그래프는 스크립트 내부 변수명/셋팅에 따라 재현 방식이 달라질 수 있습니다.
- 대용량 데이터(`RData`)를 포함하므로 Git 업로드 시 크기 제한을 반드시 점검해야 합니다.

## Requirements

스크립트별로 사용되는 패키지가 다르므로 공통적으로 많이 쓰이는 패키지를 먼저 설치하세요.

```r
install.packages(c(
  "dplyr", "ggplot2", "tidyverse", "data.table", "lubridate", "scales",
  "stringr", "cowplot", "gridExtra", "viridis", "readr", "readxl", "openxlsx",
  "bit64", "DataCombine", "cluster", "fpc", "NbClust", "factoextra",
  "gmapsdistance", "jsonlite"
))
```

> 패키지는 실제 사용 스크립트에서 `library(...)` 또는 `p_load(...)`로 호출한 항목 기준입니다.

## How to Run

```bash
# 예시: 개별 스크립트 실행
Rscript "1_20190523_20180405 ANA.R"
# 또는
Rscript "dis 구하기.R"
```

권장 작업 순서
1. 작업 폴더 설정(R `setwd()` / 상대경로 정리)
2. 입력 파일 경로를 실제 데이터 위치로 교체
3. 필요한 패키지 설치 후 스크립트 단위 실행
4. 산출 파일(표/그래프) 저장 위치 점검

## License

`LICENSE` is not included yet.
