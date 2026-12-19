# TrafficFlow_Intersections

[한국어](#korean) · [English](#english)

<a id="korean"></a>
## 프로젝트 소개

교차로 교통 흐름을 분석하는 R 스크립트 모음입니다. DSRC/RSE 데이터를 정제·결합해 교통량, 속도, 통행시간과 링크 단위 지표를 산출하고 시각화합니다.

<a id="english"></a>
## Project Overview

A collection of R scripts for intersection traffic-flow analysis. It cleans and merges DSRC/RSE data to compute and visualize traffic volume, speed, travel time, and link-level indicators.

---

## 프로젝트 분류 / Project Folder Summary

| 분류 (Korean) | Category | 폴더 / Group | 한 줄 설명 / One-line Description |
| --- | --- | --- | --- |
| RSE 분석 | RSE Analysis | `TrafficFlow_Intersections\` | 교차로별 교통량/속도/통행시간 분석 스크립트 모음 / Scripts for intersection traffic volume, speed, and travel-time analysis using RSE data |
| DSRC 분석 | DSRC Analysis | `TrafficFlow_Intersections\` | 특정 시간 구간 DSRC 데이터 정합/분석 / Time-window DSRC analysis scripts |
| 결합/전처리 | Merge & Preprocessing | `TrafficFlow_Intersections\` | 링크/거리/오차 보정 등의 병합·정제 유틸리티 / Merge utilities for dataset joining and preprocessing |
| 시각화 | Visualization | `TrafficFlow_Intersections\` | 히스토그램/박스플롯 기반 분포 및 비교 시각화 / Histogram/boxplot workflows for distribution and comparison |
| 실험/보조 | Experiments / Utilities | `TrafficFlow_Intersections\` | 기본 R 문법 실습 및 고급 분석 실험 코드 / Basic R examples and advanced analysis experiments |
| 데이터 | Data | `TrafficFlow_Intersections\` | `RData` 등 중간/입력 바이너리 데이터 보관 / Serialized binary data used in workflows |

## 한국어

이 저장소는 교차로 기반의 교통 흐름 분석을 위한 R 스크립트 모음입니다. DSRC/RSE 데이터를 바탕으로 교차로별 통행량, 속도, 통행시간, 링크 지표 등을 처리·분석·시각화합니다.

## Project Overview (영문)

This repository is a collection of R scripts for intersection-level traffic-flow analysis, including data cleaning, merging, metric computation, and visualization for DSRC/RSE data (traffic volume, speed, travel time, and link-level indicators).

## 저장소 구성 / Repository Structure

### 1) RSE 분석 / RSE Analysis
- `1_20190523_20180405 ANA.R`
- `20190926_RSE 분석(대상지#3).R`
- `20191205_RSE 분석(교차로별 교통량 속도 통행시간).R`
- `20191205_RSE 분석(교차로별 교통량 속도 통행시간) (1).R`
- `20191209_RSE 분석(교차로별 교통량 속도 통행시간).R`
- `20200503_RSE링크별 분석지표별 표 & 그래프_mnist 데이터 추출.R`
- `20200520_RSE링크별 분석지표별 표 & 그래프_mnist 데이터 추출(5분단위).R`

### 2) DSRC 분석 / DSRC Analysis
- `20191210_DSRC 데이터 분석_9시30분_11시.R`
- `20191210_DSRC 데이터 분석_9시30분~11시.R`
- `20200112_DSRC 데이터 분석.R`
- `20200112_DSRC 데이터 분석_9시30분~11시.R`

### 3) 결합/전처리 유틸 / Merge & Preprocessing Utilities
- `dis 구하기.R`
- `[결과] data4(에러 비제거).R`

### 4) 시각화 실험 / Visualization
- `histogram.R`, `histogram(original).R`
- `boxplot.R`, `boxplot(송부본).R`, `boxplot(송부본) (2).R`

### 5) 기타 / Miscellaneous
- `adsp_finish.R` : R 기초 문법/데이터 처리 예제
- `20220622.R` : 군집/지표 분석 관련 고급 실험

### 6) 데이터 / Data
- `RData` : 분석 입력/중간 산출 데이터(대용량 바이너리 객체)

## 입력 데이터 예시 / Example Input Data Format

스크립트는 여러 날짜/형식 조합을 사용하므로, 아래는 공통적으로 준비하면 유용한 최소 스키마입니다.

### RSE 데이터 예시 (예: `*_RSE*.R`)
- `inter_id`: 교차로 ID
- `timestamp`: `YYYY-MM-DD HH:MM:SS`
- `vehicle_count`: 시간대별/링크별 차량 수
- `speed`: 평균 속도
- `travel_time`: 구간 통행시간
- `link_id`: 링크 식별자

```csv
inter_id,timestamp,link_id,vehicle_count,speed,travel_time
1001,2019-12-05 09:00:00,301,12,42.3,35
1001,2019-12-05 09:05:00,301,15,40.8,33
```

### DSRC 데이터 예시 (예: `*_DSRC*.R`)
- `vehicle_id`: 차량 ID
- `start_time`, `end_time`: `YYYYMMDDHHMMSS` 또는 `POSIXct` 가능
- `road_id`: 도로/링크 ID
- `distance_m`: 이동거리(m)
- `speed_kmh`: 속도

```csv
vehicle_id,start_time,end_time,road_id,distance_m,speed_kmh
V0001,20191210093000,20191210093500,R3001,850,45.2
V0002,20191210093100,20191210093620,R3002,920,48.7
```

### 경로 설정 안내 / Path notes
- 대부분 스크립트가 절대 경로를 사용하므로, 먼저 다음 3개만 맞추면 재실행이 수월합니다.
  1. 입력 CSV/데이터 폴더 경로
  2. 출력 결과 저장 폴더 경로
  3. 문자 인코딩(`UTF-8`, `CP949`) 지정

```r
# 예시
setwd("F:/project_files_sorted/TrafficFlow_Intersections/data")
# 또는
input_path <- "F:/project_files_sorted/TrafficFlow_Intersections/data"
output_path <- "F:/project_files_sorted/TrafficFlow_Intersections/results"
```

## 스크립트별 스키마 매핑 (실사용 체크리스트) / Script-specific schema mapping

아래 매핑은 실제 파일 상단 로직과 변수명에서 추정한 권장 가이드입니다. 실제 데이터명은 로컬 데이터에 맞게 조정하세요.

| 스크립트 | 주요 입력 컬럼(예시) | 시간 포맷 | 주요 출력 |
| --- | --- | --- | --- |
| `1_20190523_20180405 ANA.R` | `inter_id`, `timestamp`, `link_id`, `vehicle_count`, `speed` | `YYYY-MM-DD HH:MM:SS` | 교차로별 요약 통계, 그래프 |
| `20190926_RSE 분석(대상지#3).R` | `inter_id`, `timestamp`, `volume`, `speed` | `YYYY-MM-DD HH:MM:SS` | 구간별 비교 분석 |
| `20191205_RSE 분석(교차로별 교통량 속도 통행시간).R` | `inter_id`, `timestamp`, `link_id`, `vehicle_count`, `travel_time` | `POSIXct` 또는 문자열 | 시간대별 교차로 지표 표/차트 |
| `20191209_RSE 분석(교차로별 교통량 속도 통행시간).R` | `inter_id`, `time`, `speed`, `travel_time` | `YYYY-MM-DD HH:MM` | 정렬/필터링 후 통행시간 분포 |
| `20200503_RSE링크별 분석지표별 표 & 그래프_mnist 데이터 추출.R` | `link_id`, `index1`, `index2`, `timestamp` | 혼합 (스크립트 조정 필요) | 링크별 지표 표, 그래프 출력 |
| `20200520_RSE링크별 분석지표별 표 & 그래프_mnist 데이터 추출(5분단위).R` | `link_id`, `time5m`, `measure` | `HH:MM` 또는 5분 버킷 | 5분 단위 집계 표/그래프 |
| `20191210_DSRC 데이터 분석_9시30분_11시.R` | `vehicle_id`, `start_time`, `end_time`, `road_id`, `distance_m` | `YYYYMMDDHHMMSS` | 시간대 필터 분석, 속도/거리 정리 |
| `20191210_DSRC 데이터 분석_9시30분~11시.R` | `vehicle_id`, `start_time`, `end_time`, `road_id` | `YYYYMMDDHHMMSS` | 위와 동일 영역 분석, 출력 포맷 변형 |
| `20200112_DSRC 데이터 분석.R` | `vehicle_id`, `time`, `road_id`, `speed_kmh` | `YYYYMMDDHHMMSS` 또는 `POSIXct` | DSRC 전체 기간 분포/요약 |
| `20200112_DSRC 데이터 분석_9시30분~11시.R` | `vehicle_id`, `start_time`, `end_time`, `road_id` | `YYYYMMDDHHMMSS` | 시간 구간 분석 반복 실험 |
| `dis 구하기.R` | `id`, `start`, `end`, `lat`, `lon` 또는 링크 키 | 형식 스크립트 의존 | 결합 키 생성/거리 기반 보정 결과 |
| `histogram.R`, `histogram(original).R` | 분석 대상 숫자형 벡터 | N/A | 히스토그램 플롯 |
| `boxplot.R`, `boxplot(송부본).R` | 대상 변수, 그룹 변수 | N/A | 박스플롯 및 비교 분포 시각화 |
| `20220622.R` | `distance`, `speed`, `cluster` 관련 수치 | N/A | 군집/지표 기반 고급 분석 및 시각화 |

## 주의사항 / Notes

- 대부분의 스크립트는 파일 경로를 하드코딩하고 있어, 실행 전 로컬 경로로 수정이 필요합니다.
- 스크립트별 전처리 방식/파라미터가 달라 동일 조건 재현성이 완전히 동일하지 않을 수 있습니다.
- `RData` 등 바이너리 파일이 있어 Git 용량 제한을 확인해야 합니다.

## 요구 패키지 / Requirements

스크립트별로 다르므로 공통적으로 자주 쓰이는 패키지부터 설치합니다.
Install core packages used across scripts:

```r
install.packages(c(
  "dplyr", "ggplot2", "tidyverse", "data.table", "lubridate", "scales",
  "stringr", "cowplot", "gridExtra", "viridis", "readr", "readxl", "openxlsx",
  "bit64", "DataCombine", "cluster", "fpc", "NbClust", "factoextra",
  "gmapsdistance", "jsonlite"
))
```

## 실행 방법 / How to Run

```bash
Rscript "1_20190523_20180405 ANA.R"
Rscript "dis 구하기.R"
```

권장 순서 / Recommended workflow:
1. 작업 경로/데이터 경로 설정
2. 하드코딩된 파일 경로를 로컬 데이터 경로로 수정
3. 패키지 설치 후 스크립트 단위 실행
4. 산출물(표/그래프) 저장 위치 확인

## 라이선스 / License

현재 `LICENSE` 파일은 포함되어 있지 않습니다.
