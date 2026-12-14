# Extracted from test-prepClimateLayers.R:77

# test -------------------------------------------------------------------------
skip_on_cran()
skip_on_ci()
skip_if_not_installed("archive")
skip_if_not_installed("withr")
dPath <- withr::local_tempdir("test_prepClimateLayers_")
climateType <- "historical"
climatePath <- file.path(dPath, "climate") |> reproducible::checkPath(create = TRUE)
climatePathOut <- file.path(climatePath, "outputs") |> reproducible::checkPath(create = TRUE)
tileIDs <- c(16, 17, 26, 27)
historical_prd <- c("1951_1980", "1981_2010")
historical_yrs <- c(2011:2015)
future_yrs <- c(2021:2025)
future_prd <- c("2011_2040", "2041_2070")
GCM <- "CanESM5"
SSP <- 370
climateVariables <- list(
    historical_CMI = list(
      vars = "historical_CMI",
      fun = quote(calcAsIs),
      .dots = list(historical_years = 2008)
    ),
    historical_FFP_normal = list(
      vars = "historical_MAT_normal", ## ensure MAT only; not bMAT nor eMAT
      fun = quote(calcAsIs),
      .dots = list(historical_period = historical_prd)
    ),
    historical_CMI_normal = list(
      vars = "historical_CMI_normal", ## ensure MAT only; not bFFP nor eFFP
      fun = quote(calcAsIs),
      .dots = list(historical_period = historical_prd)
    ),
    historical_MAP = list(
      vars = "historical_MAP",
      fun = quote(calcAsIs),
      .dots = list(historical_years = historical_yrs)
    ),
    future_MAT_normal = list(
      vars = "future_MAT_normal",
      fun = quote(calcAsIs),
      .dots = list(future_period = future_prd)
    ),
    future_FFP = list(
      vars = "future_FFP", ## ensure FFP only; not bFFP nor eFFP
      fun = quote(calcAsIs),
      .dots = list(future_years = future_yrs)
    ),
    historical_MDC = list(
      vars = c(sprintf("historical_PPT%02d", 4:9), sprintf("historical_Tmax%02d", 4:9)),
      fun = quote(calcMDC),
      .dots = list(historical_years = historical_yrs)
    )
  )
climateRasters <- list()
for (backend in .parallelBackends) {
    withr::with_options(list(climateData.parallel.backend = backend), {
      climateRasters[[backend]] <- prepClimateLayers(
        climateVarsList = climateVariables,
        srcdir = climatePath, ## 'src' is the place for raw inputs, downloaded from Google Drive
        dstdir = climatePathOut, ## 'dst' is the place for intermediate + final outputs
        tile = tileIDs,
        gcm = GCM,
        ssp = SSP,
        cl = NULL,
        studyArea = NULL,
        studyAreaName = NULL,
        rasterToMatch = NULL
      )
    })
  }
