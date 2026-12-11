# R script for "carob"
# license: GPL (>=3)

## NOTES
# Phenology trial of maize varieties planted across three sowing dates at 10 experiment stations in Tanzania (2015/2016).
# Row spacing (75 cm) and plant spacing (25 cm) come from the Protocol sheet of TAMASA_TZ_VT__2016.xlsx.
# Flowering date (tasseling/silking) and physiological maturity date are averages of 5-10 tagged plants (fractional Excel serials); dates and days after planting are rounded to the nearest day.
# Variety type (hybrid or OPV) is extracted from parenthetical labels in the variety name column where reported.
# TAMASA_TZ_VT__2016.xls is an older-format copy of TAMASA_TZ_VT__2016.xlsx (identical sheets and dimensions); only the .xlsx file is read.
# The abstract mentions a separate daily min/max temperature file, which is not included in the repository download.

## ISSUES
# No yield or biomass weight data are present in any sheet (the Data history sheet confirms weight data were not yet added).
# Source emergence dates are biologically impossible on 36 rows and were set to NA (both emergence_date and emergence_days): 1 Monduli juu plot has planting_date 2016-05-03 vs emergence 2016-04-22 (-11 d; likely a planting_date typo for 2016-04-15), 2 plots at Suluti and Uyole have emergence equal to planting (0 d), and 33 third-sowing plots at Miwaleni (7) and Minja SS (26) have emergence dates 98-190 days after planting (month entry typos, often after flowering or maturity).
# One plot_id is duplicated in the source at SARI First PLNdat (rep 1, plot 3 has both DKC 8031 and MERU HB 515).
# Coordinates and elevation equal to 0 represent missing values (75 rows at Miwaleni, 50 at West Kilimanjaro, 2 at Uyole) and were filled from the station mean in the same workbook (geo_from_source = FALSE).

## NEW VARIABLES
# sowing_order_: planting date treatment level at each station ("first", "second", or "third").

## MISSING
# yield, yield_moisture, yield_part, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# Experiment Zone. = EXPzon (Raw data): agroecological zone grouping (Northern, Southern Highlands); geography is captured by adm1, adm2, location, and coordinates.
# experiment_year=EXPyer (Raw data): 2015/2016 and 2016 (plus 9 stray 2017-2025 Excel drag-fill rows); actual dates are captured in planting_date.
# Data history sheet: administrative review log.


carob_script <- function(path) {

"
Tanzania VT TAMASA MetaData

Experiments at multiple locations in Tanzania  (800 to 1500m)  to calibrate development or phenology of maize varieties. Locations are Igeri, Minja, Mitalula, Mlaaleni, Monduli, Selian, Seatondale, Suluti, Uyole, W. Kilimanjaro. Observations include dates of emergence, tassel, silking and maturity;  Daily min & max temperatures are in a separate file
"

	uri <- "hdl:11529/10548241"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;planting_date;sowing_order_",
		response_vars = "emergence_days;flowering_days;maturity_days",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "TAMASA_TZ_VT__2016.xlsx"]
	r <- carobiner::read.excel(f, sheet="Raw data", col_types="text", na=c("", "NA"))

	# Drop 7 summary footer rows (Average/Median/Max/Min/STDEv/Missing values/blank) and 1 blank-variety row with no observations
	raw_var <- trimws(r[[10]])
	raw_cty <- trimws(r[[2]])
	keep <- !is.na(raw_var) & !raw_var %in% c("", "0") & !is.na(raw_cty) & !raw_cty %in% c("", "0")
	r <- r[keep, ]
	raw_var <- raw_var[keep]

	# Extract variety_type from parenthetical labels and clean variety names
	vtype <- ifelse(grepl("\\(HYBRID\\)", raw_var, ignore.case=TRUE), "hybrid",
		ifelse(grepl("\\(OPV\\)|10PV$", raw_var, ignore.case=TRUE), "OPV", NA_character_))
	variety <- trimws(sub("\\s*\\((HYBRID|OPV)\\)$", "", raw_var, ignore.case=TRUE))
	variety <- sub("^SITUKA 10PV$", "SITUKA 1", variety)

	sow <- trimws(r[[11]])
	sow[sow == "First PLNdat"] <- "first"
	sow[sow == "Second PLNdat"] <- "second"
	sow[sow == "Third PLNdat"] <- "third"

	num0 <- function(x) {
		y <- trimws(x)
		y[y == "0"] <- NA_character_
		as.numeric(y)
	}

	pl <- as.numeric(r[[12]])
	em <- as.numeric(r[[16]])
	fl <- as.numeric(r[[17]])
	ma <- as.numeric(r[[18]])

	ed <- round(em - pl)
	fd <- round(fl - pl)
	md <- round(ma - pl)

	# Clear biologically impossible emergence date entry errors (<3 or >90 days after planting)
	bad_em <- !is.na(ed) & (ed < 3 | ed > 90)
	em[bad_em] <- NA_real_
	ed[bad_em] <- NA_real_

	station <- trimws(r[[6]])
	station[station == "Monduli juu"] <- "Monduli Juu"

	# Reconcile district names to official Tanzania GADM adm2 units ("mtumbo" is a source typo for Namtumbo)
	adm2_map <- c(
		Njombe = "Njombe Urban",
		Mwanga = "Mwanga",
		Rungwe = "Rungwe",
		Moshi = "Moshi Rural",
		Monduli = "Monduli",
		Arusha = "Arusha Urban",
		Iringa = "Iringa Urban",
		mtumbo = "Namtumbo",
		Mbeya = "Mbeya Urban",
		Siha = "Siha"
	)
	adm2 <- unname(adm2_map[trimws(r[[5]])])

	lat <- num0(r[[7]])
	lon <- num0(r[[8]])
	elev <- num0(r[[9]])

	d <- data.frame(
		country = "Tanzania",
		adm1 = carobiner::fix_name(trimws(r[[4]]), "title"),
		adm2 = adm2,
		location = station,
		latitude = lat,
		longitude = lon,
		elevation = elev,
		geo_from_source = !is.na(lat) & !is.na(lon),
		geo_uncertainty = NA_real_,
		geo_source = NA_character_,
		trial_id = paste0(station, "_", ifelse(station %in% c("Igeri", "Mitalula", "Seatondale", "Suluti", "Uyole"), "2015-2016", "2016")),
		plot_id = paste(sow, trimws(r[[14]]), sep="_"),
		rep = as.integer(r[[13]]),
		plot_area = as.numeric(r[[15]]),
		row_spacing = 75,
		plant_spacing = 25,
		crop = "maize",
		variety = variety,
		variety_type = vtype,
		treatment = paste(variety, sow),
		sowing_order_ = sow,
		planting_date = as.character(as.Date(pl, origin="1899-12-30")),
		emergence_date = as.character(as.Date(em, origin="1899-12-30")),
		flowering_date = as.character(as.Date(round(fl), origin="1899-12-30")),
		maturity_date = as.character(as.Date(round(ma), origin="1899-12-30")),
		emergence_days = ed,
		flowering_days = fd,
		maturity_days = md,
		on_farm = FALSE,
		is_survey = FALSE
	)

	# Fill rows with missing (0) GPS using station means from the same workbook
	st_lat <- tapply(d$latitude, d$location, mean, na.rm=TRUE)
	st_lon <- tapply(d$longitude, d$location, mean, na.rm=TRUE)
	st_el <- tapply(d$elevation, d$location, mean, na.rm=TRUE)
	miss_geo <- is.na(d$latitude) | is.na(d$longitude)
	d$latitude[miss_geo] <- unname(st_lat[d$location[miss_geo]])
	d$longitude[miss_geo] <- unname(st_lon[d$location[miss_geo]])
	d$geo_uncertainty[miss_geo] <- 100
	d$geo_source[miss_geo] <- "station mean from source workbook"
	miss_el <- is.na(d$elevation)
	d$elevation[miss_el] <- unname(st_el[d$location[miss_el]])

	carobiner::write_files(path, meta, d)
}
