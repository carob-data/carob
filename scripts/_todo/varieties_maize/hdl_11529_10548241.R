# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Tanzania VT TAMASA MetaData

Experiments at multiple locations in Tanzania  (800 to 1500m)  to calibrate development or phenology of maize varieties. Locations are Igeri, Minja, Mitalula, Mlaaleni, Monduli, Selian, Seatondale, Suluti, Uyole, W. Kilimanjaro. Observations include dates of emergence, tassel, silking and maturity;  Daily min & max temperatures are in a separate file
"

issues <- "
	The protocol includes yield and biomass, but these are not in the data.
	SARI, first planting, rep 1: plot 3 is listed twice, with varieties DKC 8031 and MERU HB 515.
	Emergence more than 90 days after planting (33 plots at Miwaleni and Minja) and on the planting day (2 plots) is set to NA.
	Fertilizer use and irrigation are not reported.
"

notes <- "
	Phenology trial with three planting dates at 10 stations; 36 varieties in the south and 25 in the north.
	Planting dates that differ from the other plots of the same planting (27 plots) are Excel fill errors; corrected.
	Flowering and maturity are the mean of 5 to 10 tagged plants, rounded to the day.
	Flowering is the tasseling and silking date.
	Plant density follows from the spacing in the protocol (75 x 25 cm).
	Coordinates and elevation that are missing, or those of another station (Uyole), are the station median.
	Variety type is only reported in the north; also used for the same varieties in the south.
	Spelling of variety names is harmonized; 'DKC 8053' is taken as DKC 8033, which it replaces in the reps.
	NOT PROCESSED: daily temperature is mentioned in the abstract, but the file is not in the dataset.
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
		treatment_vars = "variety;planting_date",
		response_vars = "emergence_days;flowering_days;maturity_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "TAMASA_TZ_VT__2016.xlsx"]
	r <- carobiner::read.excel(f, sheet="Raw data", col_types="text", na=c("", "NA"))

	# Drop 7 summary footer rows (Average/Median/Max/Min/STDEv/Missing values/blank) and 1 blank-variety row with no observations
	raw_var <- trimws(r[[10]])
	raw_cty <- trimws(r[[2]])
	keep <- !is.na(raw_var) & !raw_var %in% c("", "0") & !is.na(raw_cty) & !raw_cty %in% c("", "0")
	r <- r[keep, ]
	raw_var <- raw_var[keep]

	# variety type is in parentheses, only for the northern stations
	variety <- trimws(sub("\\s*\\((HYBRID|OPV)\\)$", "", raw_var, ignore.case=TRUE))
	vtype <- rep(NA_character_, length(raw_var))
	vtype[grepl("(HYBRID)", raw_var, fixed=TRUE)] <- "hybrid"
	vtype[grepl("OPV)", raw_var, fixed=TRUE)] <- "OPV"
	variety <- sub("^KITALE H ", "KITALE H", variety)
	fix <- c(
		"SITUKA 10PV"="SITUKA 1", "KILIMA KI"="KILIMA", "VUMILIA"="VUMILIA K1",
		"KITALE H614"="KITALE H614 D", "KITALE DH 04"="KITALE HB 04",
		"DK 8031"="DKC 8031", "DK 8053"="DKC 8033", "DKC 8053"="DKC 8033",
		"PAN4M-21"="PAN 4M-21", "TMV2"="TMV 2"
	)
	i <- variety %in% names(fix)
	variety[i] <- fix[variety[i]]
	vt <- unique(data.frame(variety, vtype)[!is.na(vtype), ])
	stopifnot(!anyDuplicated(vt$variety))
	vtype <- vt$vtype[match(variety, vt$variety)]

	sow <- tolower(sub(" PLNdat", "", trimws(r[[11]])))

	num0 <- function(x) {
		y <- trimws(x)
		y[y == "0"] <- NA_character_
		as.numeric(y)
	}

	station <- trimws(r[[6]])
	station[station == "Monduli juu"] <- "Monduli Juu"

	# all plots of a planting were sown on the same day; a few dates are Excel fill errors
	pl <- as.numeric(r[[12]])
	pl <- ave(pl, station, sow, FUN=function(x) as.numeric(names(which.max(table(x)))))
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
	# missing coordinates, and those that are not at the station, are set to the station median
	st_med <- function(x) ave(x, station, FUN=function(i) median(i, na.rm=TRUE))
	i <- is.na(lat) | is.na(lon) | (abs(lat - st_med(lat)) > 0.1)
	lat[i] <- st_med(lat)[i]
	lon[i] <- st_med(lon)[i]
	elev[i | is.na(elev)] <- st_med(elev)[i | is.na(elev)]

	d <- data.frame(
		country = "Tanzania",
		adm1 = carobiner::fix_name(trimws(r[[4]]), "title"),
		adm2 = adm2,
		location = station,
		latitude = lat,
		longitude = lon,
		elevation = elev,
		geo_from_source = TRUE,
		geo_uncertainty = ifelse(i, 200, NA),
		trial_id = paste(station, sow, sep="_"),
		plot_id = paste(sow, trimws(r[[14]]), sep="_"),
		# rep is missing for 4 plots at Monduli Juu, with 25 plots per rep
		rep = as.integer(ifelse(is.na(r[[13]]), ceiling(as.numeric(r[[14]]) / 25), r[[13]])),
		plot_area = as.numeric(r[[15]]),
		row_spacing = 75,
		plant_spacing = 25,
		plant_density = 10000 / (0.75 * 0.25),
		crop = "maize",
		variety = variety,
		variety_type = vtype,
		treatment = paste0(variety, ", ", sow, " planting"),
		planting_date = carobiner::parse_dates(pl),
		emergence_date = carobiner::parse_dates(em),
		flowering_date = carobiner::parse_dates(round(fl)),
		maturity_date = carobiner::parse_dates(round(ma)),
		emergence_days = ed,
		flowering_days = fd,
		maturity_days = md,
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
