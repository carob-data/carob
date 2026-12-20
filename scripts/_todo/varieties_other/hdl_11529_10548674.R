# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of wheat, barley and triticale elite lines for Bajio region in Central Mexico: OI 2016-17

Evaluation of wheat, barley and triticale elite lines for Bajio region in Central Mexico: OI 2016-17
"

	issues <- "
	N, P, K, and dates are recorded for Yuriria only.
	Whether Yuriria P and K are elemental or oxide is not stated; stored as written.
	on_farm and irrigated are not stated for these sites.
	ADT protocol fertilizer differs from the Yuriria sheet; sheet values are kept for Yuriria.
	"

	notes <- "
	Wheat yields from three Guanajuato sites in the rendimientos workbook.
	Irapuato Renkgha is kg/ha. Yuriria Rendimiento is t/ha. Manuel Doblado Rend is kg/ha.
	Yuriria fertilizer is written N-P-K as 158-69-30 at sowing and 158-0-0 at first topdress; stored as written (oxide form not stated).
	Yuriria sowing and harvest are Excel serials (2016-12-22 and 2017-05-16).
	Town coordinates are approximate (geo_from_source = FALSE).
	Manuel Doblado strip area is 1376 m2 (8 rows × 0.8 m × 215 m).
	Missing: yield_moisture.
	Not processed: Irapuato right-hand variety-mean block (duplicate summaries).
	Not processed: Irapuato PPP column: equals Renkgha/10, redundant with yield.
	Not processed: ADT_GTO cover sheet: planned entries and protocol rates, no yield table.
	Not processed: Quality Analyses Wheat: lab quality (TKW, color, hardness) not tied to site yields.
	Not processed: Trait Names of Quality: dictionary only.
	"

	uri <- "hdl:11529/10548674"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;maturity_days",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "GTO_Rendimientos Trigos OI 2016-2017.xlsx"]

	r1a <- carobiner::read.excel(f1, sheet="Irapuato_OI 16", col_names=FALSE)
	r1b <- carobiner::read.excel(f1, sheet="Yuriria_OI 16", col_names=FALSE)
	r1c <- carobiner::read.excel(f1, sheet="Manual DobladoOI 16", col_names=FALSE)

	# Irapuato
	rep <- trimws(as.character(r1a[[2]]))
	keep <- rep %in% c("1", "2", "3")
	d1a <- data.frame(
		location = "Irapuato",
		rep = as.integer(rep[keep]),
		variety = trimws(as.character(r1a[[1]][keep])),
		plant_height = as.numeric(r1a[[3]][keep]),
		maturity_days = as.numeric(r1a[[5]][keep]),
		yield = as.numeric(r1a[[7]][keep]),
		flowering_days = as.numeric(NA),
		planting_date = "2016",
		harvest_date = as.character(NA),
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		plot_area = as.numeric(NA)
	)

	# Yuriria
	lab <- trimws(as.character(r1b[[1]]))
	plant <- as.character(as.Date(as.numeric(r1b[[2]][which(lab == "Fecha de siembra:")[1]]), origin="1899-12-30"))
	harv <- as.character(as.Date(as.numeric(r1b[[2]][which(lab == "Cosecha")[1]]), origin="1899-12-30"))
	fert <- trimws(as.character(r1b[[4]]))
	npk <- fert[which(lab == "Fertilizacion a la siembra:")[1]]
	top <- fert[which(lab == "Fertilizacion 1er Reabone:")[1]]
	p1 <- as.numeric(strsplit(npk, "-", fixed=TRUE)[[1]])
	p2 <- as.numeric(strsplit(top, "-", fixed=TRUE)[[1]])
	hdr <- which(lab == "Variedad")
	sub <- r1b[(hdr + 1):nrow(r1b), ]
	variety <- trimws(as.character(sub[[1]]))
	ok <- !is.na(variety) & nzchar(variety)
	d1b <- data.frame(
		location = "Yuriria",
		rep = as.integer(NA),
		variety = variety[ok],
		plant_height = as.numeric(NA),
		maturity_days = as.numeric(sub[[3]][ok]),
		yield = as.numeric(sub[[4]][ok]) * 1000,
		flowering_days = as.numeric(sub[[2]][ok]),
		planting_date = plant,
		harvest_date = harv,
		N_fertilizer = p1[1] + p2[1],
		P_fertilizer = p1[2] + p2[2],
		K_fertilizer = p1[3] + p2[3],
		plot_area = as.numeric(NA)
	)

	# Manuel Doblado
	c2 <- trimws(as.character(r1c[[2]]))
	hdr <- which(c2 == "Material")
	sub <- r1c[(hdr + 1):nrow(r1c), ]
	variety <- trimws(as.character(sub[[2]]))
	ok <- !is.na(variety) & nzchar(variety)
	d1c <- data.frame(
		location = "Manuel Doblado",
		rep = as.integer(NA),
		variety = variety[ok],
		plant_height = as.numeric(NA),
		maturity_days = as.numeric(NA),
		yield = as.numeric(sub[[4]][ok]),
		flowering_days = as.numeric(NA),
		planting_date = "2016",
		harvest_date = as.character(NA),
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		# Header: 8 rows × 0.8 m × 215 m = 1376 m2.
		plot_area = 1376
	)

	d <- rbind(d1a, d1b, d1c)

	geo <- data.frame(
		location = c("Irapuato", "Yuriria", "Manuel Doblado"),
		latitude = c(20.677, 20.211, 20.728),
		longitude = c(-101.356, -101.132, -101.950),
		geo_uncertainty = c(5000, 5000, 5000),
		geo_source = "approximate town centroid"
	)
	d <- merge(d, geo, by="location", all.x=TRUE, sort=FALSE)

	checks <- c("ALONDRA", "ELIA", "IBIS", "FAISAN", "CISNE")
	d$variety_type <- ifelse(d$variety %in% checks, "check", NA_character_)
	d$treatment <- d$variety
	d$country <- "Mexico"
	d$adm1 <- "Guanajuato"
	d$crop <- "wheat"
	d$yield_part <- "grain"
	d$trial_id <- d$location
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$geo_from_source <- FALSE
	d$seed_rate <- 100

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
