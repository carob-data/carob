# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of different varieties of barley, triticale and wheat under irrigation conditions in Valle del Mezquital, Hidalgo, México.

Different varieties of barley (4 varieties), triticale (4 varieties) and wheat (8 varieties) where evaluated under irrigation conditions in Valle del Mezquital, Hidalgo, México, during 2016 and 2017.
"

	issues <- "
	Emergence year was 2017 in the sheet; corrected to 2016 to match planting_date 2016-12-15.
	Fertilizer rates are not stated in Antecedentes.
	on_farm is not stated.
	"

	notes <- "
	Yields from the barley, triticale, and wheat sheets are t/ha, stored as kg/ha.
	Antecedentes: planted 2016-12-15 at Progreso de Obregón, Hidalgo; harvest mid-late May; irrigated comparative strips.
	Emergence dates were written day/Spanish-month/2017; with planting in Dec 2016 they are treated as 2016.
	Herbicide/insecticide/fungicide products are from Antecedentes (blanket management).
	Approximate coordinates for Progreso de Obregón (geo_from_source = FALSE).
	Missing: N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture.
	Not processed: ADT_VA workbook: entry list and seed amounts (kg) without plot area.
	Not processed: Croquis sheet: empty map.
	Not processed: Observaciones rust notes kept only where mapped into variety_traits.
	"

	uri <- "hdl:11529/10548673"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "comparative strips",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;maturity_days",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 75,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Resultados Multiplicación VA OI16-17.xlsx"]

	r1a <- carobiner::read.excel(f1, sheet="Cebada - Barley", col_types="text")
	r1b <- carobiner::read.excel(f1, sheet="Triticale", col_types="text")
	r1c <- carobiner::read.excel(f1, sheet="Trigo - Wheat", col_types="text")

	to_date <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA")] <- NA_character_
		mon <- c(
			ene="01", feb="02", mar="03", abr="04", may="05", jun="06",
			jul="07", ago="08", sep="09", oct="10", nov="11", dic="12"
		)
		parts <- strsplit(x, "/", fixed=TRUE)
		out <- rep(NA_character_, length(x))
		for (i in seq_along(parts)) {
			p <- parts[[i]]
			if (is.na(x[i]) || length(p) != 3) next
			mm <- unname(mon[tolower(p[2])])
			if (is.na(mm) || !nzchar(mm)) next
			# Sheet year is 2017; planting was 2016-12-15, so emergence is Dec 2016.
			year <- ifelse(tolower(p[2]) == "dic" & p[3] == "2017", "2016", p[3])
			out[i] <- paste0(year, "-", mm, "-", sprintf("%02d", as.integer(p[1])))
		}
		out
	}

	read_crop <- function(r, crop) {
		hdr <- which(apply(r, 1, function(z) any(z == "Variedad", na.rm=TRUE)))[1]
		nms <- as.character(unlist(r[hdr, ]))
		nms[is.na(nms) | !nzchar(nms)] <- paste0("X", seq_along(nms))[is.na(nms) | !nzchar(nms)]
		x <- r[(hdr + 1):nrow(r), ]
		names(x) <- make.names(nms, unique=TRUE)
		col <- function(pattern) x[[grep(pattern, names(x))[1]]]
		variety <- trimws(col("Variedad"))
		keep <- !is.na(variety) & nzchar(variety)
		obs <- trimws(col("Observaciones"))[keep]
		obs[obs %in% c("", "NA")] <- NA_character_
		traits <- rep(NA_character_, sum(keep))
		traits[!is.na(obs) & grepl("Baja susceptibilidad roya", obs)] <- "low rust susceptibility"
		traits[!is.na(obs) & grepl("Moderada susceptibilidad roya", obs)] <- "moderate rust susceptibility"
		traits[!is.na(obs) & grepl("^Susceptible a roya", obs)] <- "rust susceptible"
		data.frame(
			crop = crop,
			variety = variety[keep],
			emergence_date = to_date(col("emergencia"))[keep],
			flowering_days = as.numeric(col("flor"))[keep],
			maturity_days = as.numeric(col("madurez"))[keep],
			yield = as.numeric(col("Rendimiento"))[keep] * 1000,
			variety_traits = traits
		)
	}

	d1a <- read_crop(r1a, "barley")
	d1b <- read_crop(r1b, "triticale")
	d1c <- read_crop(r1c, "wheat")
	d <- rbind(d1a, d1b, d1c)

	checks <- c("Doña Josefa", "Bicentenario", "Don Carlos", "RSM-Norman F2008")
	d$variety_type <- ifelse(d$variety %in% checks, "check", NA_character_)
	d$treatment <- d$variety
	d$country <- "Mexico"
	d$adm1 <- "Hidalgo"
	d$location <- "Progreso de Obregón"
	d$latitude <- 20.249
	d$longitude <- -99.190
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "approximate town centroid Progreso de Obregón"
	d$trial_id <- paste0("VA-OI2016-", d$crop)
	d$planting_date <- "2016-12-15"
	d$harvest_date <- "2017-05"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	# Antecedentes: nascence irrigation + auxilio at 30-35 DAP + three later irrigations.
	d$irrigation_number <- 5L
	d$yield_part <- "grain"
	d$seed_rate <- 100
	d$land_prep_method <- "minimum tillage"
	d$residue_prevcrop_used <- TRUE
	d$previous_crop <- "maize"
	d$herbicide_used <- TRUE
	d$herbicide_product <- "triasulfuron;prosulfuron;clodinafop;pinoxaden"
	d$herbicide_times <- 1L
	d$insecticide_used <- TRUE
	d$insecticide_product <- "thiamethoxam;lambda-cyhalothrin"
	d$insecticide_times <- 1L
	d$fungicide_used <- TRUE
	d$fungicide_product <- "tebuconazole;trifloxystrobin"
	d$fungicide_times <- 2L

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
