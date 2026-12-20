# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# insecticide_regime: insecticide product or 2008 application-frequency schedule (including control)
# leaf_stratum: canopy stratum of the evaluated leaf (bottom, medium, or top)
# plant: evaluated plant number within the plot (1-10)

## NEW VALUES
# insecticide_product: neem (active ingredient not specified; possibly azadirachtin)

carob_script <- function(path) {

"
Replication data for: Pest intensity-crop loss relationships for the leafminer fly Liriomyza huidobrensis (Blanchard) in different potato (Solanum tuberosum L.)

In the years 2005, 2007 and 2008, three trials were carried out in the Cañete valley (central coast of Peru) at two localities (Quilmana and Imperial, 91 and 161 m.a.s.l., respectively) during the potato cropping season from June to November. Field experiments were planted on 14th July (2005) in Quilmana, and on 9th July (2007) and 24th June (2008) in Imperial. The experiments were set up in a randomized complete block design with four (2005 and 2007) and three repetitions (2008). The experimental plots had six rows of 6 m (32.4 m2) in 2005 and of 7 m (37.8 m2) in 2007 and 2008. Row spacing was 0.9 m and potato seed was spaced 0.3 m within rows. A 1-m buffer area was used to separate plots. Crop management (irrigation, fertilization, etc.) followed traditional methods commonly employed in the region. Potato varieties varied over the years in the present study. The Canchan variety was planted in 2005 as it is the most common variety in the Cañete valley and is considered highly susceptible to L. huidobrensis. In 2007, three new varieties were included with different maturation times: Revolucion (early, susceptible), Tomasa (middle-late, tolerant) and Capiro (late, unknown susceptibility). In 2008, another early variety, Desiree, was included as well as Maria Tambeña, as a L. huidobrensis resistant variety. Capiro was replaced by Yungay because of the availability of seed.
"

	issues <- "
	Dictionary Category 5 says \"6=control\" but 2005 data use codes 1-5; code 5 is untreated control (lowest yield, highest damage).
	2007 only codes 1-4 appear (mapped as abamectin/cyromazine/spinosad/neem); verify vs Mujica & Kroschel (2013) whether code 4 was control.
	Check paywalled paper doi:10.1016/j.cropro.2012.12.019 for harvest dates, fertilizer, spray counts, and neem a.i.
	"

	notes <- "
	Missing: harvest_date, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer
	Three RCBD field trials (2005 Quilmaná; 2007 and 2008 Imperial), Cañete valley, Lima, Peru.
	Yield Ha-Total and Ha-First quality (t/ha) converted to kg/ha. Variety \"Tambeña\" -> \"Maria Tambeña\".
	Leaf-level foliar damage (% leaf area mined) by plant, canopy stratum, and DAP is in long.
	Coordinates georeferenced from locality names (not Dataverse bounding-box points); elevations from abstract.
	Not processed: Yield sheets: P-First/Second/Total (plot weights already scaled) and Ha-Second quality (= yield - yield_marketable).
	Not processed: Dictionary spray concentrations (0.15%, 0.035%, 0.1%) cannot be converted to kg a.i./ha without spray volume.
	"

	uri <- "doi:10.21223/P3/EGNLAF"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = "doi:10.1016/j.cropro.2012.12.019",
		project = "Tackling Liriomyza leafmining flies: invasive pests of global proportions",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety;insecticide_product;insecticide_regime",
		response_vars = "yield;yield_marketable;pest_severity",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 85,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "subchapter 3.1_2005 crop loss trial.xls"]
	f2 <- ff[basename(ff) == "subchapter 3.1_2007crop loss trial.xls"]
	f3 <- ff[basename(ff) == "subchapter 3.1_2008 crop loss trial.xls"]

	# Header row is embedded in row 1 of each sheet
	r1y <- carobiner::read.excel(f1, sheet="2005 yield data")
	r1d <- carobiner::read.excel(f1, sheet="2005 damage data")
	r2y <- carobiner::read.excel(f2, sheet="2007 yield data")
	r2d_list <- lapply(
		c("2007Revolucion damage data", "2007Canchan damage data", "2007 Tomasa damage data", "2007_CapiroDamageData"),
		function(s) carobiner::read.excel(f2, sheet=s)
	)
	r3y <- carobiner::read.excel(f3, sheet="2008_YieldData")
	r3d_list <- lapply(
		c("2008_DesireeDamageData", "2008_RevolucionDamageData", "2008_CanchanDamageData",
			"2008_TambeñaDamageData", "2008_TomasaDamageData", "2008_YungayDamageData"),
		function(s) carobiner::read.excel(f3, sheet=s)
	)

	fix_hdr <- function(r) {
		hdr <- trimws(as.character(unlist(r[1, ])))
		dat <- r[-1, , drop=FALSE]
		blank <- is.na(hdr) | !nzchar(hdr)
		hdr[blank] <- paste0("blank", seq_along(hdr))[blank]
		names(dat) <- make.unique(hdr)
		dat
	}

	traits_map <- c(
		"Canchan" = "highly susceptible to Liriomyza huidobrensis",
		"Revolucion" = "early; susceptible to Liriomyza huidobrensis",
		"Tomasa" = "middle-late; tolerant to Liriomyza huidobrensis",
		"Capiro" = "late",
		"Desiree" = "early",
		"Maria Tambeña" = "resistant to Liriomyza huidobrensis",
		"Yungay" = NA_character_
	)

	# Locality lookup (Cañete valley); elevations from abstract Methods
	site <- data.frame(
		year = c(2005, 2007, 2008),
		location = c("Quilmaná", "Imperial", "Imperial"),
		longitude = c(-76.3833, -76.3525, -76.3525),
		latitude = c(-12.9500, -13.0247, -13.0247),
		elevation = c(91, 161, 161),
		planting_date = c("2005-07-14", "2007-07-09", "2008-06-24"),
		plot_length = c(6, 7, 7),
		plot_area = c(32.4, 37.8, 37.8)
	)

	one_yield <- function(dat, year) {
		dat <- fix_hdr(dat)
		if ("Potato variety" %in% names(dat)) {
			variety <- trimws(as.character(dat[["Potato variety"]]))
		} else {
			variety <- rep("Canchan", nrow(dat))
		}
		variety[variety == "Tambeña"] <- "Maria Tambeña"
		code <- as.character(as.integer(as.numeric(dat$Treatment)))
		if (year == 2008) {
			regime <- c(
				"1" = "four applications of abamectin and cyromazine",
				"2" = "two applications of abamectin and cyromazine",
				"3" = "one application of abamectin",
				"4" = "no application"
			)
			product <- c("1"="abamectin;cyromazine", "2"="abamectin;cyromazine", "3"="abamectin", "4"="none")
			used <- c("1"=TRUE, "2"=TRUE, "3"=TRUE, "4"=FALSE)
			times <- c("1"=4L, "2"=2L, "3"=1L, "4"=0L)
		} else if (year == 2007) {
			regime <- c("1"="abamectin", "2"="cyromazine", "3"="spinosad", "4"="neem")
			product <- regime
			used <- c("1"=TRUE, "2"=TRUE, "3"=TRUE, "4"=TRUE)
			times <- c("1"=NA_integer_, "2"=NA_integer_, "3"=NA_integer_, "4"=NA_integer_)
		} else {
			# Code 5 is the untreated control (dictionary typo says "6=control")
			regime <- c("1"="abamectin", "2"="cyromazine", "3"="spinosad", "4"="neem", "5"="control")
			product <- c("1"="abamectin", "2"="cyromazine", "3"="spinosad", "4"="neem", "5"="none")
			used <- c("1"=TRUE, "2"=TRUE, "3"=TRUE, "4"=TRUE, "5"=FALSE)
			times <- c("1"=NA_integer_, "2"=NA_integer_, "3"=NA_integer_, "4"=NA_integer_, "5"=0L)
		}
		s <- site[site$year == year, ]
		firsts <- grep("First quality", names(dat))
		totals <- grep("Total", names(dat))
		rep_num <- as.integer(as.numeric(dat$Repetition))
		trial_id <- paste(s$location, year, sep="_")
		data.frame(
			year = year,
			trial_id = trial_id,
			plot_id = paste(trial_id, variety, code, rep_num, sep="_"),
			country = "Peru",
			adm1 = "Lima",
			adm2 = "Cañete",
			location = s$location,
			longitude = s$longitude,
			latitude = s$latitude,
			elevation = s$elevation,
			geo_uncertainty = 5000,
			geo_source = "locality lookup (Quilmaná / Imperial, Cañete)",
			geo_from_source = FALSE,
			planting_date = s$planting_date,
			crop = "potato",
			variety = variety,
			variety_traits = unname(traits_map[variety]),
			treatment = unname(regime[code]),
			insecticide_regime = unname(regime[code]),
			insecticide_product = unname(product[code]),
			insecticide_used = unname(used[code]),
			insecticide_times = unname(times[code]),
			code = code,
			rep = rep_num,
			plot_length = s$plot_length,
			plot_width = 5.4,
			plot_area = s$plot_area,
			row_spacing = 90,
			plant_spacing = 30,
			seed_density = round(10000 / (0.9 * 0.3)),
			# Per-hectare columns are in t/ha -> kg/ha
			yield = as.numeric(dat[[totals[length(totals)]]]) * 1000,
			yield_marketable = as.numeric(dat[[firsts[length(firsts)]]]) * 1000,
			yield_part = "tubers",
			yield_isfresh = TRUE,
			pest_species = "Liriomyza huidobrensis",
			stress = "pests",
			severity_scale = "0-100",
			irrigated = TRUE,
			on_farm = FALSE,
			is_survey = FALSE
		)
	}

	d <- rbind(
		one_yield(r1y, 2005),
		one_yield(r2y, 2007),
		one_yield(r3y, 2008)
	)
	d$record_id <- seq_len(nrow(d))
	key <- paste(d$year, tolower(d$variety), d$code, d$rep, sep="|")

	damage_long <- function(dat, year) {
		dat <- fix_hdr(dat)
		nms <- names(dat)
		variety <- if ("Variety" %in% nms) {
			trimws(as.character(dat$Variety))
		} else {
			trimws(as.character(dat$variety))
		}
		variety[variety == "Tambeña"] <- "Maria Tambeña"
		code <- as.character(as.integer(as.numeric(dat$Treatment)))
		rep <- as.integer(as.numeric(dat$Repetition))
		plant <- as.integer(as.numeric(dat$Plant))
		hit <- nms[grepl("^[0-9]+(bottom|medium|top)$", nms)]
		do.call(rbind, lapply(hit, function(nm) {
			data.frame(
				year = year,
				variety = variety,
				code = code,
				rep = rep,
				plant = plant,
				DAP = as.integer(sub("[A-Za-z].*$", "", nm)),
				leaf_stratum = sub("^[0-9]+", "", nm),
				pest_severity = as.character(as.numeric(dat[[nm]]))
			)
		}))
	}

	z <- rbind(
		damage_long(r1d, 2005),
		do.call(rbind, lapply(r2d_list, function(x) damage_long(x, 2007))),
		do.call(rbind, lapply(r3d_list, function(x) damage_long(x, 2008)))
	)
	zkey <- paste(z$year, tolower(z$variety), z$code, z$rep, sep="|")
	rid <- d$record_id[match(zkey, key)]
	stopifnot(!anyNA(rid))

	dlong <- data.frame(
		record_id = rid,
		DAP = z$DAP,
		leaf_stratum = z$leaf_stratum,
		plant = z$plant,
		pest_severity = z$pest_severity
	)
	d$year <- NULL
	d$code <- NULL
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
