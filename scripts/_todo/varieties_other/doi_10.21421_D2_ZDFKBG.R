# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# score_label: original disease or insect score column label.

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea varietal trial (ICVT) - Desi for Year 2014-15

This dataset contain the phenotypic data on Chickpea-desi improvement at ICRISAT. The Chickpea breeding materials supplied by ICRISAT have been extensively used by Indian Chickpea breeding programs. These breeding materials directly or after further selections have led to release of 40 Chickpea cultivars in India. These cultivars have shown high impacts on the area and productivity of chickpea, particularly in southern and central India. Chickpea breeding program of ICRISAT supplied 2,669 samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker assisted backcross lines, near isogenic lines and other genotypes for evaluation by partners during 2014-15.  The phenotypic evaluation data was received from all locations. Trials from various locations were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the performance at respective locations.     Experiment location on Google Map - Patancheru     Experiment location on Google Map - Bengaluru      Experiment location on Google Map - Bijapur     Experiment location on Google Map - Coimbatore     Experiment location on Google Map - Durgapura     Experiment location on Google Map - Gulbarga     Experiment location on Google Map - Hisar     Experiment location on Google Map - Jabalpur     Experiment location on Google Map - Junagadh      Experiment location on Google Map - Ludhiana     Experiment location on Google Map - Mohanpur     Experiment location on Google Map - Nandyal     Experiment location on Google Map - Pantnagar     Experiment location on Google Map - Rahuri     Experiment location on Google Map - Ranchi     Experiment location on Google Map - Sabour     Experiment location on Google Map - Samba     Experiment location on Google Map - Sehore
"

issues <- "
	The Nandyal map marker in the description (80.4347, 16.3613) is at Lam, Guntur, about 230 km from Nandyal; not used. Confirm the trial location.
	Pantnagar emergence counts reach 269 plants/plot, far above harvest counts.
	Hisar entry ICCV 141110 has an extra digit versus other locations; kept as reported.
	Durgapura flowering, maturity, height, and 100-seed weight missing on later plot rows.
"

notes <- "
	ICVT desi season 2014-15; planting_date is 2014 and harvest_date is 2015, following the season label.
	Coordinates are the markers on the Google maps linked in the dataset description (geo_from_source = TRUE), except for Patancheru and Nandyal.
	Patancheru (dead map link) and Nandyal (misplaced marker) estimated.
	The Bengaluru marker is in the city center, not at a research station; geo_uncertainty is 10 km.
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	MISSING: season, irrigation status, fertilizer rates, yield moisture.
	NOT PROCESSED: metadata and description documents except for units; entry numbers.
"

	uri <- "doi:10.21421/D2/ZDFKBG"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)
	files <- ff[grepl("^ICVT-Desi ", basename(ff))]

	meta <- carobiner::get_metadata(uri, path, group, major = 2, minor = 4,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;maturity_days;plant_height;plant_density;seed_weight;harvest_index",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 0
	)



	# Return the first matching column, or NA if the sheet lacks it
	pick <- function(r, choices) {
		hit <- intersect(choices, names(r))
		if (!length(hit)) return(rep(NA_character_, nrow(r)))
		as.character(r[[hit[1]]])
	}
	as_num <- function(x, label) {
		x <- trimws(gsub("\u00a0", "", as.character(x)))
		x[x %in% c("", "NA")] <- NA_character_
		ok <- is.na(x) | grepl("^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$", x)
		if (any(!ok)) stop(label, " has non-numeric values: ", paste(unique(x[!ok]), collapse = " | "))
		as.numeric(x)
	}
	map_sheet <- function(f, year, vtype) {
		key <- basename(f)
		key <- sub("^ICVT-Desi ", "", key)
		key <- trimws(key)
		key <- sub(" 2014-15\\.xlsx$", "", key)
		key <- trimws(key)
		sheet <- if (basename(f) == "ICVT-Desi Durgapura 2014-15.xlsx") "Sheet1" else "Final"
		r <- carobiner::read.excel(f, sheet = sheet, fix_names = TRUE, na = "NA", col_types = "text")

		variety <- trimws(pick(r, c("Entry.name", "Entry.Name", "Germplasm")))
		keep <- !is.na(variety) & nzchar(variety) & !grepl("^Note:", variety)
		# Kalyani footer note sits in the flowering column
		fl_raw <- pick(r, c("Days.to.50.percent.flowering", "Days.to.50.perecent.flowering", "Date.of.Flowering", "DFTFL_Count_day", "DF"))
		keep <- keep & (is.na(fl_raw) | !grepl("^Note:", fl_raw))
		r <- r[keep, , drop = FALSE]
		variety <- variety[keep]
		n <- nrow(r)
		plot <- trimws(pick(r, c("Plot", "Plot.no", "Plot.No", "PLOT")))
		repn <- as_num(pick(r, c("Rep", "Replication.number", "Replication.Number", "Replicatio.number", "Replicaion.number")), "rep")
		entry <- trimws(pick(r, c("Entry", "Entry.no", "Entry.No", "Entry.number")))
		flow <- as_num(pick(r, c("Days.to.50.percent.flowering", "Days.to.50.perecent.flowering", "Date.of.Flowering", "DFTFL_Count_day", "DF")), "flowering")
		mat <- as_num(pick(r, c("Days.to.maturity", "Days.to.maturirty", "Date.of.Maturity", "TimMat_Count_day", "DM")), "maturity")
		ht <- as_num(pick(r, c("Plant.height", "PLHT", "HT1", "PLHGT_Av_cm")), "height")
		yd <- as_num(pick(r, c("Seed.yield", "Yield.in.Kg.per.Ha", "Ylkgha", "SY_Comp_kgha")), "yield")
		gplot <- as_num(pick(r, c("Seed.yield.per.plot", "Yldg", "yldg", "Yidg")), "g/plot")
		hsw <- as_num(pick(r, c("Hundred.seed.weight", "Hundred.sdwt", "Hundredsdwt", "SDWT_100Wgh_g", "X100SDWT")), "100 seed weight")
		pce <- as_num(pick(r, c("Plant.count.at.emergence", "PCE")), "emergence count")
		pch <- as_num(pick(r, c("Plant.count.at.harvest", "PCH", "PLSTD_Count_PlntPlot", "PLSD")), "harvest count")
		hi <- as_num(pick(r, c("Harvest.Index", "HI")), "harvest index")
		# metadata calls some harvest-index columns ratios; values below 1.5 are ratios
		if (any(!is.na(hi)) && max(hi, na.rm = TRUE) <= 1.5) hi <- hi * 100
		area <- rep(NA_real_, n)
		if (any(!is.na(gplot)) && any(!is.na(yd))) {
			# kg/ha = (g/plot / 1000) * (10000 / m2) so m2 = g/plot * 10 / kg/ha
			a <- ifelse(!is.na(gplot) & !is.na(yd) & yd > 0, gplot * 10 / yd, NA_real_)
			if (sum(!is.na(a)) > 2 && stats::sd(a, na.rm = TRUE) / mean(a, na.rm = TRUE) < 0.05) {
				area[] <- stats::median(a, na.rm = TRUE)
			}
		}
		stand <- ifelse(!is.na(pce), pce, pch)
		dens <- ifelse(!is.na(stand) & !is.na(area), stand * 10000 / area, NA_real_)
		pid <- ifelse(!is.na(plot) & nzchar(plot), paste(key, plot, sep = "-"), paste(key, repn, entry, seq_len(n), sep = "-"))
		if (anyDuplicated(pid)) pid <- paste(pid, seq_len(n), sep = "-")
		chk <- grepl("\\(C\\)|\\(Ch\\)|\\(LC\\)|check", variety, ignore.case = TRUE)
		d <- data.frame(
			country = "India",
			location = key,
			crop = "chickpea",
			variety = variety,
			variety_type = ifelse(chk, paste(vtype, "check", sep = "; "), vtype),
			variety_traits = ifelse(chk, "check", NA_character_),
			treatment = variety,
			rep = as.integer(repn),
			plot_id = pid,
			flowering_days = flow,
			maturity_days = mat,
			plant_height = ht,
			plant_density = dens,
			seed_weight = hsw * 10, # source is 100-seed weight in g; Carob uses g/1000 seeds.
			harvest_index = hi,
			yield = yd,
			yield_part = "seed",
			plot_area = area,
			planting_date = year,
			harvest_date = as.character(as.integer(year) + 1),
			trial_id = key,
			on_farm = FALSE,
			is_survey = FALSE
		)
		score_cols <- grep("Disease|Ascochyta|Insect|\\bD1\\b|\\bD2\\b|\\bINS\\b|AB\\.score", names(r), value = TRUE)
		long <- NULL
		if (length(score_cols)) {
			parts <- lapply(score_cols, function(cn) {
				sc <- as_num(r[[cn]], cn)
				dis <- if (grepl("Ascochyta|AB\\.score", cn)) "ascochyta blight" else NA_character_
				pest <- grepl("Insect|INS", cn)
				data.frame(
					plot_id = pid,
					trial_id = key,
					score_label = cn,
					disease = ifelse(pest, NA_character_, dis),
					disease_severity = ifelse(pest, NA_character_, as.character(sc)),
					pest_severity = ifelse(pest, as.character(sc), NA_character_),
					severity_scale = "1-8"
				)
			})
			long <- do.call(rbind, parts)
			long <- long[!(is.na(long$disease_severity) & is.na(long$pest_severity)), , drop = FALSE]
		}
		list(d = d, long = long)
	}

	mapped <- lapply(files, map_sheet, year = "2014", vtype = "desi")
	d <- do.call(carobiner::bindr, lapply(mapped, `[[`, "d"))
	longs <- Filter(Negate(is.null), lapply(mapped, `[[`, "long"))
	dlong <- do.call(carobiner::bindr, longs)

	d$location[d$location == "Bangalore"] <- "Bengaluru"
	d$location[d$location == "Gulburga"] <- "Gulbarga"

	geo <- data.frame(
		location = c("Bengaluru", "Bijapur", "Coimbatore", "Durgapura", "Gulbarga", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Mohanpur", "Nandyal", "Pantnagar", "Patancheru", "Rahuri", "Ranchi", "Sabour", "Samba", "Sehore"),
		adm1 = c("Karnataka", "Karnataka", "Tamil Nadu", "Rajasthan", "Karnataka", "Haryana", "Madhya Pradesh", "Gujarat", "Punjab", "West Bengal", "Andhra Pradesh", "Uttarakhand", "Telangana", "Maharashtra", "Jharkhand", "Bihar", "Jammu and Kashmir", "Madhya Pradesh"),
		adm2 = c("Bangalore", "Bijapur", "Coimbatore", "Jaipur", "Gulbarga", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Nadia", "Kurnool", "Udham Singh Nagar", "Medak", "Ahmadnagar", "Ranchi", "Bhagalpur", "Samba", "Sehore"),
		longitude = c(77.5945, 75.7449, 76.9318, 75.793, 76.8729, 75.7057, 79.954, 70.4491, 75.8075, 88.5336, 78.478, 79.4881, 78.275, 74.6476, 85.3156, 87.0479, 75.1107, 77.0648),
		latitude = c(12.9911, 16.7662, 11.0156, 26.8424, 17.3114, 29.1504, 23.2072, 21.5072, 30.9027, 22.9455, 15.465, 29.0231, 17.511, 19.3479, 23.4425, 25.2372, 32.5539, 23.1878),
		geo_from_source = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE),
		geo_uncertainty = c(10000, 1000, 1000, 1000, 1000, 1000, 1000, 1000, 1000, 1000, 5000, 1000, 5000, 1000, 1000, 1000, 1000, 1000),
		geo_source = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))
	dlong$record_id <- d$record_id[match(paste(dlong$trial_id, dlong$plot_id), paste(d$trial_id, d$plot_id))]
	# stopifnot(!anyNA(dlong$record_id))

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
