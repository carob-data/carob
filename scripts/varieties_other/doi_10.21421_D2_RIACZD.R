# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea Varietal Trials (ICVTs) - Kabuli for Year 2017-18

This dataset contains the phenotypic data on chickpea - Kabuli improvement at ICRISAT. Chickpea breeding program of ICRISAT supplied samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker-assisted backcross lines, near-isogenic lines and other genotypes for evaluation by partners during 2016-17. Twenty entries with a local check were evaluated in two replication following RCBD design, the entries evaluated were uniform across the location except for local checks. The phenotypic evaluation data was received from all locations and were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the phenotypic performance at respective locations.
"

issues <- "
	Abstract says partners during 2016-17, but the title says 2017-18.
	Durgapura file has 20 entry means; Plot.no is 1-20 with no replication.
	Some location files lack flowering or maturity days.
"

notes <- "
	ICVT kabuli season 2017-18; planting_date is 2017 and harvest_date is 2018, following the season label.
	Coordinates for Durgapura, Hisar, Junagadh, Ludhiana, New Delhi, Pantnagar, Rahuri, Sehore, Vijayapura are the map markers in the description of doi:10.21421/D2/YKHI55 (geo_from_source = FALSE; see geo_source).
	Coordinates for Kalaburagi are from the description of doi:10.21421/D2/ZDFKBG, which YKHI55 does not cover.
	Vijayapura is the current name of Bijapur; Kalaburagi is the current name of Gulbarga.
	Other coordinates are approximate research-station locations. 
	Nandyal location estimated: the marker linked for it in the YKHI55 and ZDFKBG descriptions is at Lam, Guntur (80.4347, 16.3613).
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	MISSING: season, irrigation status, fertilizer rates, yield moisture.
	NOT PROCESSED: metadata and description documents except for units; entry numbers; plant counts per plot (PLSTD_Count_PlntPlot), because the plot area is not known.
"

	uri <- "doi:10.21421/D2/RIACZD"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)
	files <- ff[grepl("^Data file of ICVT Kabuli ", basename(ff))]

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;maturity_days;plant_height;seed_weight",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-12-24",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 0
	)



	map_sheet <- function(f, year, vtype) {
		key <- basename(f)
		key <- sub("^Data file of ICVT Kabuli ", "", key)
		key <- trimws(key)
		key <- sub("\\.xlsx$", "", key)
		key <- sub("\\(AICRP\\)", " AICRP", key)
		key <- sub("\\(IARI\\)", " IARI", key)
		if (key == "ICRISAT") key <- "Patancheru"
		key <- trimws(key)
		sheet <- "Data"
		r <- carobiner::read.excel(f, sheet = sheet, fix_names = TRUE, na = "NA", col_types = "text")

		variety <- trimws(r$Entry.name)
		keep <- !is.na(variety) & nzchar(variety) & !grepl("^Note:", variety)
		# Kalyani footer note sits in the flowering column
		fl_raw <- carobiner::pick_variable(r, "DFTFL_Count_day")
		keep <- keep & (is.na(fl_raw) | !grepl("^Note:", fl_raw))
		r <- r[keep, , drop = FALSE]
		variety <- variety[keep]
		n <- nrow(r)
		# pick_variable() is used for columns that are absent from, or spelled differently in, some of the files
		plot <- trimws(r$Plot.no)
		repn <- as.numeric(carobiner::pick_variable(r, "Replication.number"))
		entry <- trimws(carobiner::pick_variable(r, "Entry.number"))
		flow <- as.numeric(carobiner::pick_variable(r, "DFTFL_Count_day"))
		mat <- as.numeric(carobiner::pick_variable(r, "TimMat_Count_day"))
		ht <- as.numeric(carobiner::pick_variable(r, "PLHGT_Av_cm"))
		yd <- as.numeric(r$SY_Comp_kgha)
		hsw <- as.numeric(r$SDWT_100Wgh_g)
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
			seed_weight = hsw * 10, # source is 100-seed weight in g; Carob uses g/1000 seeds.
			yield = yd,
			yield_part = "seed",
			planting_date = year,
			harvest_date = as.character(as.integer(year) + 1),
			trial_id = key,
			on_farm = FALSE,
			is_survey = FALSE
		)
		list(d = d)
	}

	mapped <- lapply(files, map_sheet, year = "2017", vtype = "kabuli")
	d <- do.call(carobiner::bindr, lapply(mapped, `[[`, "d"))

	d$location[d$location == "Vijayapur"] <- "Vijayapura"

	geo <- data.frame(
		location = c("Adilabad", "Dholi", "Durgapura", "Hisar", "Patancheru", "Indore", "Jhansi", "Junagadh", "Kalaburagi", "Kalyani", "Kanpur", "Keonjhar", "Kota", "Ludhiana", "Nandyal", "New Delhi", "Pantnagar", "Rahuri", "Sehore", "Vijayapura"),
		adm1 = c("Telangana", "Bihar", "Rajasthan", "Haryana", "Telangana", "Madhya Pradesh", "Uttar Pradesh", "Gujarat", "Karnataka", "West Bengal", "Uttar Pradesh", "Odisha", "Rajasthan", "Punjab", "Andhra Pradesh", "NCT of Delhi", "Uttarakhand", "Maharashtra", "Madhya Pradesh", "Karnataka"),
		adm2 = c("Adilabad", "Muzaffarpur", "Jaipur", "Hisar", "Medak", "Indore", "Jhansi", "Junagadh", "Gulbarga", "Nadia", "Kanpur Nagar", "Kendujhar", "Kota", "Ludhiana", "Kurnool", "West", "Udham Singh Nagar", "Ahmadnagar", "Sehore", "Bijapur"),
		longitude = c(78.53, 85.6, 75.793, 75.7057, 78.275, 75.89, 78.57, 70.4491, 76.8729, 88.426, 80.307, 85.576, 75.941, 75.8075, 78.478, 77.1611, 79.4881, 74.6476, 77.0648, 75.7449),
		latitude = c(19.66, 25.98, 26.8424, 29.1504, 17.511, 22.71, 25.45, 21.5072, 17.3114, 22.989, 26.491, 21.632, 25.133, 30.9027, 15.465, 28.6261, 29.0231, 19.3479, 23.1878, 16.7662),
		geo_from_source = FALSE,
		geo_uncertainty = c(5000, 5000, 1000, 1000, 5000, 5000, 5000, 1000, 1000, 5000, 5000, 5000, 5000, 1000, 5000, 1000, 1000, 1000, 1000, 1000),
		geo_source = c(NA, NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", NA, NA, NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/ZDFKBG", NA, NA, NA, NA, "doi:10.21421/D2/YKHI55", NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55")
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
