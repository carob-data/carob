# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea Varietal Trials (ICVTs) – Desi for Year 2016-17

This dataset contains the phenotypic data on chickpea - Desi improvement at ICRISAT. Chickpea breeding program of ICRISAT supplied samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker-assisted backcross lines, near-isogenic lines and other genotypes for evaluation by partners during 2016-17. Twenty entries with a local check were evaluated in two replication following RCBD design, the entries evaluated were uniform across the location except for local checks. The phenotypic evaluation data was received from all locations and were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the phenotypic performance at respective locations.
"

issues <- "
	Durgapura Entry.name and phenology columns are numerically misaligned; kept as labeled.
	Bijapur and Vijayapur files are nearly identical; both kept.
	Badnapur phenology and seed weight are present only on the first 20 rows.
"

notes <- "
	ICVT desi season 2016-17; planting_date is 2016 and harvest_date is 2017, following the season label.
	Coordinates for Bijapur, Coimbatore, Durgapura, Hisar, Jabalpur, Junagadh, Ludhiana, New Delhi, Pantnagar, Rahuri, Ranchi, Sabour, Sehore, Vijayapura are the map markers in the description of doi:10.21421/D2/YKHI55 (geo_from_source = FALSE; see geo_source).
	Coordinates for Gulbarga are from the description of doi:10.21421/D2/ZDFKBG, which YKHI55 does not cover.
	Vijayapura is the current name of Bijapur.
	Other coordinates are approximate.
	The dataset description has no coordinates.
	Nandyal location estimated: the marker linked for it in the YKHI55 and ZDFKBG descriptions is at Lam, Guntur (80.4347, 16.3613).
	The yield and 100-seed weight columns are exchanged in the source files of Dharwad AICRP, Gulbarga, and Jhansi (as labeled, yield is 13.6-190 kg/ha and 100-seed weight is 994-3208 g); they were swapped back.
	The 100-seed weight of JG 16 at Jhansi in rep 2 was corrected from 190 to 19.0 g; it is 19.9 g in rep 1.
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	MISSING: season, irrigation status, fertilizer rates, yield moisture.
	NOT PROCESSED: metadata and description documents except for units; entry numbers; plant counts per plot (PLSTD_Count_PlntPlot), because the plot area is not known.
"

	uri <- "doi:10.21421/D2/TCCVS7"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)
	files <- ff[grepl("^Data file of ICVT-Desi ", basename(ff))]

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
		key <- sub("^Data file of ICVT-Desi ", "", key)
		key <- trimws(key)
		key <- sub("\\.xlsx$", "", key)
		if (key == "ICRISAT") key <- "Patancheru"
		key <- sub("\\(AICRP\\)", " AICRP", key)
		key <- sub("\\(IARI\\)", " IARI", key)
		key <- trimws(key)
		sheet <- "Data"
		r <- carobiner::read.excel(f, sheet = sheet, fix_names = TRUE, na = "NA", col_types = "text")

		variety <- trimws(r$Entry.name)
		keep <- !is.na(variety) & nzchar(variety) & !grepl("^Note:", variety)
		# Kalyani footer note sits in the flowering column
		fl_raw <- r$DFTFL_Count_day
		keep <- keep & (is.na(fl_raw) | !grepl("^Note:", fl_raw))
		r <- r[keep, , drop = FALSE]
		variety <- variety[keep]
		n <- nrow(r)
		# pick_variable() is used for columns that are absent from, or spelled differently in, some of the files
		plot <- trimws(r$Plot.no)
		repn <- as.numeric(r$Replication.number)
		entry <- trimws(r$Entry.number)
		# Ludhiana flowering days start with a non-breaking space
		flow <- as.numeric(gsub("\u00a0", "", r$DFTFL_Count_day))
		mat <- as.numeric(carobiner::pick_variable(r, "TimMat_Count_day"))
		ht <- as.numeric(carobiner::pick_variable(r, "PLHGT_Av_cm"))
		yd <- as.numeric(r$SY_Comp_kgha)
		hsw <- as.numeric(carobiner::pick_variable(r, "SDWT_100Wgh_g"))
		# yield and 100-seed weight are exchanged in these files
		if (key %in% c("Dharwad AICRP", "Gulbarga", "Jhansi")) {
			yd <- as.numeric(r$SDWT_100Wgh_g)
			hsw <- as.numeric(r$SY_Comp_kgha)
		}
		# missing decimal point for JG 16 in rep 2; it is 19.9 in rep 1
		if (key == "Jhansi") hsw[which(hsw == 190)] <- 19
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

	mapped <- lapply(files, map_sheet, year = "2016", vtype = "desi")
	d <- do.call(carobiner::bindr, lapply(mapped, `[[`, "d"))

	# trial_id keeps the AICRP and IARI suffixes
	d$location <- sub(" (AICRP|IARI)$", "", d$location)
	d$location[d$location == "Vijayapur"] <- "Vijayapura"

	geo <- data.frame(
		location = c("Adilabad", "Badnapur", "Banswara", "Bijapur", "Coimbatore", "Dharwad", "Dholi", "Durgapura", "Gulbarga", "Hisar", "Patancheru", "Indore", "Jabalpur", "Jhansi", "Junagadh", "Kalyani", "Kanpur", "Keonjhar", "Kota", "Ludhiana", "Nandyal", "New Delhi", "Pantnagar", "Rahuri", "Raipur", "Ranchi", "Sabour", "Sehore", "Shillongani", "Vijayapura"),
		adm1 = c("Telangana", "Maharashtra", "Rajasthan", "Karnataka", "Tamil Nadu", "Karnataka", "Bihar", "Rajasthan", "Karnataka", "Haryana", "Telangana", "Madhya Pradesh", "Madhya Pradesh", "Uttar Pradesh", "Gujarat", "West Bengal", "Uttar Pradesh", "Odisha", "Rajasthan", "Punjab", "Andhra Pradesh", "NCT of Delhi", "Uttarakhand", "Maharashtra", "Chhattisgarh", "Jharkhand", "Bihar", "Madhya Pradesh", "Assam", "Karnataka"),
		adm2 = c("Adilabad", "Jalna", "Banswara", "Bijapur", "Coimbatore", "Dharwad", "Muzaffarpur", "Jaipur", "Gulbarga", "Hisar", "Medak", "Indore", "Jabalpur", "Jhansi", "Junagadh", "Nadia", "Kanpur Nagar", "Kendujhar", "Kota", "Ludhiana", "Kurnool", "West", "Udham Singh Nagar", "Ahmadnagar", "Raipur", "Ranchi", "Bhagalpur", "Sehore", "Nagaon", "Bijapur"),
		longitude = c(78.53, 75.705, 74.38, 75.7449, 76.9318, 74.984, 85.6, 75.793, 76.8729, 75.7057, 78.275, 75.89, 79.954, 78.57, 70.4491, 88.426, 80.307, 85.576, 75.941, 75.8075, 78.478, 77.1611, 79.4881, 74.6476, 81.712, 85.3156, 87.0479, 77.0648, 92.641, 75.7449),
		latitude = c(19.66, 19.869, 23.511, 16.7662, 11.0156, 15.489, 25.98, 26.8424, 17.3114, 29.1504, 17.511, 22.71, 23.2072, 25.45, 21.5072, 22.989, 26.491, 21.632, 25.133, 30.9027, 15.465, 28.6261, 29.0231, 19.3479, 21.232, 23.4425, 25.2372, 23.1878, 26.364, 16.7662),
		geo_from_source = FALSE,
		geo_uncertainty = c(5000, 5000, 5000, 1000, 1000, 5000, 5000, 1000, 1000, 1000, 5000, 5000, 1000, 5000, 1000, 5000, 5000, 5000, 5000, 1000, 5000, 1000, 1000, 1000, 5000, 1000, 1000, 1000, 5000, 1000),
		geo_source = c(NA, NA, NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", NA, NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/ZDFKBG", "doi:10.21421/D2/YKHI55", NA, NA, "doi:10.21421/D2/YKHI55", NA, "doi:10.21421/D2/YKHI55", NA, NA, NA, NA, "doi:10.21421/D2/YKHI55", NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", NA, "doi:10.21421/D2/YKHI55")
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
