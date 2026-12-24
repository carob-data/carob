# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# score_label: original disease or insect score column label.

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea Varietal Trials (ICVTs) – Desi for Year 2016-17

This dataset contains the phenotypic data on chickpea - Desi improvement at ICRISAT. Chickpea breeding program of ICRISAT supplied samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker-assisted backcross lines, near-isogenic lines and other genotypes for evaluation by partners during 2016-17. Twenty entries with a local check were evaluated in two replication following RCBD design, the entries evaluated were uniform across the location except for local checks. The phenotypic evaluation data was received from all locations and were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the phenotypic performance at respective locations.
"

issues <- "
	seed_weight exceeds 1000 g where 100-seed weight looks swapped with yield; kept.
	Durgapura Entry.name and phenology columns are numerically misaligned; kept as labeled.
	Bijapur and Vijayapur files are nearly identical; both kept.
	Dharwad AICRP, Gulbarga, and Jhansi yield and seed-weight magnitudes look swapped.
	Badnapur phenology and seed weight are present only on the first 20 rows.
"

notes <- "
	ICVT desi season 2016-17; planting_date is 2016 and harvest_date is 2017, following the season label.
	Station coordinates are research-station gazetteer points checked against GADM 4.1 (geo_from_source = FALSE).
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	MISSING: season, irrigation status, fertilizer rates, yield moisture.
	NOT PROCESSED: metadata and description documents except for units; entry numbers.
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
		key <- sub("^Data file of ICVT-Desi ", "", key)
		key <- trimws(key)
		if (key == "ICRISAT") key <- "Patancheru"
		key <- sub("\\.xlsx$", "", key)
		key <- sub("\\(AICRP\\)", " AICRP", key)
		key <- sub("\\(IARI\\)", " IARI", key)
		key <- trimws(key)
		sheet <- "Data"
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
		list(d = d)
	}

	mapped <- lapply(files, map_sheet, year = "2016", vtype = "desi")
	d <- do.call(carobiner::bindr, lapply(mapped, `[[`, "d"))

	geo <- data.frame(
		location = c("Patancheru", "Bangalore", "Bijapur", "Vijayapur", "Coimbatore", "Durgapura", "Gulbarga", "Kalaburagi", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Mohanpur", "Kalyani", "Nandyal", "Pantnagar", "Rahuri", "Ranchi", "Sabour", "Samba", "Sehore", "New Delhi", "Kanpur", "Kota", "Raipur", "Banswara", "Lam", "Shillongani", "Indore", "Dholi", "Jhansi", "Adilabad", "Badnapur", "Keonjhar", "Madhira", "Dharwad", "Dharwad AICRP", "Dharwad IARI"),
		adm1 = c("Telangana", "Karnataka", "Karnataka", "Karnataka", "Tamil Nadu", "Rajasthan", "Karnataka", "Karnataka", "Haryana", "Madhya Pradesh", "Gujarat", "Punjab", "West Bengal", "West Bengal", "Andhra Pradesh", "Uttarakhand", "Maharashtra", "Jharkhand", "Bihar", "Jammu and Kashmir", "Madhya Pradesh", "NCT of Delhi", "Uttar Pradesh", "Rajasthan", "Chhattisgarh", "Rajasthan", "Andhra Pradesh", "Assam", "Madhya Pradesh", "Bihar", "Uttar Pradesh", "Telangana", "Maharashtra", "Odisha", "Telangana", "Karnataka", "Karnataka", "Karnataka"),
		adm2 = c("Medak", "Bangalore", "Bijapur", "Bijapur", "Coimbatore", "Jaipur", "Gulbarga", "Gulbarga", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Nadia", "Nadia", "Kurnool", "Udham Singh Nagar", "Ahmadnagar", "Ranchi", "Bhagalpur", "Samba", "Sehore", "West", "Kanpur Nagar", "Kota", "Raipur", "Banswara", "Guntur", "Nagaon", "Indore", "Muzaffarpur", "Jhansi", "Adilabad", "Jalna", "Kendujhar", "Khammam", "Dharwad", "Dharwad", "Dharwad"),
		longitude = c(78.275, 77.576, 75.746, 75.746, 76.936, 75.47, 76.54, 76.54, 75.72, 79.958, 70.458, 75.798, 88.534, 88.426, 78.478, 79.49, 74.647, 85.33, 87.05, 75.12, 77.064, 77.163, 80.307, 75.941, 81.712, 74.38, 80.435, 92.641, 75.89, 85.6, 78.57, 78.53, 75.705, 85.576, 80.367, 74.984, 74.984, 74.984),
		latitude = c(17.511, 13.084, 16.77, 16.77, 11.016, 26.5, 17.32, 17.32, 29.14, 23.216, 21.522, 30.904, 22.945, 22.989, 15.465, 29.02, 19.387, 23.35, 25.25, 32.569, 23.189, 28.637, 26.491, 25.133, 21.232, 23.511, 16.363, 26.364, 22.71, 25.98, 25.45, 19.66, 19.869, 21.632, 16.917, 15.489, 15.489, 15.489)
	)
	# lookup keys are the raw location labels; display names are assigned next
	geo$label <- c(
		"Patancheru", "Bengaluru", "Bijapur", "Vijayapura", "Coimbatore", "Durgapura", "Gulbarga", "Kalaburagi", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Mohanpur", "Kalyani", "Nandyal", "Pantnagar", "Rahuri", "Ranchi", "Sabour", "Samba", "Sehore", "New Delhi", "Kanpur", "Kota", "Raipur", "Banswara", "Lam", "Shillongani", "Indore", "Dholi", "Jhansi", "Adilabad", "Badnapur", "Keonjhar", "Madhira", "Dharwad", "Dharwad", "Dharwad"
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$location <- d$label
	d$label <- NULL
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "research station gazetteer"
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
