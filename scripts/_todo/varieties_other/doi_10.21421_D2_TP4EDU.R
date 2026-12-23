# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trial_year: first year of the workbook trial season.
# score_label: original disease or insect score column label.

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea Varietal Trials (ICVTs) – Kabuli for Year 2016-17

This dataset contains the phenotypic data on chickpea - Kabuli improvement at ICRISAT. Chickpea breeding program of ICRISAT supplied samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker-assisted backcross lines, near-isogenic lines and other genotypes for evaluation by partners during 2016-17. Twenty entries with a local check were evaluated in two replication following RCBD design, the entries evaluated were uniform across the location except for local checks. The phenotypic evaluation data was received from all locations and were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the phenotypic performance at respective locations.
"

issues <- "
	seed_weight exceeds 1000 g where 100-seed weight looks swapped with yield; kept.
	Hisar, Jhansi, Nandyal, Pantnagar, and Sehore yield and seed weight look swapped.
	Keonjhar yield is 29-42 kg/ha and seed weight is mixed; kept as labeled.
	Kanpur yield includes 0; kept as reported.
	Durgapura phenology is present on only 20 of 40 rows.
"

notes <- "
	ICVT kabuli trial year 2016; trial_year is the first year of the trial label.
	Station coordinates are research-station gazetteer points checked against GADM 4.1 (geo_from_source = FALSE).
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	100-seed weight (g) multiplied by 10 to seed_weight (g/1000 seeds).
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	MISSING: season, irrigated, fertilizer, planting and harvest dates, yield moisture.
	NOT PROCESSED: metadata and description documents except for units; entry numbers.
"

	uri <- "doi:10.21421/D2/TP4EDU"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Data file of ICVT-Kabuli Adilabad.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f2 <- ff[basename(ff) == "Data file of ICVT-Kabuli Badnapur.xlsx"]
	r2 <- carobiner::read.excel(f2, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f3 <- ff[basename(ff) == "Data file of ICVT-Kabuli Bijapur.xlsx"]
	r3 <- carobiner::read.excel(f3, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f4 <- ff[basename(ff) == "Data file of ICVT-Kabuli Dharwad(AICRP).xlsx"]
	r4 <- carobiner::read.excel(f4, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f5 <- ff[basename(ff) == "Data file of ICVT-Kabuli Dharwad(IARI).xlsx"]
	r5 <- carobiner::read.excel(f5, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f6 <- ff[basename(ff) == "Data file of ICVT-Kabuli Dholi.xlsx"]
	r6 <- carobiner::read.excel(f6, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f7 <- ff[basename(ff) == "Data file of ICVT-Kabuli Durgapura.xlsx"]
	r7 <- carobiner::read.excel(f7, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f8 <- ff[basename(ff) == "Data file of ICVT-Kabuli Gulbarga.xlsx"]
	r8 <- carobiner::read.excel(f8, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f9 <- ff[basename(ff) == "Data file of ICVT-Kabuli Hisar.xlsx"]
	r9 <- carobiner::read.excel(f9, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f10 <- ff[basename(ff) == "Data file of ICVT-Kabuli ICRISAT.xlsx"]
	r10 <- carobiner::read.excel(f10, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f11 <- ff[basename(ff) == "Data file of ICVT-Kabuli Indore.xlsx"]
	r11 <- carobiner::read.excel(f11, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f12 <- ff[basename(ff) == "Data file of ICVT-Kabuli Jhansi.xlsx"]
	r12 <- carobiner::read.excel(f12, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f13 <- ff[basename(ff) == "Data file of ICVT-Kabuli Junagadh.xlsx"]
	r13 <- carobiner::read.excel(f13, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f14 <- ff[basename(ff) == "Data file of ICVT-Kabuli Kanpur.xlsx"]
	r14 <- carobiner::read.excel(f14, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f15 <- ff[basename(ff) == "Data file of ICVT-Kabuli Keonjhar.xlsx"]
	r15 <- carobiner::read.excel(f15, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f16 <- ff[basename(ff) == "Data file of ICVT-Kabuli Ludhiana.xlsx"]
	r16 <- carobiner::read.excel(f16, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f17 <- ff[basename(ff) == "Data file of ICVT-Kabuli Nandyal.xlsx"]
	r17 <- carobiner::read.excel(f17, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f18 <- ff[basename(ff) == "Data file of ICVT-Kabuli New Delhi(IARI).xlsx"]
	r18 <- carobiner::read.excel(f18, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f19 <- ff[basename(ff) == "Data file of ICVT-Kabuli Pantnagar.xlsx"]
	r19 <- carobiner::read.excel(f19, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f20 <- ff[basename(ff) == "Data file of ICVT-Kabuli Rahuri.xlsx"]
	r20 <- carobiner::read.excel(f20, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")
	f21 <- ff[basename(ff) == "Data file of ICVT-Kabuli Sehore.xlsx"]
	r21 <- carobiner::read.excel(f21, sheet = "Data", fix_names = TRUE, na = "NA", col_types = "text")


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
	map_sheet <- function(r, key, year, vtype) {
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
			seed_weight = hsw * 10,
			harvest_index = hi,
			yield = yd,
			yield_part = "seed",
			plot_area = area,
			trial_year = year,
			trial_id = key,
			on_farm = FALSE,
			is_survey = FALSE,
			stringsAsFactors = FALSE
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
					severity_scale = "1-8",
					stringsAsFactors = FALSE
				)
			})
			long <- do.call(rbind, parts)
			long <- long[!(is.na(long$disease_severity) & is.na(long$pest_severity)), , drop = FALSE]
		}
		list(d = d, long = long)
	}

	m1 <- map_sheet(r1, "Adilabad", "2016", "kabuli")
	m2 <- map_sheet(r2, "Badnapur", "2016", "kabuli")
	m3 <- map_sheet(r3, "Bijapur", "2016", "kabuli")
	m4 <- map_sheet(r4, "Dharwad AICRP", "2016", "kabuli")
	m5 <- map_sheet(r5, "Dharwad IARI", "2016", "kabuli")
	m6 <- map_sheet(r6, "Dholi", "2016", "kabuli")
	m7 <- map_sheet(r7, "Durgapura", "2016", "kabuli")
	m8 <- map_sheet(r8, "Gulbarga", "2016", "kabuli")
	m9 <- map_sheet(r9, "Hisar", "2016", "kabuli")
	m10 <- map_sheet(r10, "Patancheru", "2016", "kabuli")
	m11 <- map_sheet(r11, "Indore", "2016", "kabuli")
	m12 <- map_sheet(r12, "Jhansi", "2016", "kabuli")
	m13 <- map_sheet(r13, "Junagadh", "2016", "kabuli")
	m14 <- map_sheet(r14, "Kanpur", "2016", "kabuli")
	m15 <- map_sheet(r15, "Keonjhar", "2016", "kabuli")
	m16 <- map_sheet(r16, "Ludhiana", "2016", "kabuli")
	m17 <- map_sheet(r17, "Nandyal", "2016", "kabuli")
	m18 <- map_sheet(r18, "New Delhi", "2016", "kabuli")
	m19 <- map_sheet(r19, "Pantnagar", "2016", "kabuli")
	m20 <- map_sheet(r20, "Rahuri", "2016", "kabuli")
	m21 <- map_sheet(r21, "Sehore", "2016", "kabuli")

	d <- carobiner::bindr(m1$d, m2$d, m3$d, m4$d, m5$d, m6$d, m7$d, m8$d, m9$d, m10$d, m11$d, m12$d, m13$d, m14$d, m15$d, m16$d, m17$d, m18$d, m19$d, m20$d, m21$d)
	longs <- Filter(Negate(is.null), list(m1$long, m2$long, m3$long, m4$long, m5$long, m6$long, m7$long, m8$long, m9$long, m10$long, m11$long, m12$long, m13$long, m14$long, m15$long, m16$long, m17$long, m18$long, m19$long, m20$long, m21$long))
	dlong <- if (length(longs)) do.call(carobiner::bindr, longs) else NULL

	geo <- data.frame(
		location = c("Patancheru", "Bangalore", "Bijapur", "Vijayapur", "Coimbatore", "Durgapura", "Gulbarga", "Kalaburagi", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Mohanpur", "Kalyani", "Nandyal", "Pantnagar", "Rahuri", "Ranchi", "Sabour", "Samba", "Sehore", "New Delhi", "Kanpur", "Kota", "Raipur", "Banswara", "Lam", "Shillongani", "Indore", "Dholi", "Jhansi", "Adilabad", "Badnapur", "Keonjhar", "Madhira", "Dharwad", "Dharwad AICRP", "Dharwad IARI"),
		adm1 = c("Telangana", "Karnataka", "Karnataka", "Karnataka", "Tamil Nadu", "Rajasthan", "Karnataka", "Karnataka", "Haryana", "Madhya Pradesh", "Gujarat", "Punjab", "West Bengal", "West Bengal", "Andhra Pradesh", "Uttarakhand", "Maharashtra", "Jharkhand", "Bihar", "Jammu and Kashmir", "Madhya Pradesh", "NCT of Delhi", "Uttar Pradesh", "Rajasthan", "Chhattisgarh", "Rajasthan", "Andhra Pradesh", "Assam", "Madhya Pradesh", "Bihar", "Uttar Pradesh", "Telangana", "Maharashtra", "Odisha", "Telangana", "Karnataka", "Karnataka", "Karnataka"),
		adm2 = c("Medak", "Bangalore", "Bijapur", "Bijapur", "Coimbatore", "Jaipur", "Gulbarga", "Gulbarga", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Nadia", "Nadia", "Kurnool", "Udham Singh Nagar", "Ahmadnagar", "Ranchi", "Bhagalpur", "Samba", "Sehore", "West", "Kanpur Nagar", "Kota", "Raipur", "Banswara", "Guntur", "Nagaon", "Indore", "Muzaffarpur", "Jhansi", "Adilabad", "Jalna", "Kendujhar", "Khammam", "Dharwad", "Dharwad", "Dharwad"),
		longitude = c(78.275, 77.576, 75.746, 75.746, 76.936, 75.47, 76.54, 76.54, 75.72, 79.958, 70.458, 75.798, 88.534, 88.426, 78.478, 79.49, 74.647, 85.33, 87.05, 75.12, 77.064, 77.163, 80.307, 75.941, 81.712, 74.38, 80.435, 92.641, 75.89, 85.6, 78.57, 78.53, 75.705, 85.576, 80.367, 74.984, 74.984, 74.984),
		latitude = c(17.511, 13.084, 16.77, 16.77, 11.016, 26.5, 17.32, 17.32, 29.14, 23.216, 21.522, 30.904, 22.945, 22.989, 15.465, 29.02, 19.387, 23.35, 25.25, 32.569, 23.189, 28.637, 26.491, 25.133, 21.232, 23.511, 16.363, 26.364, 22.71, 25.98, 25.45, 19.66, 19.869, 21.632, 16.917, 15.489, 15.489, 15.489),
		stringsAsFactors = FALSE
	)
	# lookup keys are the raw location labels; display names are assigned next
	geo$label <- c(
		"Patancheru", "Bengaluru", "Bijapur", "Vijayapura", "Coimbatore", "Durgapura", "Gulbarga", "Kalaburagi", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Mohanpur", "Kalyani", "Nandyal", "Pantnagar", "Rahuri", "Ranchi", "Sabour", "Samba", "Sehore", "New Delhi", "Kanpur", "Kota", "Raipur", "Banswara", "Lam", "Shillongani", "Indore", "Dholi", "Jhansi", "Adilabad", "Badnapur", "Keonjhar", "Madhira", "Dharwad", "Dharwad", "Dharwad"
	)
	stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$location <- d$label
	d$label <- NULL
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "research station gazetteer"
	d$record_id <- as.integer(seq_len(nrow(d)))
	stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))
	if (!is.null(dlong) && nrow(dlong)) {
		dlong$record_id <- d$record_id[match(paste(dlong$trial_id, dlong$plot_id), paste(d$trial_id, d$plot_id))]
		stopifnot(!anyNA(dlong$record_id))
	}
	keep_col <- vapply(d, function(z) !all(is.na(z)), logical(1))
	d <- d[, keep_col, drop = FALSE]
	resp <- c("yield", "flowering_days", "maturity_days", "plant_height", "seed_weight", "harvest_index", "plant_density")
	resp <- resp[resp %in% names(d)]
	meta$response_vars <- paste(resp, collapse = ";")

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
