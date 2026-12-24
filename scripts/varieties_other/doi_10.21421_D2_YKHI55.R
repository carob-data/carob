# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea varietal trial (ICVT) - Kabuli large seeded for year 2014-15

This dataset contain the phenotypic data on chickpea-kabuli large seeded improvement at ICRISAT. The chickpea breeding materials supplied by ICRISAT have been extensively used by Indian chickpea breeding programs. These breeding materials directly or after further selections have led to release of 40 chickpea cultivars in India. These cultivars have shown high impacts on the area and productivity of chickpea, particularly in southern and central India. Chickpea breeding program of ICRISAT supplied 2,669 samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker assisted backcross lines, near isogenic lines and other genotypes for evaluation by partners during 2014-15.  The phenotypic evaluation data was received from all locations. Trials from various locations were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the performance at respective locations.    Experiment location on Google Map - Patancheru     Experiment location on Google Map - Bijapur     Experiment location on Google Map - Coimbatore     Experiment location on Google Map - Durgapura     Experiment location on Google Map - Hisar     Experiment location on Google Map - Jabalpur     Experiment location on Google Map - Ludhiana     Experiment location on Google Map - Mohanpur     Experiment location on Google Map - Nandyal     Experiment location on Google Map - New Delhi     Experiment location on Google Map - Pantnagar     Experiment location on Google Map - Ranchi     Experiment location on Google Map - Rahuri     Experiment location on Google Map - Sabour     Experiment location on Google Map - Sehore     Experiment location on Google Map - Junagadh
"

issues <- "
	The source does not say which disease the 'Disease score' (D1, D2) refers to; disease is NA for these.
	The source does not name the insect(s) of the insect damage score; pest_species is 'insect'.
	Nandyal insect damage has decimal values from 1.6 to 6.9, so it is not a 1-8 score (perhaps % damage); severity_scale is NA.
	Mohanpur and Sabour disease scores (3, 5, 7, 9) do not fit the 1-8 scale in the metadata; severity_scale '1-9' is inferred from the values.
	Sabour has two disease scores per plot; the source does not explain how they differ. They could be two dates or two diseases. order is the number of the score.
	Pantnagar insect damage scores of 0 and 9 do not fit the 1-8 scale in the metadata; severity_scale '0-9' is inferred from the values.
	The Nandyal map marker in the description (80.4347, 16.3613) is at Lam, Guntur, about 230 km from Nandyal; not used. Confirm the trial location.
	Ranchi file has only replication 3; replications 1 and 2 are absent.
	Durgapura later plots have yield but missing phenology, height, and seed weight.
	Harvest index metadata says %, but Patancheru values are ratios; converted to %.
"

notes <- "
	ICVT kabuli season 2014-15; planting_date is 2014 and harvest_date is 2015, following the season label.
	Coordinates are the markers on the Google maps linked in the dataset description (geo_from_source = TRUE), except for Patancheru and Nandyal.
	Patancheru (dead map link) and Nandyal (misplaced marker) estimated.
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	MISSING: season, irrigation status, fertilizer rates, yield moisture.
	NOT PROCESSED: metadata and description documents except for units; entry numbers.
"

	uri <- "doi:10.21421/D2/YKHI55"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)
	files <- ff[grepl("^ICVT-Kabuli ", basename(ff))]

	meta <- carobiner::get_metadata(uri, path, group, major = 4, minor = 2,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;maturity_days;plant_height;plant_density;seed_weight;harvest_index",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-12-24",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 0
	)



	map_sheet <- function(f, year, vtype) {
		key <- basename(f)
		key <- sub("^ICVT-Kabuli ", "", key)
		key <- trimws(key)
		key <- sub(" 2014-15\\.xlsx$", "", key)
		key <- trimws(key)
		sheet <- if (basename(f) == "ICVT-Kabuli Durgapura 2014-15.xlsx") "Sheet1" else "Final"
		r <- carobiner::read.excel(f, sheet = sheet, fix_names = TRUE, na = "NA", col_types = "text")

		variety <- trimws(r$Entry.name)
		keep <- !is.na(variety) & nzchar(variety) & !grepl("^Note:", variety)
		# Kalyani footer note sits in the flowering column
		fl_raw <- carobiner::pick_variable(r, c("Days.to.50.percent.flowering", "Days.to.50.perecent.flowering"))
		keep <- keep & (is.na(fl_raw) | !grepl("^Note:", fl_raw))
		r <- r[keep, , drop = FALSE]
		variety <- variety[keep]
		n <- nrow(r)
		# pick_variable() is used for columns that are absent from, or spelled differently in, some of the files
		plot <- trimws(carobiner::pick_variable(r, c("Plot.no", "Plot.No")))
		repn <- as.numeric(carobiner::pick_variable(r, c("Replication.number", "Replication.Number")))
		entry <- trimws(carobiner::pick_variable(r, c("Entry.no", "Entry.No")))
		flow <- as.numeric(carobiner::pick_variable(r, c("Days.to.50.percent.flowering", "Days.to.50.perecent.flowering")))
		mat <- as.numeric(carobiner::pick_variable(r, c("Days.to.maturity", "Days.to.maturirty")))
		ht <- as.numeric(carobiner::pick_variable(r, "Plant.height"))
		yd <- as.numeric(r$Seed.yield)
		gplot <- as.numeric(r$Seed.yield.per.plot)
		hsw <- as.numeric(r$Hundred.seed.weight)
		pce <- as.numeric(carobiner::pick_variable(r, "Plant.count.at.emergence"))
		pch <- as.numeric(carobiner::pick_variable(r, "Plant.count.at.harvest"))
		hi <- as.numeric(carobiner::pick_variable(r, "Harvest.Index"))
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
				sc <- as.numeric(r[[cn]])
				dis <- if (grepl("Ascochyta|AB\\.score", cn)) "ascochyta blight" else NA_character_
				pest <- grepl("Insect|INS", cn)
				scale <- "1-8" # from the metadata
				# 1-9 and 0-9 are inferred from the values, not from the source
				if (key %in% c("Mohanpur", "Sabour")) scale <- "1-9"
				if (pest && key == "Pantnagar") scale <- "0-9"
				# decimals in Nandyal, not a 1-8 score
				if (pest && key == "Nandyal") scale <- NA_character_
				data.frame(
					plot_id = pid,
					trial_id = key,
					# "Disease score 1" and "Disease score 2"
					order = if (key == "Sabour") as.integer(sub("Disease.score.", "", cn, fixed = TRUE)) else NA_integer_,
					disease = ifelse(pest, NA_character_, dis),
					disease_severity = ifelse(pest, NA_character_, as.character(sc)),
					pest_severity = ifelse(pest, as.character(sc), NA_character_),
					pest_species = ifelse(pest, "insect", NA_character_),
					severity_scale = scale
				)
			})
			long <- do.call(rbind, parts)
			long <- long[!(is.na(long$disease_severity) & is.na(long$pest_severity)), , drop = FALSE]
		}
		list(d = d, long = long)
	}

	mapped <- lapply(files, map_sheet, year = "2014", vtype = "kabuli")
	d <- do.call(carobiner::bindr, lapply(mapped, `[[`, "d"))
	longs <- Filter(Negate(is.null), lapply(mapped, `[[`, "long"))
	dlong <- do.call(carobiner::bindr, longs)

	geo <- data.frame(
		location = c("Bijapur", "Coimbatore", "Durgapura", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Mohanpur", "Nandyal", "New Delhi", "Pantnagar", "Patancheru", "Rahuri", "Ranchi", "Sabour", "Sehore"),
		adm1 = c("Karnataka", "Tamil Nadu", "Rajasthan", "Haryana", "Madhya Pradesh", "Gujarat", "Punjab", "West Bengal", "Andhra Pradesh", "NCT of Delhi", "Uttarakhand", "Telangana", "Maharashtra", "Jharkhand", "Bihar", "Madhya Pradesh"),
		adm2 = c("Bijapur", "Coimbatore", "Jaipur", "Hisar", "Jabalpur", "Junagadh", "Ludhiana", "Nadia", "Kurnool", "West", "Udham Singh Nagar", "Medak", "Ahmadnagar", "Ranchi", "Bhagalpur", "Sehore"),
		longitude = c(75.7449, 76.9318, 75.793, 75.7057, 79.954, 70.4491, 75.8075, 88.5336, 78.478, 77.1611, 79.4881, 78.275, 74.6476, 85.3156, 87.0479, 77.0648),
		latitude = c(16.7662, 11.0156, 26.8424, 29.1504, 23.2072, 21.5072, 30.9027, 22.9455, 15.465, 28.6261, 29.0231, 17.511, 19.3479, 23.4425, 25.2372, 23.1878),
		geo_from_source = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
		geo_uncertainty = c(1000, 1000, 1000, 1000, 1000, 1000, 1000, 1000, 5000, 1000, 1000, 5000, 1000, 1000, 1000, 1000),
		geo_source = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))
	dlong$record_id <- d$record_id[match(paste(dlong$trial_id, dlong$plot_id), paste(d$trial_id, d$plot_id))]
	# stopifnot(!anyNA(dlong$record_id))

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

