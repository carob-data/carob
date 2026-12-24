# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea Varietal Trials (ICVTs) - Kabuli extra large seeded for year 2014-15

This dataset contain the phenotypic data on chickpea-kabuli extra large seeded improvement at ICRISAT. The chickpea breeding materials supplied by ICRISAT have been extensively used by Indian chickpea breeding programs. These breeding materials directly or after further selections have led to release of 40 chickpea cultivars in India. These cultivars have shown high impacts on the area and productivity of chickpea, particularly in southern and central India. Chickpea breeding program of ICRISAT supplied 2,669 samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker assisted backcross lines, near isogenic lines and other genotypes for evaluation by partners during 2014-15.  The phenotypic evaluation data was received from all locations. Trials from various locations were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the performance at respective locations.   Experiment location on Google Map
"

issues <- "
	The source does not say which disease the 'Disease score' (D1, D2) refers to; disease is NA for these.
	The source does not name the insect(s) of the insect damage score; pest_species is 'insect'.
	Nandyal insect damage has decimal values from 1.4 to 25.8, so it is not a 1-8 score (perhaps % damage); severity_scale is NA.
	The files of this dataset do not give a scale for the scores; '1-8' is from the metadata of doi:10.21421/D2/YKHI55 (same season).
	Patancheru harvest index values are ratios; converted to %.
"

notes <- "
	ICVT kabuli season 2014-15; planting_date is 2014 and harvest_date is 2015, following the season label.
	Coordinates for Coimbatore, Hisar, Jabalpur, Ludhiana, Rahuri, Sehore are the map markers in the description of doi:10.21421/D2/YKHI55 (geo_from_source = FALSE; see geo_source).
	Other coordinates are approximate.
	The map link in the dataset description (Patancheru) is dead.
	Nandyal location estimated: the marker linked for it in the YKHI55 and ZDFKBG descriptions is at Lam, Guntur (80.4347, 16.3613).
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	MISSING: season, irrigation status, fertilizer rates, yield moisture.
	NOT PROCESSED: metadata and description documents except for units; entry numbers.
"

	uri <- "doi:10.21421/D2/VOGMYJ"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)
	files <- ff[grepl("^ICVT-Kabuli Extra Large Seed ", basename(ff))]

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 2,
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
		key <- sub("^ICVT-Kabuli Extra Large Seed ", "", key)
		key <- trimws(key)
		key <- sub(" 2014-15\\.xlsx$", "", key)
		key <- trimws(key)
		sheet <- "Final"
		r <- carobiner::read.excel(f, sheet = sheet, fix_names = TRUE, na = "NA", col_types = "text")

		variety <- trimws(carobiner::pick_variable(r, c("Entry.name", "Entry.Name")))
		keep <- !is.na(variety) & nzchar(variety) & !grepl("^Note:", variety)
		# Kalyani footer note sits in the flowering column
		fl_raw <- r$DF
		keep <- keep & (is.na(fl_raw) | !grepl("^Note:", fl_raw))
		r <- r[keep, , drop = FALSE]
		variety <- variety[keep]
		n <- nrow(r)
		# pick_variable() is used for columns that are absent from, or spelled differently in, some of the files
		plot <- trimws(r$Plot)
		repn <- as.numeric(r$Rep)
		entry <- trimws(r$Entry.no)
		flow <- as.numeric(r$DF)
		mat <- as.numeric(r$DM)
		ht <- as.numeric(carobiner::pick_variable(r, "PLHT"))
		yd <- as.numeric(r$Ylkgha)
		gplot <- as.numeric(r$Yldg)
		hsw <- as.numeric(r$Hundredsdwt)
		pce <- as.numeric(carobiner::pick_variable(r, "PCE"))
		pch <- as.numeric(carobiner::pick_variable(r, "PCH"))
		hi <- as.numeric(carobiner::pick_variable(r, "HI"))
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
				# decimals up to 25.8 in Nandyal, not a 1-8 score
				scale <- if (pest && key == "Nandyal") NA_character_ else "1-8"
				data.frame(
					plot_id = pid,
					trial_id = key,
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
		location = c("Coimbatore", "Hisar", "Jabalpur", "Ludhiana", "Nandyal", "Patancheru", "Rahuri", "Sehore"),
		adm1 = c("Tamil Nadu", "Haryana", "Madhya Pradesh", "Punjab", "Andhra Pradesh", "Telangana", "Maharashtra", "Madhya Pradesh"),
		adm2 = c("Coimbatore", "Hisar", "Jabalpur", "Ludhiana", "Kurnool", "Medak", "Ahmadnagar", "Sehore"),
		longitude = c(76.9318, 75.7057, 79.954, 75.8075, 78.478, 78.275, 74.6476, 77.0648),
		latitude = c(11.0156, 29.1504, 23.2072, 30.9027, 15.465, 17.511, 19.3479, 23.1878),
		geo_from_source = FALSE,
		geo_uncertainty = c(1000, 1000, 1000, 1000, 5000, 5000, 1000, 1000),
		geo_source = c("doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", NA, NA, "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55")
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))
	dlong$record_id <- d$record_id[match(paste(dlong$trial_id, dlong$plot_id), paste(d$trial_id, d$plot_id))]
	# stopifnot(!anyNA(dlong$record_id))

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
