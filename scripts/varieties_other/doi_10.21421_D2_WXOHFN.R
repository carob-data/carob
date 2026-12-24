# R script for "carob"
# license: GPL (>=3)

## DUPLICATES — scripts in scripts/_rejected/varieties_other (one dataset per line):
# doi:10.21421/D2/FNJ9RG — title: Junagadh; matching sheet: Banswara (40/40 rows).
# doi:10.21421/D2/QLXF9U — title: IARI New Delhi; matching sheet: Dharwad RRC (40/40 rows).
# doi:10.21421/D2/EZMGHX — title: Ludhiana; matching sheet: Durgapura (40/40 rows).
# doi:10.21421/D2/S1FNJ2 — title: Sabour; matching sheet: ICRISAT (40/40 rows).
# doi:10.21421/D2/RR5N1Y — title: Ranchi; matching sheet: Kota (40/40 rows).
# doi:10.21421/D2/FPQQAE — title: Samba; matching sheet: Ludhiana (40/40 rows).
# doi:10.21421/D2/0ABH9J — title: Raipur; matching sheet: Raipur (40/40 rows).
# doi:10.21421/D2/8C4QHS — title: Kota; matching sheet: Ranchi (40/40 rows).
# doi:10.21421/D2/7CJVRE — title: Pantnagar; matching sheet: Rahuri (40/40 rows).
#
## PARTIAL DUPLICATES:
# doi:10.21421/D2/DFDYWS — title: Nandyal; matching sheet: Lam (40 rows within 60).
# doi:10.21421/D2/YXAUVY — title: Rahuri; matching sheet: Coimbatore (40 shared records; standalone file lacks 20 seed-weight values).
# doi:10.21421/D2/TXW5KV — title: Sehore; matching sheet: Hisar (40 shared rows; combined sheet has 20 additional rep-3 rows).
# doi:10.21421/D2/5AWIKE — title: Patancheru; matching sheet: Nandyal (40 shared rows; combined sheet has 20 additional rep-3 rows).
# doi:10.21421/D2/R6XSTD — title: Durgapura; matching sheet: Indore (40/40 numeric trait rows; accession labels differ by spacing/hyphens and one corrupted check label).
#
# OTHER REJECTED FILE
# doi:10.21421/D2/YAXFMT — title: Kanpur; entry, phenology, and height match Sehore, but reported yield aligns with the combined 100-seed-weight column.

# The standalone titles and combined workbook filenames assign different sites to several identical records. No per-trial location field resolves these conflicts; labels in this combined dataset follow workbook filenames and remain unverified where noted.

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea Varietal Trials (ICVTs) - Desi for Year 2015-16

This dataset contain the phenotypic data on chickpea-desi improvement at ICRISAT. The chickpea breeding materials supplied by ICRISAT have been extensively used by Indian chickpea breeding programs. These breeding materials directly or after further selections have led to release of 42 chickpea cultivars in India. These cultivars have shown high impacts on the area and productivity of chickpea, particularly in southern and central India. Chickpea breeding program of ICRISAT supplied 6,157 samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker assisted backcross lines, near isogenic lines and other genotypes for evaluation by partners during 2015-16.  The phenotypic evaluation data was received from all locations. Trials from various locations were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the performance at respective locations.   Experiment location on Google Map
"

issues <- "
	Location and desi type come only from file names and title; confirmation needed.
	Standalone dataset titles and combined-workbook filenames assign different locations to the identical/subset records listed under ## DUPLICATE. No per-trial location field resolves these conflicts; output locations follow workbook filenames and are uncertain for those records.
	8 Desi-labelled files have ICCV 153xx entries and Kabuli checks (KAK 2, ICCV 2).
	Sehore 100-seed weight matches YAXFMT yield in kg/ha; labelled yield may be g/plot.
	Kalyani footer note says poor or no seed set; note row dropped, yields kept.
"

notes <- "
	Planting and harvest dates are set to 2015 and 2016, respectively, from the 2015-16 season label; exact dates are not reported.
	Location from each file name and variety_type desi from the title; ICRISAT maps to Patancheru, and RRC/IARI suffixes are removed.
	Coordinates for Bijapur, Coimbatore, Durgapura, Hisar, Junagadh, Ludhiana, New Delhi, Pantnagar, Rahuri, Ranchi, Sabour, Sehore are the map markers in the description of doi:10.21421/D2/YKHI55 (geo_from_source = FALSE; see geo_source).
	Coordinates for Samba are from the description of doi:10.21421/D2/ZDFKBG, which YKHI55 does not cover.
	Other coordinates are approximate research-station gazetteer points.
	The map link in the dataset description is dead.
	Nandyal keeps its gazetteer point: the marker linked for it in the YKHI55 and ZDFKBG descriptions is at Lam, Guntur (80.4347, 16.3613).
	on_farm set FALSE because the workbooks identify research stations, not farmer trials.
	Entries 19 and 20 are the checks in every file; marked in variety_traits.
	Sehore 100-seed weight not used: it equals 4.167 x yield in all rows.
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	MISSING: irrigation, fertilizer, and yield moisture.
	NOT PROCESSED: entry numbers.
"

	uri <- "doi:10.21421/D2/WXOHFN"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 2, minor = 2,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield; flowering_days; maturity_days; plant_height; seed_weight; plant_density",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-24",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 1
	)

	files <- ff[grepl('\\.xlsx$', basename(ff))]

	# Return the first matching column, or NA if the sheet lacks it
	pick <- function(r, choices) {
		hit <- intersect(choices, names(r))
		if (!length(hit)) return(rep(NA_character_, nrow(r)))
		as.character(r[[hit[1]]])
	}

	map_sheet <- function(f) {
		filename <- basename(f)
		key <- sub("^ICVT Desi ", "", filename)
		key <- sub(" 2015-16\\.xlsx$", "", key)
		key <- sub(" RRC$", "", key)
		key <- sub(" IARI$", "", key)
		if (key == "ICRISAT") key <- "Patancheru"
		sheet <- if (key %in% c("Bijapur", "Indore")) "Corrected" else "Final"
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
		repn <- as.numeric(pick(r, c("Rep", "Replication.number", "Replication.Number", "Replicatio.number", "Replicaion.number")))
		entry <- trimws(pick(r, c("Entry", "Entry.no", "Entry.No", "Entry.number")))
		flow <- as.numeric(pick(r, c("Days.to.50.percent.flowering", "Days.to.50.perecent.flowering", "Date.of.Flowering", "DFTFL_Count_day", "DF")))
		mat <- as.numeric(pick(r, c("Days.to.maturity", "Days.to.maturirty", "Date.of.Maturity", "TimMat_Count_day", "DM")))
		ht <- as.numeric(pick(r, c("Plant.height", "PLHT", "HT1", "PLHGT_Av_cm")))
		yd <- as.numeric(pick(r, c("Seed.yield", "Yield.in.Kg.per.Ha", "Ylkgha", "SY_Comp_kgha")))
		gplot <- as.numeric(pick(r, c("Seed.yield.per.plot", "Yldg", "yldg", "Yidg")))
		hsw <- as.numeric(pick(r, c("Hundred.seed.weight", "Hundred.sdwt", "Hundredsdwt", "SDWT_100Wgh_g", "X100SDWT")))
		pce <- as.numeric(pick(r, c("Plant.count.at.emergence", "PCE")))
		pch <- as.numeric(pick(r, c("Plant.count.at.harvest", "PCH", "PLSTD_Count_PlntPlot", "PLSD")))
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
		# entries 19 and 20 are the checks in all 24 files (many names are marked Ch, LC or Check)
		chk <- as.numeric(entry) %in% c(19, 20)
		d <- data.frame(
			country = "India",
			location = key,
			planting_date = "2015",
			harvest_date = "2016",
			crop = "chickpea",
			variety = variety,
			variety_type = "desi",
			variety_traits = ifelse(chk, "check", NA_character_),
			treatment = variety,
			rep = as.integer(repn),
			plot_id = pid,
			flowering_days = flow,
			maturity_days = mat,
			plant_height = ht,
			plant_density = dens,
			seed_weight = hsw * 10, # 100-seed weight -> 1000-seed weight.
			yield = yd,
			yield_part = "seed",
			plot_area = area,
			trial_id = key,
			on_farm = FALSE, # each file is named for a research station
			is_survey = FALSE
		)
		d
	}

	d <- do.call(carobiner::bindr, lapply(files, map_sheet))
	# Sehore "Hundred seed weight" equals 4.167 x yield in all rows, so it is not seed weight
	d$seed_weight[d$location == "Sehore"] <- NA
	
	geo <- data.frame(
		location = c("Banswara", "Bijapur", "Coimbatore", "Dharwad", "Durgapura", "Hisar", "Patancheru", "Indore", "Junagadh", "Kalyani", "Kanpur", "Kota", "Lam", "Ludhiana", "Nandyal", "New Delhi", "Pantnagar", "Rahuri", "Raipur", "Ranchi", "Sabour", "Samba", "Sehore", "Shillongani"),
		adm1 = c("Rajasthan", "Karnataka", "Tamil Nadu", "Karnataka", "Rajasthan", "Haryana", "Telangana", "Madhya Pradesh", "Gujarat", "West Bengal", "Uttar Pradesh", "Rajasthan", "Andhra Pradesh", "Punjab", "Andhra Pradesh", "NCT of Delhi", "Uttarakhand", "Maharashtra", "Chhattisgarh", "Jharkhand", "Bihar", "Jammu and Kashmir", "Madhya Pradesh", "Assam"),
		adm2 = c("Banswara", "Bijapur", "Coimbatore", "Dharwad", "Jaipur", "Hisar", "Medak", "Indore", "Junagadh", "Nadia", "Kanpur Nagar", "Kota", "Guntur", "Ludhiana", "Kurnool", "West", "Udham Singh Nagar", "Ahmadnagar", "Raipur", "Ranchi", "Bhagalpur", "Samba", "Sehore", "Nagaon"),
		longitude = c(74.38, 75.7449, 76.9318, 74.984, 75.793, 75.7057, 78.275, 75.89, 70.4491, 88.426, 80.307, 75.941, 80.435, 75.8075, 78.478, 77.1611, 79.4881, 74.6476, 81.712, 85.3156, 87.0479, 75.1107, 77.0648, 92.641),
		latitude = c(23.511, 16.7662, 11.0156, 15.489, 26.8424, 29.1504, 17.511, 22.71, 21.5072, 22.989, 26.491, 25.133, 16.363, 30.9027, 15.465, 28.6261, 29.0231, 19.3479, 21.232, 23.4425, 25.2372, 32.5539, 23.1878, 26.364),
		geo_from_source = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
		geo_uncertainty = c(5000, 1000, 1000, 5000, 1000, 1000, 5000, 5000, 1000, 5000, 5000, 5000, 5000, 1000, 5000, 1000, 1000, 1000, 5000, 1000, 1000, 1000, 1000, 5000),
		geo_source = c("research station gazetteer", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "research station gazetteer", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "research station gazetteer", "research station gazetteer", "doi:10.21421/D2/YKHI55", "research station gazetteer", "research station gazetteer", "research station gazetteer", "research station gazetteer", "doi:10.21421/D2/YKHI55", "research station gazetteer", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "research station gazetteer", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/YKHI55", "doi:10.21421/D2/ZDFKBG", "doi:10.21421/D2/YKHI55", "research station gazetteer")
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))
	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
