# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trial_year: first year of the workbook trial season.

# DUPLICATE scripts in scripts/_rejected/varieties_other:
# doi:10.21421/D2/FNJ9RG — title: Junagadh; matching sheet: Banswara (40/40 rows).
# doi:10.21421/D2/QLXF9U — title: IARI New Delhi; matching sheet: Dharwad RRC (40/40 rows).
# doi:10.21421/D2/EZMGHX — title: Ludhiana; matching sheet: Durgapura (40/40 rows).
# doi:10.21421/D2/S1FNJ2 — title: Sabour; matching sheet: ICRISAT (40/40 rows).
# doi:10.21421/D2/RR5N1Y — title: Ranchi; matching sheet: Kota (40/40 rows).
# doi:10.21421/D2/DFDYWS — title: Nandyal; matching sheet: Lam (40 rows within 60).
# doi:10.21421/D2/FPQQAE — title: Samba; matching sheet: Ludhiana (40/40 rows).
# doi:10.21421/D2/0ABH9J — title: Raipur; matching sheet: Raipur (40/40 rows).
# doi:10.21421/D2/8C4QHS — title: Kota; matching sheet: Ranchi (40/40 rows).
# doi:10.21421/D2/YXAUVY — title: Rahuri; matching sheet: Coimbatore (40/40 shared records; 20 seed-weight values absent in standalone file).
# doi:10.21421/D2/TXW5KV — title: Sehore; matching sheet: Hisar (40/40 rows; combined sheet has 20 additional rep-3 rows).
# doi:10.21421/D2/5AWIKE — title: Patancheru; matching sheet: Nandyal (40/40 rows; combined sheet has 20 additional rep-3 rows).
# doi:10.21421/D2/7CJVRE — title: Pantnagar; matching sheet: Rahuri (40/40 rows).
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
	ICVT desi trial year 2015; trial_year is the first year of the trial label.
	Location from each file name and variety_type desi from the title; the data have no such columns.
	Station coordinates are research-station gazetteer points checked against GADM 4.1 (geo_from_source = FALSE).
	on_farm set FALSE because each file is named for a research station; farmer trials are not identified.
	100-seed weight (g) multiplied by 10 to seed_weight (g/1000 seeds).
	Entries 19 and 20 are the checks in every file; marked in variety_traits.
	Sehore 100-seed weight not used: it equals 4.167 x yield in all rows.
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	Missing yield values were kept as NA.
	MISSING: season, irrigated, fertilizer, planting and harvest dates, yield moisture.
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
		response_vars = "yield",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-24",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 1
	)

	f1 <- ff[basename(ff) == "ICVT Desi Banswara 2015-16.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f2 <- ff[basename(ff) == "ICVT Desi Bijapur 2015-16.xlsx"]
	r2 <- carobiner::read.excel(f2, sheet = "Corrected", fix_names = TRUE, na = "NA", col_types = "text")
	f3 <- ff[basename(ff) == "ICVT Desi Coimbatore 2015-16.xlsx"]
	r3 <- carobiner::read.excel(f3, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f4 <- ff[basename(ff) == "ICVT Desi Dharwad RRC 2015-16.xlsx"]
	r4 <- carobiner::read.excel(f4, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f5 <- ff[basename(ff) == "ICVT Desi Durgapura 2015-16.xlsx"]
	r5 <- carobiner::read.excel(f5, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f6 <- ff[basename(ff) == "ICVT Desi Hisar 2015-16.xlsx"]
	r6 <- carobiner::read.excel(f6, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f7 <- ff[basename(ff) == "ICVT Desi ICRISAT 2015-16.xlsx"]
	r7 <- carobiner::read.excel(f7, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f8 <- ff[basename(ff) == "ICVT Desi Indore 2015-16.xlsx"]
	r8 <- carobiner::read.excel(f8, sheet = "Corrected", fix_names = TRUE, na = "NA", col_types = "text")
	f9 <- ff[basename(ff) == "ICVT Desi Junagadh 2015-16.xlsx"]
	r9 <- carobiner::read.excel(f9, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f10 <- ff[basename(ff) == "ICVT Desi Kalyani 2015-16.xlsx"]
	r10 <- carobiner::read.excel(f10, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f11 <- ff[basename(ff) == "ICVT Desi Kanpur 2015-16.xlsx"]
	r11 <- carobiner::read.excel(f11, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f12 <- ff[basename(ff) == "ICVT Desi Kota 2015-16.xlsx"]
	r12 <- carobiner::read.excel(f12, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f13 <- ff[basename(ff) == "ICVT Desi Lam 2015-16.xlsx"]
	r13 <- carobiner::read.excel(f13, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f14 <- ff[basename(ff) == "ICVT Desi Ludhiana 2015-16.xlsx"]
	r14 <- carobiner::read.excel(f14, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f15 <- ff[basename(ff) == "ICVT Desi Nandyal 2015-16.xlsx"]
	r15 <- carobiner::read.excel(f15, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f16 <- ff[basename(ff) == "ICVT Desi New Delhi IARI 2015-16.xlsx"]
	r16 <- carobiner::read.excel(f16, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f17 <- ff[basename(ff) == "ICVT Desi Pantnagar 2015-16.xlsx"]
	r17 <- carobiner::read.excel(f17, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f18 <- ff[basename(ff) == "ICVT Desi Rahuri 2015-16.xlsx"]
	r18 <- carobiner::read.excel(f18, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f19 <- ff[basename(ff) == "ICVT Desi Raipur 2015-16.xlsx"]
	r19 <- carobiner::read.excel(f19, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f20 <- ff[basename(ff) == "ICVT Desi Ranchi 2015-16.xlsx"]
	r20 <- carobiner::read.excel(f20, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f21 <- ff[basename(ff) == "ICVT Desi Sabour 2015-16.xlsx"]
	r21 <- carobiner::read.excel(f21, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f22 <- ff[basename(ff) == "ICVT Desi Samba 2015-16.xlsx"]
	r22 <- carobiner::read.excel(f22, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f23 <- ff[basename(ff) == "ICVT Desi Sehore 2015-16.xlsx"]
	r23 <- carobiner::read.excel(f23, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f24 <- ff[basename(ff) == "ICVT Desi Shillongani 2015-16.xlsx"]
	r24 <- carobiner::read.excel(f24, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")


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
		# entries 19 and 20 are the checks in all 24 files (many names are marked Ch, LC or Check)
		chk <- as.numeric(entry) %in% c(19, 20)
		d <- data.frame(
			country = "India",
			location = key,
			crop = "chickpea",
			variety = variety,
			variety_type = vtype,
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

	m1 <- map_sheet(r1, "Banswara", "2015", "desi")
	m2 <- map_sheet(r2, "Bijapur", "2015", "desi")
	m3 <- map_sheet(r3, "Coimbatore", "2015", "desi")
	m4 <- map_sheet(r4, "Dharwad", "2015", "desi")
	m5 <- map_sheet(r5, "Durgapura", "2015", "desi")
	m6 <- map_sheet(r6, "Hisar", "2015", "desi")
	m7 <- map_sheet(r7, "Patancheru", "2015", "desi")
	m8 <- map_sheet(r8, "Indore", "2015", "desi")
	m9 <- map_sheet(r9, "Junagadh", "2015", "desi")
	m10 <- map_sheet(r10, "Kalyani", "2015", "desi")
	m11 <- map_sheet(r11, "Kanpur", "2015", "desi")
	m12 <- map_sheet(r12, "Kota", "2015", "desi")
	m13 <- map_sheet(r13, "Lam", "2015", "desi")
	m14 <- map_sheet(r14, "Ludhiana", "2015", "desi")
	m15 <- map_sheet(r15, "Nandyal", "2015", "desi")
	m16 <- map_sheet(r16, "New Delhi", "2015", "desi")
	m17 <- map_sheet(r17, "Pantnagar", "2015", "desi")
	m18 <- map_sheet(r18, "Rahuri", "2015", "desi")
	m19 <- map_sheet(r19, "Raipur", "2015", "desi")
	m20 <- map_sheet(r20, "Ranchi", "2015", "desi")
	m21 <- map_sheet(r21, "Sabour", "2015", "desi")
	m22 <- map_sheet(r22, "Samba", "2015", "desi")
	m23 <- map_sheet(r23, "Sehore", "2015", "desi")
	m24 <- map_sheet(r24, "Shillongani", "2015", "desi")

	d <- carobiner::bindr(m1$d, m2$d, m3$d, m4$d, m5$d, m6$d, m7$d, m8$d, m9$d, m10$d, m11$d, m12$d, m13$d, m14$d, m15$d, m16$d, m17$d, m18$d, m19$d, m20$d, m21$d, m22$d, m23$d, m24$d)
	# Sehore "Hundred seed weight" equals 4.167 x yield in all rows, so it is not seed weight
	d$seed_weight[d$location == "Sehore"] <- NA
	
	longs <- Filter(Negate(is.null), list(m1$long, m2$long, m3$long, m4$long, m5$long, m6$long, m7$long, m8$long, m9$long, m10$long, m11$long, m12$long, m13$long, m14$long, m15$long, m16$long, m17$long, m18$long, m19$long, m20$long, m21$long, m22$long, m23$long, m24$long))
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
