# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# Each individual dataset's 40 records match a sheet or subset here on all shared fields.
# doi:10.21421/D2/GALYOP — title Lam; matches Coimbatore.
# doi:10.21421/D2/OUBXD0 — title Hisar; matches Dharwad RRC.
# doi:10.21421/D2/DWASOE — title Bijapur; matches Durgapura, replications 1-2 of 3.
# doi:10.21421/D2/YL72R4 — title Kalyani; matches Junagadh.
# doi:10.21421/D2/0LZBBY — title Shillongani; matches Lam.
# doi:10.21421/D2/BVQGB4 — title Dharwad RRC; matches Ludhiana.
# doi:10.21421/D2/QAIUFM — title Banswara; matches Madira.
# doi:10.21421/D2/2Z9YA4 — title Coimbatore; matches Nandyal.
# doi:10.21421/D2/VOE1M9 — title Bijapur; matches New Delhi IARI, replications 1-2 of 3.
# The eight Desi-labelled datasets match Kabuli-labelled sheets; intended type and location need confirmation.

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea Varietal Trials (ICVTs) - Kabuli for Year 2015-16

This dataset contain the phenotypic data on chickpea-kabuli improvement at ICRISAT. The chickpea breeding materials supplied by ICRISAT have been extensively used by Indian chickpea breeding programs. These breeding materials directly or after further selections have led to release of 42 chickpea cultivars in India. These cultivars have shown high impacts on the area and productivity of chickpea, particularly in southern and central India. Chickpea breeding program of ICRISAT supplied 6,157 samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker assisted backcross lines, near isogenic lines and other genotypes for evaluation by partners during 2015-16.  The phenotypic evaluation data was received from all locations. Trials from various locations were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the performance at respective locations.   Experiment location on Google Map
"

issues <- "
	All nine individual datasets listed under ## DUPLICATE exactly match 40 collection records; location labels conflict for each.
	Eight individual titles say Desi while matching collection sheets are labeled Kabuli; intended chickpea type is unresolved.
	Some workbooks labeled Kabuli LS contain ICCV 151xx entry numbers, which appear to be Desi material; the intended classification is unclear.
	Rahuri plot 504 has flowering recorded as 445 days; retained as reported.
	Junagadh has yield values as low as 4.2 kg/ha and Nandyal has values up to 6166 kg/ha; retained as reported.
"

notes <- "
	Planting and harvest dates are set to 2015 and 2016, respectively, from the 2015-16 season label; exact dates are not reported.
	Location labels come from workbook filenames. The country is India based on the identified trial locations. Station coordinates are research-station gazetteer points checked against GADM 4.1; geo_from_source is FALSE.
	on_farm set FALSE because the collection describes station-based varietal trials.
	100-seed weight (g) multiplied by 10 to seed_weight (g/1000 seeds).
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	Compared individual datasets by plot, entry, variety, replication, phenology, and all shared measured traits; all 40 records matched.
	Missing yield values were kept as NA.
	MISSING: irrigation, fertilizer, and yield moisture.
	NOT PROCESSED: entry numbers as a separate variable; workbook notes and descriptive metadata beyond the trial title and measured columns.
"

	uri <- "doi:10.21421/D2/F0AN92"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 2,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield; flowering_days; maturity_days; plant_height; seed_weight; plant_density",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-12-24",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "ICVT Kabuli Bijapur 2015.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f2 <- ff[basename(ff) == "ICVT Kabuli Indore 2015R.xlsx"]
	r2 <- carobiner::read.excel(f2, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f3 <- ff[basename(ff) == "ICVT Kabuli LS Coimbatore 2015-16.xlsx"]
	r3 <- carobiner::read.excel(f3, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f4 <- ff[basename(ff) == "ICVT Kabuli LS Dharwad RRC 2015-16.xlsx"]
	r4 <- carobiner::read.excel(f4, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f5 <- ff[basename(ff) == "ICVT Kabuli LS Durgapura 2015-16.xlsx"]
	r5 <- carobiner::read.excel(f5, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f6 <- ff[basename(ff) == "ICVT Kabuli LS Hisar 2015-16.xlsx"]
	r6 <- carobiner::read.excel(f6, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f7 <- ff[basename(ff) == "ICVT Kabuli LS ICRISAT 2015-16.xlsx"]
	r7 <- carobiner::read.excel(f7, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f8 <- ff[basename(ff) == "ICVT Kabuli LS Junagadh 2015-16.xlsx"]
	r8 <- carobiner::read.excel(f8, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f9 <- ff[basename(ff) == "ICVT Kabuli LS Kalyani 2015-16.xlsx"]
	r9 <- carobiner::read.excel(f9, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f10 <- ff[basename(ff) == "ICVT Kabuli LS Lam 2015-16.xlsx"]
	r10 <- carobiner::read.excel(f10, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f11 <- ff[basename(ff) == "ICVT Kabuli LS Ludhiana 2015-16.xlsx"]
	r11 <- carobiner::read.excel(f11, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f12 <- ff[basename(ff) == "ICVT Kabuli LS Madira 2015-16.xlsx"]
	r12 <- carobiner::read.excel(f12, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f13 <- ff[basename(ff) == "ICVT Kabuli LS Nandyal 2015-16.xlsx"]
	r13 <- carobiner::read.excel(f13, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f14 <- ff[basename(ff) == "ICVT Kabuli LS New Delhi IARI 2015-16.xlsx"]
	r14 <- carobiner::read.excel(f14, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f15 <- ff[basename(ff) == "ICVT Kabuli LS Rahuri 2015-16.xlsx"]
	r15 <- carobiner::read.excel(f15, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f16 <- ff[basename(ff) == "ICVT Kabuli LS Samba 2015-16.xlsx"]
	r16 <- carobiner::read.excel(f16, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	f17 <- ff[basename(ff) == "ICVT Kabuli LS Sehore 2015-16.xlsx"]
	r17 <- carobiner::read.excel(f17, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")


	# Return the first matching column, or NA if the sheet lacks it
	pick <- function(r, choices) {
		hit <- intersect(choices, names(r))
		if (!length(hit)) return(rep(NA_character_, nrow(r)))
		as.character(r[[hit[1]]])
	}
	as_num <- function(x) {
		x <- trimws(gsub("\u00a0", "", as.character(x)))
		x[x %in% c("", "NA")] <- NA_character_
		as.numeric(x)
	}
	map_sheet <- function(r, key, vtype) {
		variety <- trimws(pick(r, c("Entry.name", "Entry.Name", "Germplasm")))
		keep <- !is.na(variety) & nzchar(variety) & !grepl("^Note:", variety)
		# Kalyani footer note sits in the flowering column
		fl_raw <- pick(r, c("Days.to.50.percent.flowering", "Days.to.50.perecent.flowering", "Date.of.Flowering", "DFTFL_Count_day", "DF"))
		keep <- keep & (is.na(fl_raw) | !grepl("^Note:", fl_raw))
		r <- r[keep, , drop = FALSE]
		variety <- variety[keep]
		n <- nrow(r)
		plot <- trimws(pick(r, c("Plot", "Plot.no", "Plot.No", "PLOT")))
		repn <- as_num(pick(r, c("Rep", "Replication.number", "Replication.Number", "Replicatio.number", "Replicaion.number")))
		entry <- trimws(pick(r, c("Entry", "Entry.no", "Entry.No", "Entry.number")))
		flow <- as_num(pick(r, c("Days.to.50.percent.flowering", "Days.to.50.perecent.flowering", "Date.of.Flowering", "DFTFL_Count_day", "DF")))
		mat <- as_num(pick(r, c("Days.to.maturity", "Days.to.maturirty", "Date.of.Maturity", "TimMat_Count_day", "DM")))
		ht <- as_num(pick(r, c("Plant.height", "PLHT", "HT1", "PLHGT_Av_cm")))
		yd <- as_num(pick(r, c("Seed.yield", "Yield.in.Kg.per.Ha", "Ylkgha", "SY_Comp_kgha")))
		gplot <- as_num(pick(r, c("Seed.yield.per.plot", "Yldg", "yldg", "Yidg")))
		hsw <- as_num(pick(r, c("Hundred.seed.weight", "Hundred.sdwt", "Hundredsdwt", "SDWT_100Wgh_g", "X100SDWT")))
		pce <- as_num(pick(r, c("Plant.count.at.emergence", "PCE")))
		pch <- as_num(pick(r, c("Plant.count.at.harvest", "PCH", "PLSTD_Count_PlntPlot", "PLSD")))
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
		chk <- entry %in% c("19", "20") | grepl("\\(C\\)|\\(Ch\\)|\\(LC\\)|check", variety, ignore.case = TRUE)
		d <- data.frame(
			country = "India",
			location = key,
			planting_date = "2015",
			harvest_date = "2016",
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
			yield = yd,
			yield_part = "seed",
			plot_area = area,
			trial_id = key,
			on_farm = FALSE,
			is_survey = FALSE
		)
		d
	}

	m1 <- map_sheet(r1, "Bijapur", "kabuli")
	m2 <- map_sheet(r2, "Indore", "kabuli")
	m3 <- map_sheet(r3, "Coimbatore", "kabuli")
	m4 <- map_sheet(r4, "Dharwad", "kabuli")
	m5 <- map_sheet(r5, "Durgapura", "kabuli")
	m6 <- map_sheet(r6, "Hisar", "kabuli")
	m7 <- map_sheet(r7, "Patancheru", "kabuli")
	m8 <- map_sheet(r8, "Junagadh", "kabuli")
	m9 <- map_sheet(r9, "Kalyani", "kabuli")
	m10 <- map_sheet(r10, "Lam", "kabuli")
	m11 <- map_sheet(r11, "Ludhiana", "kabuli")
	m12 <- map_sheet(r12, "Madhira", "kabuli")
	m13 <- map_sheet(r13, "Nandyal", "kabuli")
	m14 <- map_sheet(r14, "New Delhi", "kabuli")
	m15 <- map_sheet(r15, "Rahuri", "kabuli")
	m16 <- map_sheet(r16, "Samba", "kabuli")
	m17 <- map_sheet(r17, "Sehore", "kabuli")
	d <- carobiner::bindr(m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17)
	# Research-station gazetteer points; coordinates are approximate site locations, not source coordinates.
	geo <- data.frame(
		location = c("Bijapur", "Indore", "Coimbatore", "Dharwad", "Durgapura", "Hisar", "Patancheru", "Junagadh", "Kalyani", "Lam", "Ludhiana", "Madhira", "Nandyal", "New Delhi", "Rahuri", "Samba", "Sehore"),
		adm1 = c("Karnataka", "Madhya Pradesh", "Tamil Nadu", "Karnataka", "Rajasthan", "Haryana", "Telangana", "Gujarat", "West Bengal", "Andhra Pradesh", "Punjab", "Telangana", "Andhra Pradesh", "NCT of Delhi", "Maharashtra", "Jammu and Kashmir", "Madhya Pradesh"),
		adm2 = c("Bijapur", "Indore", "Coimbatore", "Dharwad", "Jaipur", "Hisar", "Medak", "Junagadh", "Nadia", "Guntur", "Ludhiana", "Khammam", "Kurnool", "West", "Ahmadnagar", "Samba", "Sehore"),
		longitude = c(75.746, 75.89, 76.936, 74.984, 75.47, 75.72, 78.275, 70.458, 88.426, 80.435, 75.798, 80.367, 78.478, 77.163, 74.647, 75.12, 77.064),
		latitude = c(16.77, 22.71, 11.016, 15.489, 26.5, 29.14, 17.511, 21.522, 22.989, 16.363, 30.904, 16.917, 15.465, 28.637, 19.387, 32.569, 23.189)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$geo_from_source <- FALSE
	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
