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
	Location from each file name and variety_type desi from the title; the data have no such columns.
	Station coordinates are approximate research-station gazetteer points checked against GADM 4.1; geo_from_source is FALSE.
	on_farm set FALSE because the workbooks identify research stations, not farmer trials.
	Entries 19 and 20 are the checks in every file; marked in variety_traits.
	100-seed weight (g) multiplied by 10 to seed_weight (g/1000 seeds), except Sehore where the source column is inconsistent with the other sites.
	Sehore 100-seed weight not used: it equals 4.167 x yield in all rows.
	Plot area derived from g/plot and kg/ha when both are present and consistent within a location.
	Plant density uses emergence count when present, otherwise harvest count, and only when plot area is known.
	Missing yield values were kept as NA.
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

	f1 <- ff[basename(ff) == "ICVT Desi Banswara 2015-16.xlsx"]
	f2 <- ff[basename(ff) == "ICVT Desi Bijapur 2015-16.xlsx"]
	f3 <- ff[basename(ff) == "ICVT Desi Coimbatore 2015-16.xlsx"]
	f4 <- ff[basename(ff) == "ICVT Desi Dharwad RRC 2015-16.xlsx"]
	f5 <- ff[basename(ff) == "ICVT Desi Durgapura 2015-16.xlsx"]
	f6 <- ff[basename(ff) == "ICVT Desi Hisar 2015-16.xlsx"]
	f7 <- ff[basename(ff) == "ICVT Desi ICRISAT 2015-16.xlsx"]
	f8 <- ff[basename(ff) == "ICVT Desi Indore 2015-16.xlsx"]
	f9 <- ff[basename(ff) == "ICVT Desi Junagadh 2015-16.xlsx"]
	f10 <- ff[basename(ff) == "ICVT Desi Kalyani 2015-16.xlsx"]
	f11 <- ff[basename(ff) == "ICVT Desi Kanpur 2015-16.xlsx"]
	f12 <- ff[basename(ff) == "ICVT Desi Kota 2015-16.xlsx"]
	f13 <- ff[basename(ff) == "ICVT Desi Lam 2015-16.xlsx"]
	f14 <- ff[basename(ff) == "ICVT Desi Ludhiana 2015-16.xlsx"]
	f15 <- ff[basename(ff) == "ICVT Desi Nandyal 2015-16.xlsx"]
	f16 <- ff[basename(ff) == "ICVT Desi New Delhi IARI 2015-16.xlsx"]
	f17 <- ff[basename(ff) == "ICVT Desi Pantnagar 2015-16.xlsx"]
	f18 <- ff[basename(ff) == "ICVT Desi Rahuri 2015-16.xlsx"]
	f19 <- ff[basename(ff) == "ICVT Desi Raipur 2015-16.xlsx"]
	f20 <- ff[basename(ff) == "ICVT Desi Ranchi 2015-16.xlsx"]
	f21 <- ff[basename(ff) == "ICVT Desi Sabour 2015-16.xlsx"]
	f22 <- ff[basename(ff) == "ICVT Desi Samba 2015-16.xlsx"]
	f23 <- ff[basename(ff) == "ICVT Desi Sehore 2015-16.xlsx"]
	f24 <- ff[basename(ff) == "ICVT Desi Shillongani 2015-16.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r2 <- carobiner::read.excel(f2, sheet = "Corrected", fix_names = TRUE, na = "NA", col_types = "text")
	r3 <- carobiner::read.excel(f3, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r4 <- carobiner::read.excel(f4, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r5 <- carobiner::read.excel(f5, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r6 <- carobiner::read.excel(f6, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r7 <- carobiner::read.excel(f7, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r8 <- carobiner::read.excel(f8, sheet = "Corrected", fix_names = TRUE, na = "NA", col_types = "text")
	r9 <- carobiner::read.excel(f9, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r10 <- carobiner::read.excel(f10, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r11 <- carobiner::read.excel(f11, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r12 <- carobiner::read.excel(f12, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r13 <- carobiner::read.excel(f13, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r14 <- carobiner::read.excel(f14, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r15 <- carobiner::read.excel(f15, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r16 <- carobiner::read.excel(f16, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r17 <- carobiner::read.excel(f17, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r18 <- carobiner::read.excel(f18, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r19 <- carobiner::read.excel(f19, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r20 <- carobiner::read.excel(f20, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r21 <- carobiner::read.excel(f21, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r22 <- carobiner::read.excel(f22, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r23 <- carobiner::read.excel(f23, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")
	r24 <- carobiner::read.excel(f24, sheet = "Final", fix_names = TRUE, na = "NA", col_types = "text")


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
		# entries 19 and 20 are the checks in all 24 files (many names are marked Ch, LC or Check)
		chk <- as.numeric(entry) %in% c(19, 20)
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

	m1 <- map_sheet(r1, "Banswara", "desi")
	m2 <- map_sheet(r2, "Bijapur", "desi")
	m3 <- map_sheet(r3, "Coimbatore", "desi")
	m4 <- map_sheet(r4, "Dharwad", "desi")
	m5 <- map_sheet(r5, "Durgapura", "desi")
	m6 <- map_sheet(r6, "Hisar", "desi")
	m7 <- map_sheet(r7, "Patancheru", "desi")
	m8 <- map_sheet(r8, "Indore", "desi")
	m9 <- map_sheet(r9, "Junagadh", "desi")
	m10 <- map_sheet(r10, "Kalyani", "desi")
	m11 <- map_sheet(r11, "Kanpur", "desi")
	m12 <- map_sheet(r12, "Kota", "desi")
	m13 <- map_sheet(r13, "Lam", "desi")
	m14 <- map_sheet(r14, "Ludhiana", "desi")
	m15 <- map_sheet(r15, "Nandyal", "desi")
	m16 <- map_sheet(r16, "New Delhi", "desi")
	m17 <- map_sheet(r17, "Pantnagar", "desi")
	m18 <- map_sheet(r18, "Rahuri", "desi")
	m19 <- map_sheet(r19, "Raipur", "desi")
	m20 <- map_sheet(r20, "Ranchi", "desi")
	m21 <- map_sheet(r21, "Sabour", "desi")
	m22 <- map_sheet(r22, "Samba", "desi")
	m23 <- map_sheet(r23, "Sehore", "desi")
	m24 <- map_sheet(r24, "Shillongani", "desi")

	d <- carobiner::bindr(m1$d, m2$d, m3$d, m4$d, m5$d, m6$d, m7$d, m8$d, m9$d, m10$d, m11$d, m12$d, m13$d, m14$d, m15$d, m16$d, m17$d, m18$d, m19$d, m20$d, m21$d, m22$d, m23$d, m24$d)
	# Sehore "Hundred seed weight" equals 4.167 x yield in all rows, so it is not seed weight
	d$seed_weight[d$location == "Sehore"] <- NA
	
	geo <- data.frame(
		location = c("Banswara", "Bijapur", "Coimbatore", "Dharwad", "Durgapura", "Hisar", "Patancheru", "Indore", "Junagadh", "Kalyani", "Kanpur", "Kota", "Lam", "Ludhiana", "Nandyal", "New Delhi", "Pantnagar", "Rahuri", "Raipur", "Ranchi", "Sabour", "Samba", "Sehore", "Shillongani"),
		adm1 = c("Rajasthan", "Karnataka", "Tamil Nadu", "Karnataka", "Rajasthan", "Haryana", "Telangana", "Madhya Pradesh", "Gujarat", "West Bengal", "Uttar Pradesh", "Rajasthan", "Andhra Pradesh", "Punjab", "Andhra Pradesh", "NCT of Delhi", "Uttarakhand", "Maharashtra", "Chhattisgarh", "Jharkhand", "Bihar", "Jammu and Kashmir", "Madhya Pradesh", "Assam"),
		adm2 = c("Banswara", "Bijapur", "Coimbatore", "Dharwad", "Jaipur", "Hisar", "Medak", "Indore", "Junagadh", "Nadia", "Kanpur Nagar", "Kota", "Guntur", "Ludhiana", "Kurnool", "West", "Udham Singh Nagar", "Ahmadnagar", "Raipur", "Ranchi", "Bhagalpur", "Samba", "Sehore", "Nagaon"),
		longitude = c(74.38, 75.746, 76.936, 74.984, 75.47, 75.72, 78.275, 75.89, 70.458, 88.426, 80.307, 75.941, 80.435, 75.798, 78.478, 77.163, 79.49, 74.647, 81.712, 85.33, 87.05, 75.12, 77.064, 92.641),
		latitude = c(23.511, 16.77, 11.016, 15.489, 26.5, 29.14, 17.511, 22.71, 21.522, 22.989, 26.491, 25.133, 16.363, 30.904, 15.465, 28.637, 29.02, 19.387, 21.232, 23.35, 25.25, 32.569, 23.189, 26.364)
	)
	# stopifnot(all(d$location %in% geo$location))
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d$geo_from_source <- FALSE
	d$record_id <- as.integer(seq_len(nrow(d)))
	# stopifnot(!anyDuplicated(paste(d$trial_id, d$plot_id)))
	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
