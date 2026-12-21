# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to existing systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers."

issues <- "
	Rows with missing yield are dropped.
	Katheli and Udaynagar are study nodes in Purnea district, Bihar; assigned Purnea district coordinates (25.78, 87.47, geo_from_source = FALSE) until exact village coordinates are verified.
"

notes <- "
	Fixed shifted treatcode/treatname lookup (previously 22 codes vs 21 names, shifting all treatments from UPTR-ZTW onward) and added land_prep_method derived from treatment tillage codes (CT -> conventional, ZT -> none, UP -> not puddled).
	Fixed day/month swap in Katheli_2 CTM planting_date (2014-04-12 -> 2014-12-04, matching Katheli_2 ZTM and Katheli_321 harvested 2015-05-27) and Excel serial date origin to 1899-12-30.
"

	uri <- "hdl:11529/10547966"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project = NA,
		publication = "doi:10.1016/j.fcr.2019.04.005",
		data_organization = "CIMMYT; BAUB",
		data_type = "on-farm experiment",
		carob_contributor = "Mitchelle Njukuya",
		carob_effort = NA,
		carob_date = "2024-04-25",
		response_vars = "yield",
		treatment_vars = "land_prep_method;intercrops"
	)

	## process all Wheat and Maize - Purnea files
	proc_data <- function(f) {
		suppressWarnings(r1 <- carobiner::read.excel.hdr(f, sheet = "4- Stand counts & Phenology", skip = 4, hdr = 3))
		colnames(r1) <- gsub("Date.of.harvest.dd.mm.yy", "Datw.of.harvest.dd.mm.yy", colnames(r1))
		colnames(r1) <- gsub("X.6", "Node", colnames(r1))

		d1 <- data.frame(
			treatment = r1$Tmnt,
			trial_id = paste0(r1$Node, "_", r1$Site.No),
			location = r1$Node,
			variety = r1$Variety,
			row_spacing = r1$Row.spacing.cm,
			crop = tolower(r1$Crop),
			planting_date = as.character(r1$Date.of.seeding.dd.mm.yy),
			harvest_date = as.character(r1$Datw.of.harvest.dd.mm.yy)
		)
		if (d1$location[1] == "Rabi maize") {
			d1$location <- r1$Site.No.Unique.farmer.ID
		}

		r2 <- carobiner::read.excel.hdr(f, sheet = "6 - Fertilizer amounts ", skip = 4, hdr = 3)
		colnames(r2) <- gsub("P.kg.ha|P.2O5.kg.ha", "P2O5.kg.ha", colnames(r2))
		colnames(r2) <- gsub("K.kg.ha", "K2O.kg.ha", colnames(r2))
		colnames(r2) <- gsub("Zn.kg.ha", "ZnSO4.kg.ha", colnames(r2))

		d2 <- data.frame(
			treatment = r2$Tmnt,
			location = r2$Node,
			trial_id = paste0(r2$Node, "_", r2$Site.No),
			N_fertilizer = r2$N.kg.ha,
			P_fertilizer = r2$P2O5.kg.ha / 2.29,
			K_fertilizer = r2$K2O.kg.ha / 1.2051,
			Zn_fertilizer = r2$ZnSO4.kg.ha
		)
		d2$fertilizer_type <- apply(r2[, grep("Application_Product.used", names(r2))], 1,
			\(i) paste(unique(i), collapse = ";"))

		string0 <- readxl::excel_sheets(f)[grep("Grain Harvest", readxl::excel_sheets(f))]
		r3 <- carobiner::read.excel.hdr(f, sheet = string0, skip = 4, hdr = 3)
		colnames(r3) <- gsub("Gy.t.ha|Grain.Yield.t.Ha|Calculation_Grain.Yield.t.ha|Grain.Yield.t.ha",
			"Grain.yield.t.ha", colnames(r3))
		colnames(r3) <- gsub("Biomass.t.ha", "Biomass", colnames(r3))

		if (is.null(r3$Starw.t.ha)) r3$Starw.t.ha <- NA
		d3 <- data.frame(
			treatment = r3$Tmnt,
			location = r3$Node,
			trial_id = paste0(r3$Node, "_", r3$Site.No),
			yield = r3$Grain.yield.t.ha * 1000,
			fwy_residue = r3$Starw.t.ha * 1000,
			dmy_total = r3$Biomass * 1000
		)

		dd <- merge(d1, d2, by = c("treatment", "trial_id", "location"), all.x = TRUE)
		merge(dd, d3, by = c("treatment", "trial_id", "location"), all.x = TRUE)
	}

	fx <- grep("xlsx$", ff, value = TRUE)
	dx <- lapply(fx, proc_data)
	d <- do.call(rbind, dx)

	i <- which(substr(d$planting_date, 1, 1) == "4")
	d$planting_date[i] <- as.character(as.Date("1899-12-30") + as.integer(d$planting_date[i]))
	d$planting_date[d$planting_date == "0"] <- NA
	# Katheli_2 CTM has day/month swapped (2014-04-12 vs 2014-12-04 on companion plots)
	d$planting_date[d$trial_id == "Katheli_2" & d$planting_date == "2014-04-12"] <- "2014-12-04"

	i <- which(substr(d$harvest_date, 1, 1) == "4")
	d$harvest_date[i] <- as.character(as.Date("1899-12-30") + as.integer(d$harvest_date[i]))
	d$harvest_date[d$harvest_date %in% c("0", "N/A")] <- NA
	d$harvest_date[d$harvest_date == "14-04-16"] <- "2016-04-14"

	# Derive land_prep_method from rabi crop tillage code before expanding treatment names
	tr_code <- trimws(d$treatment)
	d$land_prep_method <- ifelse(grepl("ZT|ZCTW", tr_code), "none",
		ifelse(grepl("CTM|CTW|FP$", tr_code), "conventional",
		ifelse(grepl("UP", tr_code), "not puddled", "unknown")))

	d$intercrops <- ifelse(tr_code == "Maize+Coriander", "coriander",
		ifelse(tr_code == "Maize+Red Amaranth", "amaranth", "none"))

	treat_map <- c(
		"CTW" = "Conventional tillage wheat",
		"ZTW" = "Zero tillage wheat",
		"CTTPR-CTM" = "Conventional tillage transplanted puddled rice - Conventional tillage maize",
		"CTTPR-CTW" = "Conventional tillage transplanted puddled rice - Conventional tillage wheat",
		"CTTPR-ZTM" = "Conventional tillage transplanted puddled rice - Zero tillage maize",
		"CTTPR-ZTW" = "Conventional tillage transplanted puddled rice - Zero tillage wheat",
		"FP" = "Farmers practice",
		"UPTR-ZTM" = "Unpuddled transplanted rice - Zero tillage maize",
		"UPTR-ZTW" = "Unpuddled transplanted rice - Zero tillage wheat",
		"ZT" = "Zero tillage",
		"ZTDSR-ZTM" = "Zero tillage direct-seeded rice - Zero tillage maize",
		"ZTDSR-ZTW" = "Zero tillage direct-seeded rice - Zero tillage wheat",
		"ZTTPR_ZTW" = "Zero tillage transplanted rice - Zero tillage wheat",
		"CTM" = "Conventional tillage maize",
		"ZTM" = "Zero tillage maize",
		"UPTPR-ZTM" = "Unpuddled transplanted rice - Zero tillage maize",
		"UPTPR-ZTW" = "Unpuddled transplanted rice - Zero tillage wheat",
		"CTPR-ZTW" = "Conventional tillage puddled rice - Zero tillage wheat",
		"CTPTR-CTW" = "Conventional tillage puddled transplanted rice - Conventional tillage wheat",
		"CTPTR-ZTW" = "Conventional tillage puddled transplanted rice - Zero tillage wheat",
		"CTPTR ZCTW" = "Conventional tillage puddled transplanted rice - Zero tillage wheat",
		"UPPTR-ZTW" = "Unpuddled transplanted rice - Zero tillage wheat",
		"Maize+Coriander" = "Maize + coriander",
		"Maize+Red Amaranth" = "Maize + red amaranth",
		"Sole Maize" = "Sole maize"
	)
	m_tr <- unname(treat_map[tr_code])
	d$treatment <- ifelse(!is.na(m_tr), m_tr, tr_code)

	d$country <- "India"
	d$adm1 <- "Bihar"
	d$adm2 <- "Purnia"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$yield_part <- "grain"
	d$fertilizer_type <- gsub("MOP|urea+MOP|Mop|mop", "KCl", d$fertilizer_type)
	d$fertilizer_type <- gsub("Urea|UREA", "urea", d$fertilizer_type)
	d$fertilizer_type <- gsub("Zinc sulphate", "ZnSO4", d$fertilizer_type)
	d$fertilizer_type <- gsub("\\+", ";", d$fertilizer_type)
	d$crop <- gsub("rabi maize", "maize", d$crop)
	d$location <- gsub("^(Takapati|Tikapati)$", "Tikapatti", d$location)
	d$location <- gsub("Dogachi", "Dogachhi", d$location)

	# All 5 nodes are in Purnea district, Bihar
	geo <- data.frame(
		location = c("Puranigarel", "Dogachhi", "Katheli", "Tikapatti", "Udaynagar"),
		latitude = c(25.7711, 26.2906, 25.78, 26.0946, 25.78),
		longitude = c(87.4822, 87.7704, 87.47, 86.2765, 87.47)
	)
	d$geo_from_source <- FALSE

	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d <- d[!is.na(d$yield), ]

	d$fertilizer_type <- gsub(";NA|NA", "", d$fertilizer_type)
	d$fertilizer_type[d$fertilizer_type == ""] <- "unknown"
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


