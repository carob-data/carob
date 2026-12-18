# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
4.3-Rabi (winter)crops-all nodes-Alternative cropping systems trial-Dhanusha-Nepal

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to existing systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

	notes <- "
	On-farm SRFSI alternative cropping-system rabi trials in five Dhanusha nodes, Madhesh, Nepal (2015-16); Dhanusha centroid (26.820, 85.970) assigned (geo_from_source = FALSE).
	Air-dry yield t/ha x 1000 -> kg/ha; P2O5 / 2.29 and K2O / 1.2051 -> elemental P and K; HI fraction -> %; irrigation ha-cm x 10 -> mm.
	Biomass/straw (fresh/dry unstated) mapped to y_total/y_residue; on-farm plot_area = 400 m2 kept; broadcast row spacing 0 and TGW 0 set NA.
	Sinojoda phenology aligned by site and order; mustard failure rows (yield = 0) take crop from treatment; \"Bean\" in Rice-Maize+Bean mapped to common bean.
	MISSING
	Yield moisture not reported (site-sheet coordinate columns empty or hold text in Phulgama).
	NOT PROCESSED
	Daily rainfall, land preparation operations, ponding, pesticides, weeds, pests, diseases, biomass subsamples, soil analysis, prices, farmer names, field history, plant counts.
"

	uri <- "hdl:11529/10547996"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT;NARC",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "crop_rotation",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	read_irr <- function(f, site_no, tmnt, seq_id, tmnt_no = NULL) {
		n <- length(site_no)
		empty <- data.frame(irrigated=rep(NA, n), irrigation_number=rep(NA_integer_, n), irrigation_amount=rep(NA_real_, n))
		sh <- readxl::excel_sheets(f)
		ish <- sh[grepl("irrig", sh, ignore.case=TRUE)]
		if (!length(ish)) return(empty)
		ri <- tryCatch(as.data.frame(carobiner::read.excel.hdr(f, sheet=ish[1], skip=4, hdr=2, col_types="text")), error=function(e) NULL)
		if (is.null(ri) || !nrow(ri)) return(empty)
		if (!"Site.No" %in% names(ri) && "Unique.Farmer.s.code" %in% names(ri)) ri$Site.No <- ri$Unique.Farmer.s.code
		if (!"Site.No" %in% names(ri)) return(empty)
		# drop blank rows
		keep <- !is.na(ri$Site.No) & nzchar(trimws(as.character(ri$Site.No)))
		ri <- ri[keep, , drop=FALSE]
		if (!nrow(ri)) return(empty)
		dcols <- grep("Date\\.of\\.irrigation|Irrigation\\.[0-9]+_Date", names(ri), ignore.case=TRUE)
		nirr <- if (length(dcols)) apply(ri[, dcols, drop=FALSE], 1, function(z) sum(!is.na(z) & !(trimws(as.character(z)) %in% c("", "0", "-", "NA", "na")))) else rep(NA_integer_, nrow(ri))
		wcols <- grep("Irrigation\\.water\\.(ha\\.cm|cm\\.ha)", names(ri), ignore.case=TRUE)
		iamt <- rep(NA_real_, nrow(ri))
		if (length(wcols)) {
			wv <- trimws(as.character(ri[[wcols[1]]]))
			wv[wv %in% c("", "-", "NA", "na", "#DIV/0!", "#VALUE!", "#REF!")] <- NA_character_
			# ha-cm to mm (x 10)
			iamt <- as.numeric(wv) * 10
		}
		# match on (Site.No, Tmnt, seq) then fallback to (Site.No, Tmnt.No, seq) or (Site.No, seq)
		idx <- rep(NA_integer_, n)
		if (!is.null(tmnt) && "Tmnt" %in% names(ri)) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), trimws(as.character(tmnt)), seq_id), paste(trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt)), ri_seq))
		}
		if (all(is.na(idx)) && !is.null(tmnt_no) && "Tmnt.No" %in% names(ri)) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt.No)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), trimws(as.character(tmnt_no)), seq_id), paste(trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt.No)), ri_seq))
		}
		if (all(is.na(idx))) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), seq_id), paste(trimws(as.character(ri$Site.No)), ri_seq))
		}
		m_nirr <- as.integer(nirr[idx])
		m_iamt <- iamt[idx]
		m_nirr[!is.na(m_nirr) & m_nirr == 0 & is.na(m_iamt)] <- NA_integer_
		m_irr <- ifelse((!is.na(m_nirr) & m_nirr > 0) | (!is.na(m_iamt) & m_iamt > 0), TRUE, ifelse(!is.na(m_iamt) & m_iamt == 0, FALSE, NA))
		data.frame(irrigated=m_irr, irrigation_number=m_nirr, irrigation_amount=m_iamt)
	}

	to_date <- function(x) {
		if (inherits(x, "Date") || inherits(x, "POSIXt")) return(as.character(as.Date(x)))
		if (is.numeric(x)) return(as.character(as.Date(x, origin="1899-12-30")))
		x <- trimws(as.character(x))
		x[x %in% c("", "-", ".", "NA", "nd")] <- NA
		as.character(as.Date(x))
	}

	pick_num <- function(df, idx, nms) {
		n <- nms[nms %in% names(df)]
		if (length(n) == 0 || length(idx) == 0) return(rep(NA_real_, length(idx)))
		out <- rep(NA_real_, length(idx))
		ok <- !is.na(idx)
		out[ok] <- as.numeric(df[[n[1]]][idx[ok]])
		out
	}

	crop_of <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[x %in% c("", "-", "na", "0")] <- NA
		x[x %in% c("rabi maize", "maize")] <- "maize"
		x[x == "wheat"] <- "wheat"
		x[x == "lentil"] <- "lentil"
		x[x == "mustard"] <- "mustard"
		x[x == "potato"] <- "potato"
		x
	}

	rotation_of <- function(tmnt) {
		x <- tolower(tmnt)
		out <- rep(NA_character_, length(x))
		out[grepl("mung", x) & grepl("wheat", x)] <- "rice;wheat;mung bean"
		out[grepl("mung", x) & grepl("lentil", x)] <- "rice;lentil;mung bean"
		out[grepl("spinach", x)] <- "rice;maize_spinach"
		out[grepl("bean", x) & !grepl("mung", x)] <- "rice;maize_common bean"
		left <- is.na(out)
		out[left & grepl("mustard", x)] <- "rice;mustard"
		out[left & grepl("lentil", x)] <- "rice;lentil"
		out[left & grepl("potato", x)] <- "rice;potato"
		out[left & grepl("wheat", x)] <- "rice;wheat"
		out[left & grepl("maize", x)] <- "rice;maize"
		out
	}

	one <- function(f) {
		r1 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=2))
		r2 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="14 - Grain Harvest ", skip=4, hdr=2))
		r3 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=2))
		r1 <- r1[!is.na(r1$Site.No) & !is.na(r1$Node), ]
		r2 <- r2[!is.na(r2$Site.No) & !is.na(r2$Tmnt), ]
		r3 <- r3[!is.na(r3$Site.No) & !is.na(r3$Tmnt), ]
		# Sinojoda phenology has no treatment name. Within a site, row order matches the harvest sheet.
		add_seq <- function(x) ave(seq_len(nrow(x)), x$Site.No, FUN=seq_along)
		r1$seq <- add_seq(r1)
		r2$seq <- add_seq(r2)
		r3$seq <- add_seq(r3)
		key <- function(x) paste(x$Site.No, x$seq)
		ig <- match(key(r1), key(r2))
		ifr <- match(key(r1), key(r3))
		irr <- read_irr(f, r1$Site.No, NULL, r1$seq, NULL)

		tmnt <- trimws(as.character(r2$Tmnt[ig]))
		tmnt[tmnt == "Rice-potato"] <- "Rice-Potato"
		tmnt[tmnt == "Rice-CTMustard"] <- "Rice-CT Mustard"

		crop <- crop_of(r1$Crop)
		if ("Crops" %in% names(r1)) {
			alt <- crop_of(r1$Crops)
			crop[is.na(crop)] <- alt[is.na(crop)]
		}
		crop[is.na(crop) & grepl("mustard", tolower(tmnt))] <- "mustard"
		crop[is.na(crop) & grepl("lentil", tolower(tmnt))] <- "lentil"
		crop[is.na(crop) & grepl("potato", tolower(tmnt))] <- "potato"
		crop[is.na(crop) & grepl("wheat", tolower(tmnt))] <- "wheat"
		crop[is.na(crop) & grepl("maize", tolower(tmnt))] <- "maize"

		part <- ifelse(crop == "potato", "tubers", ifelse(crop %in% c("lentil", "mustard"), "seed", "grain"))
		prep <- rep(NA_character_, length(tmnt))
		prep[grepl("ZT", tmnt)] <- "none"
		prep[grepl("CT", tmnt)] <- "conventional"

		inter <- rep(NA_character_, length(tmnt))
		inter[grepl("Bean", tmnt) & !grepl("mung", tmnt, ignore.case=TRUE)] <- "common bean"
		inter[grepl("Spinach", tmnt)] <- "spinach"

		seed_nm <- grep("^Date.of.seeding", names(r1), value=TRUE)
		harv_nm <- grep("harvest", names(r1), value=TRUE, ignore.case=TRUE)
		harv_nm <- harv_nm[!grepl("DAS", harv_nm)]
		planting <- if (length(seed_nm)) to_date(r1[[seed_nm[1]]]) else rep(NA_character_, nrow(r1))
		harvest <- if (length(harv_nm)) to_date(r1[[harv_nm[1]]]) else rep(NA_character_, nrow(r1))

		spacing <- as.numeric(r1$Row.spacing.cm)
		spacing[spacing == 0] <- NA

		tgw <- pick_num(r2, ig, "TGW.g")
		tgw[tgw == 0] <- NA

		prod_nm <- grep("Product.used", names(r3), value=TRUE)
		fert <- rep(NA_character_, nrow(r1))
		if (length(prod_nm) > 0) {
			for (i in seq_len(nrow(r1))) {
				j <- ifr[i]
				if (is.na(j)) next
				p <- trimws(as.character(unlist(r3[j, prod_nm])))
				p[p %in% c("", "-", "NA", "0", "na")] <- NA
				p <- p[!is.na(p)]
				p[grepl("^DAP", p)] <- "DAP"
				p[grepl("^Urea", p, ignore.case=TRUE)] <- "urea"
				p[grepl("^Muriate|^MOP|^Mop", p)] <- "KCl"
				if (length(p)) fert[i] <- paste(unique(p), collapse=";")
			}
		}

		N <- pick_num(r3, ifr, c("N.kg.ha", "Kg.ha_N.kg.ha"))
		P <- pick_num(r3, ifr, "P2O5.kg.ha") / 2.29
		K <- pick_num(r3, ifr, "K2O.kg.ha") / 1.2051
		fert[is.na(fert) & !is.na(N) & N == 0 & !is.na(P) & P == 0 & !is.na(K) & K == 0] <- "none"

		variety <- trimws(as.character(r1$Variety))
		variety[variety %in% c("", "-", "NA", "0")] <- NA

		data.frame(
			country = "Nepal",
			adm1 = "Madhesh",
			adm2 = "Dhanusha",
			location = carobiner::fix_name(r1$Node, "title"),
			latitude = 26.820,
			longitude = 85.970,
			season = "rabi",
			trial_id = paste(r1$Node, r1$Year),
			plot_id = paste(r1$Site.No, tmnt, r1$seq),
			treatment = tmnt,
			land_prep_method = prep,
			crop = crop,
			crop_rotation = rotation_of(tmnt),
			intercrops = inter,
			intercropped = !is.na(inter),
			variety = variety,
			yield_part = part,
			planting_date = planting,
			harvest_date = harvest,
			row_spacing = spacing,
			plot_area = as.numeric(r1$Plot.size.m2),
			seed_rate = pick_num(r1, seq_len(nrow(r1)), c("Seed.rate.kg.ha", "Seedrate.kg.ha")),
			yield = pick_num(r2, ig, "Calculation_Grain.yield.t.ha") * 1000,
			seed_weight = tgw,
			harvest_index = {
				hi <- pick_num(r2, ig, "HI")
				ifelse(!is.na(hi) & hi <= 1, hi * 100, hi)
			},
			y_total = pick_num(r2, ig, "Biomass.t.ha") * 1000,
			y_residue = pick_num(r2, ig, "Straw.yield.t.ha") * 1000,
			N_fertilizer = N,
			P_fertilizer = P,
			K_fertilizer = K,
			fertilizer_type = fert,
			irrigated = irr$irrigated,
			irrigation_number = irr$irrigation_number,
			irrigation_amount = irr$irrigation_amount,
			on_farm = TRUE,
			is_survey = FALSE,
			geo_from_source = FALSE
		)
	}

	ff <- ff[basename(ff) %in% c(
		"Rabi 2015-16-AC-Lalgadh-Dhanusha.xlsx",
		"Rabi 2015-16-ACS-Giddha-Dhanusha.xlsx",
		"Rabi 2015-16-ACS-Phulgama-Dhanusha.xlsx",
		"Rabi 2015-16-ACS-Ragunathpur-Dhanusha.xlsx",
		"Rabi 2015-16-ACS-Sinojoda-Dhanusha.xlsx"
	)]
	d <- lapply(ff, one)
	d <- do.call(rbind, d)
	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 15000)
	d$geo_source <- ifelse(d$geo_from_source, NA_character_, "gazetteer")
	carobiner::write_files(path, meta, d, notes=notes)
}
