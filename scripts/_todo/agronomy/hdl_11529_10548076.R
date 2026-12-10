# R script for "carob"
# license: GPL (>=3)

## NOTES
# On-farm long-term trial at Rangpur, Bangladesh. The dataset title names the place. The latitude and longitude columns in the site sheet are empty.
# Treatment is the short code from the field book. The protocol that expands those codes is not in the files.
# Grain yield columns are sun-dry t/ha, stored as kg/ha. Where Moisture.pct is present, that is yield_moisture.
# Maize files label potassium as K2O, so P and K are converted from the oxides. Wheat files label potassium as K.kg.ha, so that column is stored as K without an oxide conversion.
# Boric acid is converted to elemental B (10.81/61.83). Zinc sulfate is not stored, because the hydrate is not stated.
# The 2014-15 and 2015-16 maize yield columns are the same sequence of numbers. The sites and treatments in those two files are not the same.
# Some farmers have the same treatment code twice, with different yields. Those rows are kept as separate plots.
# Row spacing 0 is empty. One maize harvest date is 2026-05-18 and is not stored.

## ISSUES
# Treatment codes are not expanded. Zinc sulfate is not stored. Biomass is not stated as fresh or dry, so it is stored in y_total.
# Mohonpur site 27 is in the maize phenology sheets and has no grain-harvest row.

## NOT PROCESSED
# Irrigation, ponding, weeds, pesticide applications, biomass subsamples, soil analysis, and prices.
# Fertilizer product names.


carob_script <- function(path) {

"
On-farm long-term maize and wheat trials at Rangpur, Bangladesh, rabi seasons 2014-15, 2015-16, and 2016-17. Treatments are the field-book codes.
"

	uri <- "hdl:11529/10548076"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "cropping_system_",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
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

	one <- function(f) {
		r1 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=2))
		r2 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="14 - Grain Harvest ", skip=4, hdr=2))
		r3 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=2))
		r1 <- r1[!is.na(r1$Tmnt) & !is.na(r1$Crop) & !is.na(r1$Node), ]
		r2 <- r2[!is.na(r2$Tmnt), ]
		r3 <- r3[!is.na(r3$Tmnt), ]
		# The same treatment code is entered twice for some farmers, with different yields.
		add_seq <- function(x) ave(seq_len(nrow(x)), x$Site.No, x$Tmnt, FUN=seq_along)
		r1$seq <- add_seq(r1)
		r2$seq <- add_seq(r2)
		r3$seq <- add_seq(r3)

		key <- function(x) paste(x$Site.No, x$Tmnt, x$seq)
		ig <- match(key(r1), key(r2))
		ifr <- match(key(r1), key(r3))
		irr <- read_irr(f, r1$Site.No, r1$Tmnt, r1$seq, if ("Tmnt.No" %in% names(r1)) r1$Tmnt.No else NULL)

		take <- function(df, idx, nms) {
			n <- nms[nms %in% names(df)]
			if (length(n) == 0) return(rep(NA_real_, length(idx)))
			as.numeric(df[[n[1]]][idx])
		}
		take_c <- function(df, idx, nms) {
			n <- nms[nms %in% names(df)]
			if (length(n) == 0) return(rep(NA_character_, length(idx)))
			as.character(df[[n[1]]][idx])
		}

		y <- take(r2, ig, c("Sun.dry.grain.yield.t.ha", "Calculation_Sun.dry.grain.yield.t.ha", "Sun.dry.grain.t.ha"))
		bio <- take(r2, ig, c("Total.Biomass.t.ha", "Biomass.t.ha"))
		hi <- take(r2, ig, "HI")
		hi <- ifelse(!is.na(hi) & hi <= 1.5, hi * 100, hi)
		moist <- take(r2, ig, "Moisture.pct")

		K <- take(r3, ifr, "K2O.kg.ha")
		k_plain <- take(r3, ifr, "K.kg.ha")
		K <- ifelse(is.na(K), k_plain, K / 1.2051)

		bname <- c("Boric.acid.kg.ha", "Boric.Acid.kg.ha")
		B <- take(r3, ifr, bname)

		sp <- as.character(r1$Row.spacing.cm)
		sp[sp %in% c("30-40", "40-50", "0")] <- NA
		hd <- as.character(as.Date(take_c(r1, seq_len(nrow(r1)), c("Date.of.harvest.mm.dd.yy", "Datw.of.harvest.dd.mm.yy"))))
		# One maize harvest is recorded as 2026-05-18. The dataset was published in 2018.
		hd[!is.na(hd) & hd > "2018-01-01"] <- NA

		data.frame(
			country = "Bangladesh",
			adm1 = "Rangpur",
			adm2 = "Rangpur",
			location = r1$Node,
			latitude = 25.746,
			longitude = 89.252,
			season = "rabi",
			trial_id = paste(r1$Year, r1$Node),
			plot_id = paste(r1$Site.No, r1$Tmnt, r1$seq),
			treatment = r1$Tmnt,
			crop = tolower(r1$Crop),
			variety = r1$Variety,
			yield_part = "grain",
			planting_date = as.character(as.Date(r1$Date.of.seeding.mm.dd.yy)),
			harvest_date = hd,
			row_spacing = as.numeric(sp),
			yield = y * 1000,
			yield_moisture = moist,
			y_total = bio * 1000,
			harvest_index = hi,
			N_fertilizer = take(r3, ifr, "N.kg.ha"),
			P_fertilizer = take(r3, ifr, "P2O5.kg.ha") / 2.29,
			K_fertilizer = K,
			gypsum = take(r3, ifr, c("Gypsum.kg.ha", "Gypsum.Kg.ha")),
			B_fertilizer = B * 10.81 / 61.83,
			irrigated = irr$irrigated,
			irrigation_number = irr$irrigation_number,
			irrigation_amount = irr$irrigation_amount,
			on_farm = TRUE,
			is_survey = FALSE,
			geo_from_source = FALSE
		)
	}

	ff <- ff[basename(ff) %in% c(
		"Maize 2014-15-LT-All node-Rangpur.xlsx",
		"Maize 2015-16-LT-All nodes-Rangpur.xlsx",
		"Maize 2016-17-LT-All nodes-Rangpur.xlsx",
		"Wheat 2014-15-LT-All nodes-Rangpur.xlsx",
		"Wheat 2015-16-LT-All nodes-Rangpur.xlsx",
		"Wheat 2016-17-LT-All nodes-Rangpur.xlsx"
	)]
	d <- lapply(ff, one)
	d <- do.call(rbind, d)
	d$land_prep_method <- ifelse(grepl("-CT", d$treatment), "conventional", ifelse(grepl("-ST", d$treatment), "strip tillage", NA_character_))
	d$cropping_system_ <- d$treatment
	d$geo_uncertainty <- 15000
	d$geo_source <- "gazetteer"
	carobiner::write_files(path, meta, d)
}
