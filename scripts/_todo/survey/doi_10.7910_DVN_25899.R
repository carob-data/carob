# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_label: original crop entry before parsing (checked crop, variety)
# fertilizer_times: number of fertilizer applications (checked N_splits, herbicide_times)
# production_status: farmer yield assessment ("on or above average yield" or "below average yield") (checked expected_yield)
# season values "late", "early", "middle": Chinese triple-rice cropping seasons not yet in values_season.csv
# fertilizer_type values "N", "P", "K": unspecified single-nutrient product classes not in values_fertilizer_type.csv

carob_script <- function(path) {

"
Survey for Assessment of Rural Socio-Economic Conditions in China (2004 - 2005)

To examine and analyze the growth of rice production, economic inefficiency, as well as yield gaps caused by inefficiently using existing resources and technology in China.
"

	issues <- "
	Area unit (mu = 1/15 ha) is inferred from rice yields (~6-7 t/ha) and the 1994-95 round, not stated in CodingManual2005.doc.
	Fertilizer N/P/K columns report product weights of unspecified type (not elemental nutrients); summarized in fertilizer_type with total product in fertilizer_amount.
	Very high yields (vegetables up to 180 t/ha, rice 81 t/ha, groundnut 12.8 t/ha) and fertilizer_amount (up to 9000 kg/ha) occur on tiny parcels; kept as reported.
	Planting and harvest times mix month numbers, Chinese text (\"11初\"), and Excel serials; harvest_date set to season year only.
	Four LANDU parcels (HH 3_186) list two crops (\"9、5\") and two productions (\"850、500\") without area split; crop and yield left NA.
	LANDU soil type code 3 is undocumented in CodingManual2005.doc and left NA; GEOG column is empty.
	"

	notes <- "
	IRRI rural socio-economic survey in 4 villages of Zhejiang, Hunan, and Jiangxi, China (2004-05 round; 708 households); Li (2000) PhD dissertation framework.
	Reads CHINA05.xls sheets (BASIC, LANDU, AGPRAC1-3, LABOR1-6, PRODL04/E05/M05); codes from CodingManual2005.doc.
	Merges LANDU parcels (parcel x season) with household x season management/labour/production (AGPRAC/LABOR/PROD) by household, season, and crop (full outer join keeping 32 household-only rows without a LANDU parcel).
	Parcel field_size and yield are kept where present (falling back to household values when parcel yield is NA or parcel record is absent); household-level per-ha rates, costs, labour, and prices attach to matching crop parcels.
	Three cropping seasons: late (2004), early (2005), middle (2005); area unit inferred as mu (1/15 ha) from yields and 1994-95 round; costs in CNY/ha.
	Non-numeric text entries inspected and handled explicitly: \"复合\" -> NPK fertilizer_type, \"2沙\"/\"粘土\" -> sandy/clay soil, \"1；2\"/\"2—1\" -> dual planting method, \"4、5\"/Chinese loss reasons mapped, \"1400（中稻）\" -> 1400 kg, \"4至6天\" -> 5 days, and Early 2005 HH 3_195 (\"／\"-delimited two-crop row) split into two rows.
	All 4 villages georeferenced to GADM v4.1 counties/districts (Fangquan in Fuyang/Zhejiang, Xieleqiao in Ningxiang/Hunan, Changjiang in Jiashan/Zhejiang, Fuxia in Nanchang/Jiangxi).
	Missing: Field coordinates (approximate village/county centroids used), exact planting/harvest dates, yield_moisture, and elemental N/P/K rates are unavailable.
	Not processed: Seed quantity (QSL04, QSE05, QSM05 in LABOR1/3/5): unit is not stated in CodingManual2005.doc, so cannot be standardized to kg/ha.
	Not processed: Non-agronomic modules in CHINA05.xls: REMIT, ASSETS, INCC, INCLHG, CFEEDS, TIMEH, LSPROB, MKTG, INCNF, BORROW, DAILYEX, MAJOREX, CHANGE, COMPANY, ATTITUDE, INCOME.
	Not processed: Harvest/transport cost (HT: CNY/ha, whereas terminag harvest_cost is CNY/kg) and secondary loss reason R2 (partly Chinese free text).
	Not processed: Project details.xlsx and CodingManual2005.doc: study metadata and codebook.
	"

	uri <- "doi:10.7910/DVN/25899"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;expected_yield;crop_price",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 50,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "CHINA05.xls"]

	# Read all used sheets as text to preserve mixed Chinese/numeric entries cleanly
	r_bas <- carobiner::read.excel(f1, sheet="BASIC", skip=5, fix_names=TRUE, col_types="text")
	r_lu  <- carobiner::read.excel(f1, sheet="LANDU", skip=5, fix_names=TRUE, col_types="text")
	r_ag1 <- carobiner::read.excel(f1, sheet="AGPRAC1", skip=5, fix_names=TRUE, col_types="text")
	r_l1  <- carobiner::read.excel(f1, sheet="LABOR1", skip=5, fix_names=TRUE, col_types="text")
	r_l2  <- carobiner::read.excel(f1, sheet="LABOR2", skip=5, fix_names=TRUE, col_types="text")
	r_pr1 <- carobiner::read.excel(f1, sheet="PRODL04", skip=5, fix_names=TRUE, col_types="text")
	r_ag2 <- carobiner::read.excel(f1, sheet="AGPRAC2", skip=5, fix_names=TRUE, col_types="text")
	r_l3  <- carobiner::read.excel(f1, sheet="LABOR3", skip=5, fix_names=TRUE, col_types="text")
	r_l4  <- carobiner::read.excel(f1, sheet="LABOR4", skip=5, fix_names=TRUE, col_types="text")
	r_pr2 <- carobiner::read.excel(f1, sheet="PRODE05", skip=5, fix_names=TRUE, col_types="text")
	r_ag3 <- carobiner::read.excel(f1, sheet="AGPRAC3", skip=5, fix_names=TRUE, col_types="text")
	r_l5  <- carobiner::read.excel(f1, sheet="LABOR5", skip=5, fix_names=TRUE, col_types="text")
	r_l6  <- carobiner::read.excel(f1, sheet="LABOR6", skip=5, fix_names=TRUE, col_types="text")
	r_pr3 <- carobiner::read.excel(f1, sheet="PRODM05", skip=5, fix_names=TRUE, col_types="text")

	mu <- 1 / 15

	# Household demographics from BASIC (HHREL == 1 is household head)
	bas_hhid <- paste(trimws(r_bas$VLAGE), trimws(r_bas$HHNO), sep="_")
	hh_sz <- stats::aggregate(list(hh_size=bas_hhid), by=list(hhid=bas_hhid), FUN=length)
	is_hd <- !is.na(r_bas$HHREL) & trimws(r_bas$HHREL) == "1"
	sex_map <- c("1"="male", "2"="female")
	cs_map <- c("1"="married", "2"="widowed", "3"="single", "4"="divorced")
	d_hd <- data.frame(
		hhid = bas_hhid[is_hd],
		is_head = TRUE,
		sex = unname(sex_map[trimws(r_bas$HMSEX[is_hd])]),
		age = as.numeric(trimws(r_bas$HMAGE[is_hd])),
		civil_status = unname(cs_map[trimws(r_bas$HMCS[is_hd])]),
		education_years = as.numeric(trimws(r_bas$HMEDUC[is_hd]))
	)
	d_hd <- d_hd[!duplicated(d_hd$hhid), ]
	d_bas <- merge(hh_sz, d_hd, by="hhid", all.x=TRUE, sort=FALSE)

	# Crop and loss-reason decoders
	crop_tbl <- data.frame(
		code = 1:11,
		crop = c("rice", "rice", "rice", "wheat", "barley", "soybean", "sweetpotato", "oilseed", "vegetable", NA, NA),
		rice_type = c("japonica", "indica", "hybrid", rep(NA_character_, 8))
	)
	parse_crop <- function(x) {
		x <- trimws(as.character(x))
		code <- rep(NA_integer_, length(x))
		variety <- rep(NA_character_, length(x))
		is_code <- !is.na(x) & x %in% as.character(1:11)
		code[is_code] <- as.integer(x[is_code])
		is_cv <- !is.na(x) & grepl("^[0-9]+-[0-9]", x)
		code[is_cv] <- as.integer(sub("-.*", "", x[is_cv]))
		variety[is_cv] <- sub("^[0-9]+-", "", x[is_cv])
		# Xiushui (秀水) japonica rice varieties
		is_xs <- !is.na(x) & (grepl("\u79c0\u6c34", x) | x %in% c("03", "09", "110"))
		code[is_xs] <- 1L
		variety[is_xs] <- paste("Xiushui", sub("\u79c0\u6c34", "", x[is_xs]))
		# Hybrid rice 2070 (杂交2070)
		is_hyb <- !is.na(x) & x %in% c("2070", "\u6742\u4ea42070")
		code[is_hyb] <- 3L
		variety[is_hyb] <- "2070"
		code[!is.na(code) & code > 11L] <- NA_integer_
		crop <- crop_tbl$crop[match(code, crop_tbl$code)]
		rtype <- crop_tbl$rice_type[match(code, crop_tbl$code)]
		# Chinese crop/variety names
		is_gn <- !is.na(x) & x == "\u82b1\u80b21\u53f7"
		crop[is_gn] <- "groundnut"
		variety[is_gn] <- "Huayu 1"
		crop[!is.na(x) & grepl("\u68a8", x)] <- "pear"
		crop[!is.na(x) & x == "\u6843\u6728"] <- "peach"
		crop[!is.na(x) & grepl("\u82a6\u7b0b", x)] <- "asparagus"
		crop[!is.na(x) & x == "\u83dc\u7c7b"] <- "vegetable"
		crop[!is.na(x) & x == "\u897f\u74dc"] <- "watermelon"
		crop[!is.na(x) & x %in% c("\u6c34\u679c", "11\uff08\u6c34\u679c\uff09", "\u6c34\u679c\uff08\u68a8\u3001\u6843\uff09")] <- "fruit"
		data.frame(
			crop = crop,
			variety = variety,
			variety_type = rtype,
			crop_label = x
		)
	}

	pmeth_map <- c(
		"1" = "direct seeding",
		"2" = "transplanting",
		"1\uff1b2" = "direct seeding; transplanting",
		"2\u20141" = "direct seeding; transplanting"
	)
	loss_label_map <- c(
		"1"="drought", "2"="flood", "3"="typhoon", "4"="diseases",
		"5"="insects", "6"="weeds", "7"="low input use", "8"="others",
		"4\u30015"="diseases; insects", "4\u20145"="diseases; insects",
		"3\u30014\u30015"="typhoon; diseases; insects",
		"6(\u57fa\u80a5\u6295\u5165\u4e0d\u8db3)"="weeds; low input use",
		"\u5929\u6c14"="weather", "\u6c14\u5019"="weather", "\u5929\u6c14\u53cd\u590d"="weather",
		"\u6c14\u5019\u548c\u75c5\u866b"="weather; diseases; insects",
		"\u75c5\u5bb3\u7b49\u5929\u6c14\u5f71\u54cd"="diseases; weather"
	)
	loss_stress_map <- c(
		"1"="drought", "2"="flood", "3"="wind", "4"="disease",
		"5"="pests", "6"="weeds", "8"="other",
		"4\u30015"="disease; pests", "4\u20145"="disease; pests",
		"3\u30014\u30015"="wind; disease; pests",
		"6(\u57fa\u80a5\u6295\u5165\u4e0d\u8db3)"="weeds",
		"\u6c14\u5019\u548c\u75c5\u866b"="disease; pests",
		"\u75c5\u5bb3\u7b49\u5929\u6c14\u5f71\u54cd"="disease"
	)

	# Helper to assemble one household x season table from its 4 raw sheets (merged by hhid)
	build_season <- function(rag, rla, rlb, rpr, sfx, label, year) {
		get_col <- function(df, base) {
			# Handle CE.10 / CE.11 (where sfx precedes .10 / .11)
			nm <- if (grepl("\\.", base)) sub("\\.", paste0(sfx, "."), base) else paste0(base, sfx)
			trimws(as.character(df[[nm]]))
		}

		# Build clean per-sheet tables and merge by hhid
		d_ag <- data.frame(
			hhid = paste(trimws(rag$VLAGE), trimws(rag$HHNO), sep="_"),
			vcode = as.integer(trimws(rag$VLAGE)),
			ar = get_col(rag, "AR"),
			cr = get_col(rag, "CR")
		)
		d_la <- data.frame(
			hhid = paste(trimws(rla$VLAGE), trimws(rla$HHNO), sep="_"),
			lp = get_col(rla, "LP"),
			np_lp = get_col(rla, "NP"),
			tmp_lp = get_col(rla, "TMP"),
			ce_cost = get_col(rla, "CE.10"),
			ce_meth = get_col(rla, "CE.11"),
			vs = get_col(rla, "VS"),
			tmce = get_col(rla, "TMCE"),
			wd = get_col(rla, "WD"),
			nw = get_col(rla, "NW"),
			vh = get_col(rla, "VH"),
			tmh = get_col(rla, "TMH")
		)
		d_lb <- data.frame(
			hhid = paste(trimws(rlb$VLAGE), trimws(rlb$HHNO), sep="_"),
			irr = get_col(rlb, "IRR"),
			ni = get_col(rlb, "NI"),
			tmi = get_col(rlb, "TMI"),
			fer = get_col(rlb, "FER"),
			nf = get_col(rlb, "NF"),
			qf = get_col(rlb, "QF"),
			qnf = get_col(rlb, "QNF"),
			qpf = get_col(rlb, "QPF"),
			qkf = get_col(rlb, "QKF"),
			tmf = get_col(rlb, "TMF"),
			pest = get_col(rlb, "PEST"),
			np_pest = get_col(rlb, "NP"),
			tmp_pest = get_col(rlb, "TMP"),
			tmht = get_col(rlb, "TMHT"),
			tmo = get_col(rlb, "TMO")
		)
		d_pr <- data.frame(
			hhid = paste(trimws(rpr$VLAGE), trimws(rpr$HHNO), sep="_"),
			prod = get_col(rpr, "CR"),
			pric = get_col(rpr, "PRIC"),
			pstus = get_col(rpr, "PSTUS"),
			np_y = get_col(rpr, "NP"),
			r1 = get_col(rpr, "R1")
		)

		m <- merge(d_ag, d_la, by="hhid", all.x=TRUE, sort=FALSE)
		m <- merge(m, d_lb, by="hhid", all.x=TRUE, sort=FALSE)
		m <- merge(m, d_pr, by="hhid", all.x=TRUE, sort=FALSE)
		stopifnot(nrow(m) == nrow(rag))

		# Early 2005 HH 3_195 entered two crops side-by-side separated by "／"; split into two rows
		slash_idx <- which(!is.na(m$ar) & grepl("\uff0f", m$ar))
		if (length(slash_idx) > 0L) {
			split_rows <- lapply(slash_idx, function(k) {
				row_a <- m[k, , drop=FALSE]
				row_b <- m[k, , drop=FALSE]
				for (cn in setdiff(names(m), c("hhid", "vcode"))) {
					val <- m[[cn]][k]
					if (!is.na(val) && grepl("\uff0f", val)) {
						pts <- strsplit(val, "\uff0f")[[1]]
						row_a[[cn]] <- trimws(pts[1])
						row_b[[cn]] <- trimws(pts[2])
					}
				}
				rbind(row_a, row_b)
			})
			m <- rbind(m[-slash_idx, , drop=FALSE], do.call(rbind, split_rows))
		}

		# Explicit cleaning of inspected non-numeric entries before as.numeric()
		# "自己播土" = self-broadcast soil (no cash land-prep cost)
		m$lp[m$lp == "\u81ea\u5df1\u64ad\u571f"] <- NA_character_
		# "随时" / "随机" = ad hoc / as needed (no fixed count)
		m$nw[m$nw %in% c("\u968f\u65f6", "\u968f\u673a")] <- NA_character_
		m$ni[m$ni == "\u968f\u673a"] <- NA_character_
		# "5、6" = 5 or 6 applications (ambiguous integer)
		m$nf[m$nf == "5\u30016"] <- NA_character_
		# "4至6天" = 4 to 6 days -> midpoint 5
		m$tmf[m$tmf == "4\u81f36\u5929"] <- "5"
		# "复合" = compound NPK fertilizer in N/P/K breakdown columns
		is_npk <- (!is.na(m$qnf) & m$qnf == "\u590d\u5408") |
			(!is.na(m$qpf) & m$qpf == "\u590d\u5408") |
			(!is.na(m$qkf) & m$qkf == "\u590d\u5408")
		m$qnf[m$qnf == "\u590d\u5408"] <- NA_character_
		m$qpf[m$qpf == "\u590d\u5408"] <- NA_character_
		m$qkf[m$qkf == "\u590d\u5408"] <- NA_character_

		ha <- as.numeric(m$ar) * mu
		lab_mat <- cbind(
			as.numeric(m$tmp_lp), as.numeric(m$tmce), as.numeric(m$tmh),
			as.numeric(m$tmi), as.numeric(m$tmf), as.numeric(m$tmp_pest),
			as.numeric(m$tmht), as.numeric(m$tmo)
		)
		lab_days <- ifelse(rowSums(!is.na(lab_mat)) > 0, rowSums(lab_mat, na.rm=TRUE), NA_real_)
		fert_amt <- as.numeric(m$qf) / ha

		# Combine applied fertilizer classes (N, P, K product columns + compound NPK) into ;-separated fertilizer_type
		has_n <- !is.na(as.numeric(m$qnf)) & as.numeric(m$qnf) > 0
		has_p <- !is.na(as.numeric(m$qpf)) & as.numeric(m$qpf) > 0
		has_k <- !is.na(as.numeric(m$qkf)) & as.numeric(m$qkf) > 0
		ft_list <- mapply(function(npk, n, p, k) {
			vals <- c(if (npk) "NPK", if (n) "N", if (p) "P", if (k) "K")
			if (length(vals) == 0L) NA_character_ else paste(vals, collapse=";")
		}, is_npk, has_n, has_p, has_k, USE.NAMES=FALSE)

		out <- data.frame(
			hhid = m$hhid,
			vcode = m$vcode,
			season = label,
			harvest_date = year,
			parse_crop(m$cr),
			hh_field_size = ha,
			planting_method = unname(pmeth_map[m$ce_meth]),
			land_prep_times = as.integer(as.numeric(m$np_lp)),
			weeding_times = as.integer(as.numeric(m$nw)),
			irrigation_number = as.integer(as.numeric(m$ni)),
			fertilizer_times = as.integer(as.numeric(m$nf)),
			biocide_times = as.integer(as.numeric(m$np_pest)),
			fertilizer_amount = fert_amt,
			fertilizer_type = ft_list,
			land_prep_cost = as.numeric(m$lp) / ha,
			planting_cost = as.numeric(m$ce_cost) / ha,
			seed_cost = as.numeric(m$vs) / ha,
			weeding_cost = as.numeric(m$wd) / ha,
			herbicide_cost = as.numeric(m$vh) / ha,
			irrigation_cost = as.numeric(m$irr) / ha,
			fertilizer_cost = as.numeric(m$fer) / ha,
			biocide_cost = as.numeric(m$pest) / ha,
			labour = lab_days / ha,
			hh_yield = as.numeric(m$prod) / ha,
			expected_yield = as.numeric(m$np_y) / ha,
			crop_price = as.numeric(m$pric),
			production_status = unname(c("1"="on or above average yield", "2"="below average yield")[m$pstus]),
			season_constraint = unname(loss_label_map[m$r1]),
			stress = unname(loss_stress_map[m$r1]),
			currency = "CNY"
		)
		out[!is.na(out$crop_label) & !is.na(out$hh_field_size) & out$hh_field_size > 0, ]
	}

	d_l04 <- build_season(r_ag1, r_l1, r_l2, r_pr1, "L04", "late", "2004")
	d_e05 <- build_season(r_ag2, r_l3, r_l4, r_pr2, "E05", "early", "2005")
	d_m05 <- build_season(r_ag3, r_l5, r_l6, r_pr3, "M05", "middle", "2005")
	d_hh <- rbind(d_l04, d_e05, d_m05)
	d_hh$crop_key <- ifelse(is.na(d_hh$crop), paste0("raw:", d_hh$crop_label), d_hh$crop)
	stopifnot(!anyDuplicated(d_hh[, c("hhid", "season", "crop_key")]))

	# Parcel x season records from LANDU
	lu_ha <- as.numeric(trimws(r_lu$PAREA)) * mu
	tsoil_map <- c("1"="red soil", "2"="other", "2\u6c99"="sandy", "2\u7070"="other", "\u7c98\u571f"="clay")
	typeo_map <- c("1"="family plot", "2"="contracted plot", "3"="rented out", "4"="rented in", "\u5f81\u7528"="requisitioned")
	typep_map <- c("1"="paddy field", "2"="dry land", "3"="sloping field", "4"="water area")
	topog_map <- c("1"="lowland flat", "2"="upland flat", "3"="upland sloping", "4"="pond")
	qsoil_map <- c("1"="good", "2"="average", "3"="poor")
	irig_map <- c("1"=TRUE, "2"=FALSE)

	# Explicit cleaning of PRE05: "1400（中稻）" = 1400 kg; "850、500" etc. are unsplit two-crop rows -> NA
	pre05 <- trimws(as.character(r_lu$PRE05))
	pre05[pre05 == "1400\uff08\u4e2d\u7a3b\uff09"] <- "1400"
	pre05[!is.na(pre05) & grepl("\u3001", pre05)] <- NA_character_

	lpos_typep <- unname(typep_map[trimws(r_lu$TYPEP)])
	lpos_topog <- unname(topog_map[trimws(r_lu$TOPOG)])
	lpos <- ifelse(!is.na(lpos_topog) & !is.na(lpos_typep), paste(lpos_topog, lpos_typep, sep="; "),
		ifelse(!is.na(lpos_topog), lpos_topog, lpos_typep))

	lu_base <- data.frame(
		hhid = paste(trimws(r_lu$VLAGE), trimws(r_lu$HHNO), sep="_"),
		vcode = as.integer(trimws(r_lu$VLAGE)),
		field_id = trimws(as.character(r_lu$PNO)),
		field_size = lu_ha,
		landscape_position = lpos,
		land_tenure = unname(typeo_map[trimws(r_lu$TYPEO)]),
		soil_type = unname(tsoil_map[trimws(r_lu$TSOIL)]),
		soil_quality = unname(qsoil_map[trimws(r_lu$QSOIL)]),
		irrigated = unname(irig_map[trimws(r_lu$IRIG)])
	)
	d_lu1 <- cbind(lu_base, season="late", harvest_date="2004", parse_crop(r_lu$CRL04), yield=as.numeric(trimws(r_lu$PRL04)) / lu_ha)
	d_lu2 <- cbind(lu_base, season="early", harvest_date="2005", parse_crop(r_lu$CRE05), yield=as.numeric(pre05) / lu_ha)
	d_lu3 <- cbind(lu_base, season="middle", harvest_date="2005", parse_crop(r_lu$CRM05), yield=as.numeric(trimws(r_lu$PRM05)) / lu_ha)
	d_lu <- rbind(d_lu1, d_lu2, d_lu3)
	d_lu <- d_lu[!is.na(d_lu$crop_label), ]
	d_lu$crop_key <- ifelse(is.na(d_lu$crop), paste0("raw:", d_lu$crop_label), d_lu$crop)

	# Merge parcels (LANDU) with household x season x crop management (AGPRAC/LABOR/PROD)
	names(d_hh)[names(d_hh) %in% c("crop", "variety", "variety_type", "crop_label")] <-
		paste0("hh_", c("crop", "variety", "variety_type", "crop_label"))
	d <- merge(d_lu, d_hh, by=c("hhid", "vcode", "season", "harvest_date", "crop_key"), all=TRUE, sort=FALSE)
	d$crop[is.na(d$crop)] <- d$hh_crop[is.na(d$crop)]
	d$variety[is.na(d$variety)] <- d$hh_variety[is.na(d$variety)]
	d$variety_type[is.na(d$variety_type)] <- d$hh_variety_type[is.na(d$variety_type)]
	d$crop_label[is.na(d$crop_label)] <- d$hh_crop_label[is.na(d$crop_label)]
	d$field_size[is.na(d$field_size)] <- d$hh_field_size[is.na(d$field_size)]
	d$yield[is.na(d$yield)] <- d$hh_yield[is.na(d$yield)]
	d[, c("crop_key", "hh_crop", "hh_variety", "hh_variety_type", "hh_crop_label", "hh_field_size", "hh_yield")] <- NULL

	# Four survey villages verified against GADM v4.1 China level 3
	dgeo <- data.frame(
		vcode = 1:4,
		country = "China",
		adm1 = c("Zhejiang", "Hunan", "Zhejiang", "Jiangxi"),
		adm2 = c("Hangzhou", "Changsha", "Jiaxing", "Nanchang"),
		adm3 = c("Fuyang", "Ningxiang", "Jiashan", "Nanchang Xi\u00e0n"),
		location = c("Fangquan", "Xieleqiao", "Changjiang", "Fuxia"),
		latitude = c(30.0500, 28.0358, 30.8300, 28.5300),
		longitude = c(119.9600, 112.3669, 120.9300, 115.9300),
		geo_uncertainty = c(15000, 5000, 15000, 10000),
		geo_source = c(
			"Fuyang district/village approximate point (Mapcarta)",
			"Xieleqiao, Ningxiang (Wikipedia)",
			"Jiashan county/village approximate point (Wikipedia)",
			"Fuxia, Bayi Township, Nanchang (web gazetteer)"
		)
	)

	n_rows <- nrow(d)
	d <- merge(d, d_bas, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, dgeo, by="vcode", all.x=TRUE, sort=FALSE)
	d$vcode <- NULL
	stopifnot(nrow(d) == n_rows, !anyNA(d$latitude))

	ypart_map <- c(
		rice="grain", wheat="grain", barley="grain",
		soybean="seed", oilseed="seed", groundnut="pod",
		sweetpotato="roots", pear="fruit", peach="fruit",
		watermelon="fruit", fruit="fruit", asparagus="stems"
	)
	d$yield_part <- unname(ypart_map[d$crop])
	d$survey_year <- 2005L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$trial_id <- as.character(seq_len(nrow(d)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
