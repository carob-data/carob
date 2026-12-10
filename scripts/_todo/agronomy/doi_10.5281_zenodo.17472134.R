# R script for "carob"
# license: GPL (>=3)

## NOTES
# Raimat (Lleida, Catalonia, Spain) Chardonnay vineyard experiment 2024 (ET4DROUGHT): cover crop (C) vs tillage (LL) crossed with full (1 / 100%) vs deficit irrigation (12 plots).
# Exact trial coordinates (41d39'50.32"N, 0d29'33.76"E -> 41.66398, 0.49271) come from the bundled readme.txt files (geo_from_source = TRUE).
# Harvest (2024-08-28, 3 vines/plot), midday stem water potential (7 dates, bar -> -bar/10 MPa), canopy geometry (2024-05-28), FIPAR ceptometer (6 dates, IPAR = 1 - mean(below)/above), neutron probe soil moisture profiles (17 dates x 20-180 cm depths in plots 2, 5, 8, 11; gravimetric % H / 100 -> soil_GWC), and LI-600 porometer measurements (6 dates with unambiguous plot mapping) are all preserved in long linked via record_id.
# Variety "Chardonnay" comes from ET4DROUGHT_IRTA_Intercepcio radiacio_2024.xls header ("Vinya Chardonnay Raimat 2024").

## ISSUES
# Vine spacing / plant density is not stated in the files, so kg/vine cannot be converted to yield in kg/ha (yield omitted).
# Fertilizer rates, planting date (perennial vineyard), yield moisture, and cover-crop species are not reported.
# "IRTA" is not yet in terminag values_organization.csv.
# Porometer file 2024-07-16 has 56 rows with blank remark column (not 36 or 72 matching 12 plots x 3/6) and is omitted to avoid misassigning plots.

## NOT PROCESSED
# ET4DROUGHT_IRTA_2024_07_16_porometro.xlsx (56 rows without plot remarks) and raw LI-600 sensor diagnostic columns beyond gsw, E_apparent, Tleaf, PhiPS2, ETR.
# Raw neutron-probe calibration count sheets (Summary sheet already applies calibration to % H).
# desktop.ini and readme.txt files.

## NEW VARIABLES
# yield_per_plant_: mean grape bunch fresh weight across 3 sampled vines per plot (kg/vine).
# bunches_per_vine_: mean grape bunch count across 3 sampled vines per plot (count/vine).
# irrigation_deficit_: logical, TRUE for deficit irrigation and FALSE for full (100%) irrigation.
# vine_yield_: individual vine bunch fresh weight (kg) in long table.
# vine_bunches_: individual vine bunch count in long table.
# stem_water_potential_: midday stem water potential (MPa, converted from pressure-chamber bar as -bar / 10).
# canopy_height_top_, canopy_height_bottom_, canopy_width_: vineyard canopy top height, bottom height, and width (m).
# stomatal_conductance_: leaf stomatal conductance gsw (mol H2O m-2 s-1, LI-600 porometer).
# transpiration_: apparent leaf transpiration E_apparent (mmol H2O m-2 s-1, LI-600 porometer).
# leaf_temperature_: leaf temperature Tleaf (degrees C, LI-600 porometer).
# phi_ps2_, electron_transport_rate_: PSII quantum yield (PhiPS2) and electron transport rate (ETR, umol m-2 s-1, LI-600 porometer).
# data_organization value not yet in terminag: "IRTA".


carob_script <- function(path) {

"
Field data collection in a vineyard experiment with cover crop and tillage during 2024

This dataset correponds to physiological measurements conducted in a vineyard trial with different treatments including cover crop and tillage, as well as full and deficit irrigation. Measurements include stem water potential, leaf gas exchanges, harvest and also soil water content measured with neutron probe.
"

	uri <- "doi:10.5281/zenodo.17472134"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=NA,
		data_organization = "IRTA",
		publication = NA,
		project = "ET4DROUGHT",
		design = NA,
		data_type = "experiment",
		treatment_vars = "cover_crop_used;land_prep_method;irrigation_deficit_",
		response_vars = "yield_per_plant_;bunches_per_vine_;stem_water_potential_;IPAR;soil_GWC;stomatal_conductance_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "ET4DROUGHT_IRTA_Cosecha_2024.xls"]
	r <- carobiner::read.excel(f, skip=11)
	# 12 plots; drop trailing summary rows
	r <- r[!is.na(r[[1]]) & r[[1]] %in% 1:12, ]

	pes <- cbind(as.numeric(r[[5]]), as.numeric(r[[7]]), as.numeric(r[[9]]))
	n_bunch <- cbind(as.numeric(r[[4]]), as.numeric(r[[6]]), as.numeric(r[[8]]))

	trt_soil <- trimws(as.character(r[[2]]))
	subtrt <- trimws(as.character(r[[3]]))
	full_irr <- grepl("1|100", subtrt)

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = "Raimat_2024",
		plot_id = as.character(as.integer(r[[1]])),
		treatment = paste(trt_soil, subtrt, sep="_"),
		cover_crop_used = trt_soil == "C",
		land_prep_method = ifelse(trt_soil == "LL", "tillage", "none"),
		irrigated = TRUE,
		irrigation_deficit_ = !full_irr,
		yield_per_plant_ = rowMeans(pes, na.rm=TRUE),
		bunches_per_vine_ = rowMeans(n_bunch, na.rm=TRUE),
		harvest_date = "2024-08-28",
		crop = "grape",
		variety = "Chardonnay",
		yield_part = "fruit",
		yield_isfresh = TRUE,
		country = "Spain",
		adm1 = "Catalonia",
		location = "Raimat",
		# Trial coordinates from bundled readme.txt: 41d39'50.32"N, 0d29'33.76"E
		latitude = 41 + 39/60 + 50.32/3600,
		longitude = 0 + 29/60 + 33.76/3600,
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = FALSE
	)

	rid_of <- function(p) d$record_id[match(as.character(as.integer(p)), d$plot_id)]

	# 1. Individual vine harvest observations (3 vines per plot)
	l_vines <- do.call(rbind, lapply(1:3, function(v) {
		data.frame(
			record_id = d$record_id,
			date = "2024-08-28",
			order = as.integer(v),
			vine_yield_ = pes[, v],
			vine_bunches_ = n_bunch[, v]
		)
	}))

	# 2. Midday stem water potential across 7 dates (pressure chamber readings in bar -> -bar/10 MPa)
	fs <- ff[basename(ff) == "ET4DROUGHT_IRTA_Potencial stem 2024.xlsx"]
	date_sheets <- c("2024-05-28", "2024-06-27", "2024-07-03", "2024-07-18", "2024-07-30", "2024-08-19", "2024-09-13")
	swp_list <- lapply(date_sheets, function(sh) {
		x <- carobiner::read.excel(fs, sheet=sh, skip=10)
		x <- x[!is.na(x[[1]]) & x[[1]] %in% 1:12, ]
		if (!nrow(x)) return(NULL)
		rid <- rid_of(x[[1]])
		do.call(rbind, lapply(1:3, function(k) {
			val <- as.numeric(x[[3 + k]])
			data.frame(
				record_id = rid,
				date = sh,
				order = as.integer(k),
				stem_water_potential_ = -val / 10
			)
		}))
	})
	l_swp <- do.call(rbind, swp_list)
	l_swp <- l_swp[!is.na(l_swp$record_id) & !is.na(l_swp$stem_water_potential_), ]

	# 3. Canopy geometry (Dosel vegetativo, 2024-05-28, m); data rows start at row 11
	fdos <- ff[basename(ff) == "ET4DROUGHT_IRTA_Dosel vegetativo_2024.xls"]
	rdos <- carobiner::read.excel(fdos, sheet="2024-05-28", skip=10, col_names=FALSE, col_types="text")
	p_dos <- trimws(as.character(rdos[[1]]))
	keep_dos <- p_dos %in% as.character(1:12)
	l_dos <- data.frame(
		record_id = rid_of(as.integer(p_dos[keep_dos])),
		date = "2024-05-28",
		canopy_height_top_ = as.numeric(rdos[[6]][keep_dos]),
		canopy_height_bottom_ = as.numeric(rdos[[7]][keep_dos]),
		canopy_width_ = as.numeric(rdos[[8]][keep_dos])
	)

	# 4. Ceptometer FIPAR across 6 dates (IPAR = 1 - mean(5 below-canopy PAR) / Above PAR)
	ffip <- ff[basename(ff) == "ET4DROUGHT_IRTA_Intercepcio radiacio_2024.xls"]
	fip_dates <- c("2024-05-09", "2024-05-28", "2024-06-27", "2024-07-18", "2024-08-19", "2024-09-13")
	parse_fip_half <- function(x, c_pe, c_arb, c_b1, c_b5, c_abv, dt) {
		if (ncol(x) < c_abv) return(NULL)
		pe_s <- trimws(as.character(x[[c_pe]]))
		arb_s <- trimws(as.character(x[[c_arb]]))
		ok <- which(pe_s %in% as.character(1:12) & arb_s %in% c("1", "2", "3"))
		if (!length(ok)) return(NULL)
		pe <- as.integer(pe_s[ok])
		arb <- as.integer(arb_s[ok])
		# Above reading is on the first vine row (Arb = 1) of each 3-vine plot block
		abv_raw <- rep(NA_real_, length(ok))
		is_first <- arb == 1L
		abv_raw[is_first] <- as.numeric(x[[c_abv]][ok[is_first]])
		abv <- abv_raw
		for (k in seq_along(ok)) {
			if (is.na(abv[k])) {
				same_p <- which(pe == pe[k] & !is.na(abv_raw))
				if (length(same_p)) abv[k] <- abv_raw[same_p[1]]
			}
		}
		below <- sapply(c_b1:c_b5, function(cc) as.numeric(x[[cc]][ok]))
		bmean <- rowMeans(below, na.rm=TRUE)
		ipar <- 1 - bmean / abv
		ipar[is.nan(ipar) | is.infinite(ipar) | ipar < 0 | ipar > 1] <- NA_real_
		data.frame(
			record_id = rid_of(pe),
			date = dt,
			order = arb,
			IPAR = round(ipar, 4)
		)
	}
	fip_list <- lapply(fip_dates, function(dt) {
		x <- carobiner::read.excel(ffip, sheet=dt, skip=9, col_names=FALSE, col_types="text", na=c("", "NA", "#DIV/0!"))
		rbind(
			parse_fip_half(x, 1, 2, 5, 9, 11, dt),
			parse_fip_half(x, 13, 14, 16, 20, 22, dt)
		)
	})
	l_fip <- do.call(rbind, fip_list)
	l_fip <- l_fip[!is.na(l_fip$record_id) & !is.na(l_fip$IPAR), ]

	# 5. Neutron probe soil moisture profiles (Summary sheet: 17 dates x depths 20-180 cm, plots 2, 5, 8, 11)
	fsn <- ff[basename(ff) == "ET4DROUGHT_IRTA_Sondaneutronesvinya_2024.xls"]
	rsn <- carobiner::read.excel(fsn, sheet="Summary", col_names=FALSE, col_types="text", na=c("", "NA", "#DIV/0!", "#VALUE!"))
	c1_s <- trimws(as.character(rsn[[1]]))
	# Date header rows sit 1 row above "Profunditat"
	drows <- which(c1_s == "Profunditat") - 1L
	drows <- drows[drows >= 1L & !is.na(c1_s[drows])]
	p_cols <- list("2"=2:5, "5"=6:9, "8"=10:13, "11"=14:17)
	sn_parts <- list()
	for (dr in drows) {
		dt <- as.character(as.Date(as.numeric(c1_s[dr]), origin="1899-12-30"))
		for (ri in (dr + 2L):min(dr + 10L, nrow(rsn))) {
			dep_s <- c1_s[ri]
			if (is.na(dep_s) || !(dep_s %in% as.character(seq(20, 180, by=20)))) next
			dep <- as.numeric(dep_s)
			for (pname in names(p_cols)) {
				vals <- as.numeric(unlist(rsn[ri, p_cols[[pname]]]))
				if (all(is.na(vals))) next
				# Calibrated gravimetric % H (Calibració 2024) -> g/g (/100) for soil_GWC
				sn_parts[[length(sn_parts) + 1L]] <- data.frame(
					record_id = rid_of(as.integer(pname)),
					date = dt,
					depth_top = dep - 10,
					depth_bottom = dep + 10,
					soil_GWC = round(mean(vals, na.rm=TRUE) / 100, 4)
				)
			}
		}
	}
	l_sn <- do.call(rbind, sn_parts)

	# 6. LI-600 porometer measurements across 6 dates with unambiguous plot mapping (skipping 56-row unremarked 2024-07-16)
	pfs <- sort(ff[grepl("_porometro\\.xlsx$", basename(ff))])
	pfs <- pfs[!grepl("2024_07_16", basename(pfs))]
	poro_parts <- lapply(pfs, function(pf) {
		dt <- sub(".*(2024)_([0-9]{2})_([0-9]{2})_porometro\\.xlsx$", "\\1-\\2-\\3", basename(pf))
		px <- carobiner::read.excel(pf, col_names=FALSE, col_types="text", na=c("", "NA", "NaN"))
		hdr <- trimws(as.character(unlist(px[2, ])))
		body <- px[4:nrow(px), , drop=FALSE]
		obs_s <- trimws(as.character(body[[1]]))
		body <- body[!is.na(obs_s) & nzchar(obs_s), , drop=FALSE]
		if (!nrow(body)) return(NULL)
		rem <- trimws(as.character(body[[6]]))
		has_rem <- !is.na(rem) & grepl("^[0-9]+\\.[0-9]+", rem)
		if (sum(has_rem) >= nrow(body) - 2L) {
			pid <- rep(NA_integer_, nrow(body))
			pid[has_rem] <- as.integer(sub("\\..*$", "", rem[has_rem]))
		} else if (nrow(body) == 72L) {
			pid <- rep(1:12, each=6L)
		} else if (nrow(body) == 36L) {
			pid <- rep(1:12, each=3L)
		} else {
			return(NULL)
		}
		get_col <- function(nm) {
			j <- which(hdr == nm)[1]
			if (is.na(j)) return(rep(NA_real_, nrow(body)))
			as.numeric(body[[j]])
		}
		out <- data.frame(
			record_id = rid_of(pid),
			date = dt,
			order = ave(seq_len(nrow(body)), pid, FUN=seq_along),
			stomatal_conductance_ = get_col("gsw"),
			transpiration_ = get_col("E_apparent"),
			leaf_temperature_ = get_col("Tleaf"),
			phi_ps2_ = get_col("PhiPS2"),
			electron_transport_rate_ = get_col("ETR")
		)
		out[!is.na(out$record_id) & !is.na(out$stomatal_conductance_), ]
	})
	l_poro <- do.call(rbind, poro_parts)

	dlong <- carobiner::bindr(l_vines, l_swp, l_dos, l_fip, l_sn, l_poro)
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong)
}
