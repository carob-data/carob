# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_regime: "full irrigation", "deficit irrigation 50%", "partial root-zone drying 50%" or "partial root-zone drying 25%" (% of the water of full irrigation)
# water_restriction_start: when the restriction of irrigation started (weeks after planting)
# leaf_RWC: relative water content of the leaf (%)
# leaf_osmotic_potential: osmotic potential of the leaf (MPa)

carob_script <- function(path) {

"
Replication data for: Effect of partial root-zone drying irrigation timing on potato tuber yield and water use efficiency

Partial root-zone drying (PRD) is an irrigation technique which has shown increased water use efficiency (WUE) without yield reductions in potato and other crops. However, questions remain as to the effect of the water restriction initiation timing and the level of alternate water restriction on the response of the potato crop. In this study, we tested: two PRD treatments with 25% (PRD25) and 50% (PRD50) of total water used in full irrigation (FI, as control), and a deficit irrigation treatment with 50% of water restriction (DI50). Two water restriction initiation timings were tested at: 6 weeks (WRIT6w) and 8 weeks (WRIT8w) after planting. Osmotic potential, osmotic adjustment, relative water content and chlorophyll concentration were assessed in four dates during the growing period. PRD50 initiated at WRIT6w showed the highest WUE without a tuber yield reduction respect to the control. While plants under PRDs and DI50 showed lower   than FI, PRDs treatments promoted higher osmotic adjustment particularly in WRIT6w. Our study suggests that early PRDs with mild water restriction allow drought hardiness (improving water stress response) and water saving avoiding a dramatic yield tuber reduction.
"

issues <- "
	Four relative water contents are the same for WRIT8w B5 FI and DI50 as for WRIT6w B4 PRD50 and PRD25; one of the two is wrong.
	The relative water contents of WRIT8w B7 PRD25 and B8 PRD25 are the same on three of the four dates.
	Blocks B5 to B8 (relative water content and SPAD of WRIT8w) are taken as B1 to B4 of the other sheets; this is not documented.
	The variety is not in the dataset.
"

notes <- "
	Potato with full, deficit and partial root-zone drying irrigation, starting 6 or 8 weeks after planting; CIP, Lima, 2009.
	The Read me sheet exchanges the meaning of WRIT6w and WRIT8w; the abstract is used.
	The irrigation amount (sheet CWD) is the same for all blocks of a treatment.
	Days after treatment are converted to days after planting with a start at 42 or 56 days.
	The yield is taken to be fresh weight, as usual for potato (4 to 30 t/ha).
	The months of planting and harvest are from the metadata of the dataset.
	The full text of the paper was not available.
	MISSING: fertilizer, variety, spacing, plot size, days of planting and harvest.
"

	uri <- "doi:10.21223/P3/MIVGMU"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIP",
		publication = "doi:10.1016/j.agwat.2013.03.009",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "irrigation_regime;water_restriction_start",
		response_vars = "yield;WP_irrigation;SPAD;leaf_RWC;leaf_osmotic_potential",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Datos Yactayo et al_2013 (PRD).xlsx"]

	r1 <- carobiner::read.excel(f, sheet="TY")
	r2 <- carobiner::read.excel(f, sheet="CWD")
	r3 <- carobiner::read.excel(f, sheet="WUE", skip=5)
	r4 <- carobiner::read.excel(f, sheet="Weather data")

	names(r1)[4] <- "yield"
	names(r2)[4] <- "water"
	names(r3)[4] <- "wue"
	x <- merge(r1, r2, by=c("T", "B", "TRT"))
	x <- merge(x, r3, by=c("T", "B", "TRT"))

	regime <- c(FI="full irrigation", DI50="deficit irrigation 50%",
		PRD50="partial root-zone drying 50%", PRD25="partial root-zone drying 25%")

	d <- data.frame(
		record_id = 1:nrow(x),
		plot_id = paste(x$T, x$TRT, x$B, sep="_"),
		rep = as.integer(gsub("B", "", x$B)),
		treatment = paste(x$T, x$TRT, sep="_"),
		irrigation_regime = regime[x$TRT],
		water_restriction_start = c(WRIT6w=6, WRIT8w=8)[x$T],
		yield = x$yield * 1000,
		# m3/ha to mm
		irrigation_amount = x$water / 10,
		WP_irrigation = x$wue,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		trial_id = "CIP_2009",
		crop = "potato",
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		site = "CIP experimental station",
		latitude = -12.076289,
		longitude = -76.948417,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "LLM memory",
		planting_date = "2009-06",
		harvest_date = "2009-11",
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	# These sheets have a table for WRIT6w and one for WRIT8w, each with its own dates
	v <- NULL
	for (sheet in c("RWC", "Chl SPAD", "OP")) {
		r <- carobiner::read.excel(f, sheet=sheet, col_names=FALSE)
		names(r) <- c("T", "B", "TRT", "m1", "m2", "m3", "m4")
		days <- r[which(r$T == "T"), ]
		days$T <- c("WRIT6w", "WRIT8w")
		r <- r[which(r$T %in% c("WRIT6w", "WRIT8w")), ]
		block <- as.integer(gsub("B", "", r$B))
		block <- ifelse(block > 4, block - 4, block)
		for (m in c("m1", "m2", "m3", "m4")) {
			dat <- merge(data.frame(T=r$T, TRT=r$TRT, block=block, value=as.numeric(r[[m]])),
				data.frame(T=days$T, dat=as.integer(gsub("DAT", "", days[[m]]))), by="T")
			dat$variable <- sheet
			v <- rbind(v, dat)
		}
	}
	v$plot_id <- paste0(v$T, "_", v$TRT, "_B", v$block)
	v$DAP <- ifelse(v$T == "WRIT6w", 42L, 56L) + v$dat
	v <- merge(v, d[, c("plot_id", "record_id")], by="plot_id")

	rwc <- v[v$variable == "RWC", ]
	spad <- v[v$variable == "Chl SPAD", ]
	op <- v[v$variable == "OP", ]
	rwc <- data.frame(record_id=rwc$record_id, DAP=rwc$DAP, leaf_RWC=rwc$value)
	spad <- data.frame(record_id=spad$record_id, DAP=spad$DAP, SPAD=spad$value)
	op <- data.frame(record_id=op$record_id, DAP=op$DAP, leaf_osmotic_potential=op$value)
	long <- merge(rwc, spad, by=c("record_id", "DAP"), all=TRUE)
	long <- merge(long, op, by=c("record_id", "DAP"), all=TRUE)

	names(r4) <- c("date", "tmax", "tmin", "srad", "prec", "rhum")
	wth <- data.frame(
		country = "Peru",
		location = "La Molina",
		latitude = -12.076289,
		longitude = -76.948417,
		date = as.character(as.Date(r4$date)),
		tmax = r4$tmax,
		tmin = r4$tmin,
		# MJ/m2 to kJ/m2
		srad = r4$srad * 1000,
		prec = r4$prec,
		rhum = r4$rhum
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
