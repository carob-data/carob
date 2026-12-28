# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Multi-year assessment of Groundnut reference collection in field conditions (water stress and full irrigation) in Niger and India

Yield and agronomic trait assessment
"

issues <- "
	The moisture content is only clear for 2013-14 (dry weight). In Niger (2008-2010) pods were dried in air for a week
	The location of the trials in India is not given; Patancheru is assumed, as in Hamidou et al. 2012
	Fertilizer rates are not in the data; NPK 15-15-15 was used in Niger but the rate is not clear
	Pod yields in Niger in 2010 are very low, also with full irrigation (median 0.5 t/ha)
	One pod yield of 8.7 t/ha (Niger 2008, full irrigation) is kept but is very high
"

notes <- "
	The workbook has 11 trials, each with a sheet for full irrigation (WW) and for water stress (WS)
	SC in a sheet name is the ICRISAT Sahelian Center (Sadore, Niger); HT is the season with high temperature (Hamidou et al. 2013)
	The publications describe trials with the same genotypes, places and years; the metadata do not refer to them
	Empty weights became zeros in the 2009 sheets for Niger, so zeros in these sheets are NA
	A zero pod weight in other sheets is only NA if the haulm weight is also zero
	Negative weights and one pod weight of 12 t/ha are NA; negative haulm weights are the pod weight subtracted from zero
	Two haulm weights above 30 t/ha are NA
	Plant densities of 198 and 388 per m2 are NA; these are copies of the haulm weight
	Sheet WW-SC-HT-2012 also has six plots of WS-SC-HT-2012; these are only used once
	Variety names are harmonized; the suffix NIGER (local seed source) is removed
	MISSING: planting and harvest dates, moisture content, plot numbers in Niger (except 2012)
	NOT PROCESSED: tables with the mean of each genotype, columns labelled as wrong data, entry numbers, row numbers
"

	uri <- "doi:10.21421/D2/BQV1XO"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = "doi:10.1111/j.1439-037X.2012.00518.x;doi:10.1016/j.fcr.2011.10.009",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;irrigation_fulfillment",
		response_vars = "yield;fwy_residue;dmy_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Groundnut Ref Set  Field WW WS - India-Niger 2008-13.xlsx"]

	# The range has the plots. Tables with the mean of each genotype are below and to the right of it
	# Columns that start with "x" are not used
	s1 <- data.frame(matrix(byrow=TRUE, ncol=4, dimnames=list(NULL, c("sheet", "range", "plot_area", "vars")), c(
		"WS 08-09", "A4:J867", NA, "plot_id,rep,block_id,xrow,xtrt,xgeno,variety,maturity_days,haulm,pod",
		"WW 08-09", "A4:H867", NA, "plot_id,rep,xtrt,xgeno,variety,maturity_days,haulm,pod",
		"WS 09-10", "A4:H975", NA, "plot_id,rep,xrow,xgeno,variety,density,haulm,pod",
		"WW 09-10", "A4:G975", NA, "plot_id,rep,xgeno,variety,density,haulm,pod",
		"WS 10-11", "A4:K243", 4.8, "xsno,plot_id,rep,block_id,xrow,xtrt,xgeno,variety,density,haulm,pod",
		"WW 10-11", "A4:K183", 4.8, "xsno,plot_id,rep,block_id,xrow,xtrt,xgeno,variety,density,haulm,pod",
		"WS 11-12", "A4:I243", 4.8, "plot_id,rep,block_id,xrow,xgeno,variety,density,haulm,pod",
		"WW 11-12", "A4:I183", 4.8, "plot_id,rep,block_id,xrow,xgeno,variety,density,haulm,pod",
		"WS 12-13", "A4:H183", 2.1, "plot_id,rep,xtrt,xgeno,variety,density,haulm,pod",
		"WW 12-13", "A4:H183", 2.1, "plot_id,rep,xgeno,xtrt,variety,density,haulm,pod",
		"WS 13-14", "A4:P183", 1.75, "plot_id,rep,block_id,xrow,xtrt,xgeno,variety,plants,sub_pod,xpods,sub_seed,sub_seeds,xhaulm,xpod,haulm,pod",
		"WW 13-14", "A4:Q183", 1.8, "plot_id,rep,block_id,xrow,xtrt,xgeno,variety,plants,sub_pod,xpods,sub_seed,sub_seeds,xseed,xhaulm,xpod,haulm,pod"
	)))
	s2 <- data.frame(matrix(byrow=TRUE, ncol=4, dimnames=list(NULL, c("sheet", "range", "plot_area", "vars")), c(
		"WS-SC 2008", "A4:I1611", 2, "xgenoid,rep,xtrt,xgeno,variety,flowering_days,maturity_days,haulm,pod",
		"WW-SC 2008", "A4:I1611", 2, "xgenoid,rep,xtrt,xgeno,variety,flowering_days,maturity_days,haulm,pod",
		"WS-SC 2009", "A4:F1533", 2, "rep,xtrt,xgeno,variety,haulm,pod",
		"WW-SC 2009", "A4:F1533", 2, "rep,xtrt,xgeno,variety,haulm,pod",
		"WS-SC-HT-2009", "A4:K1611", 2, "xgenoid,rep,xtrt,xgeno,variety,xhaulm1,xpod1,xhaulm2,xpod2,haulm,pod",
		"WW-SC-HT-2009", "A4:K1611", 2, "xgenoid,rep,xtrt,xgeno,variety,xhaulm1,xpod1,xhaulm2,xpod2,haulm,pod",
		"WS-SC-HT-2010", "A4:H1343", 2, "xgeno,variety,rep,xtrt,xhaulm,xpod,haulm,pod",
		"WW-SC-HT-2010", "A4:H1343", 2, "rep,xgeno,variety,xtrt,xhaulm,xpod,haulm,pod",
		"WS-SC-HT-2012", "A4:K39", 2, "plot_id,rep,xgeno,variety,xtrt,xseed,xhaulm,xpod,seed,haulm,pod",
		# the plots in the first rows are from sheet WS-SC-HT-2012
		"WW-SC-HT-2012", "A10:K45", 2, "plot_id,rep,xgeno,variety,xtrt,xseed,xhaulm,xpod,seed,haulm,pod"
	)))
	s <- rbind(s1, s2)

	d <- lapply(1:nrow(s), \(i) {
		x <- carobiner::read.excel(f, sheet=s$sheet[i], range=s$range[i], col_names=strsplit(s$vars[i], ",")[[1]], na=c("", "NA"))
		x <- x[, !grepl("^x", names(x))]
		x$sheet <- s$sheet[i]
		x$plot_area <- as.numeric(s$plot_area[i])
		x
	})
	d <- do.call(carobiner::bindr, d)
	# plots of check varieties without a name and without data
	d <- d[d$variety != "Check", ]

	### impossible weights and densities
	niger <- grepl("SC", d$sheet)
	hot <- grepl("HT", d$sheet)
	i <- which((d$pod == 0) & (grepl("SC.*2009", d$sheet) | (d$haulm == 0)))
	d$pod[i] <- NA
	d$haulm[which(d$haulm <= 0 | d$haulm > 3000)] <- NA
	i <- which(d$pod < 0 | d$pod > 1200)
	d[i, c("pod", "haulm")] <- NA
	d$density[which(d$density == 0 | d$density > 100)] <- NA

	### location, planting date, and trials
	d$country <- ifelse(niger, "Niger", "India")
	d$adm1 <- ifelse(niger, "Tillaberi", "Telangana")
	d$adm2 <- ifelse(niger, NA, "Medak")
	d$location <- ifelse(niger, "Sadore", "Patancheru")
	d$longitude <- ifelse(niger, 2.281, 78.275)
	d$latitude <- ifelse(niger, 13.237, 17.511)
	d$geo_uncertainty <- ifelse(niger, 2000, 4000)
	d$geo_source <- "LLM memory"
	d$geo_from_source <- FALSE

	d$planting_date <- ifelse(niger, gsub(".*(20[0-9]{2})$", "\\1", d$sheet), paste0("20", substr(d$sheet, 4, 5)))
	# August to December, and February to June for the trials with high temperature (Hamidou et al. 2013)
	i <- niger & (d$planting_date < 2012)
	d$planting_date[i] <- paste0(d$planting_date[i], ifelse(hot[i], "-02", "-08"))
	d$trial_id <- paste(d$location, gsub("^W[WS][ -](SC[ -])?(HT-)?", "", d$sheet), ifelse(hot, "HT", ""))
	d$trial_id <- trimws(d$trial_id)
	d$treatment <- substr(d$sheet, 1, 2)
	d$irrigated <- TRUE
	d$irrigation_fulfillment <- ifelse(d$treatment == "WS", "partial", "full")
	d$record_id <- 1:nrow(d)
	d$rep <- as.integer(d$rep)
	d$block_id <- as.character(d$block_id)
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$crop <- "groundnut"

	### variety names
	d$variety <- trimws(gsub(" *NIGER$", "", d$variety))
	d$variety <- carobiner::replace_values(d$variety,
		c("ICG 13941 (ICGS.44)", "ICG 15379 (ICGV 86325)", "ICG 15380(ICGV88145)", "ICG 15384(ICGV 87354)", "ICG 15386 (ICGV86326)", "ICG 15387 (ICGC91278)", "ICG 15395 (ICGV 87378 )", "ICG 15396 (ICGV 87921)", "ICG 15397 (ICGV 92206)", "ICG 15398 ICGV(92234)", "ICG 15401(ICGV(86011)", "ICG 15403(ICGV 93470)", "ICG 2738(Gangapuri)", "ICG-13943", "ICG-13943 (ICGV 86590)", "ICG-156", "ICG-156 (M-13)", "ICG15390", "ICG15390(ICGV 92267)"),
		c("ICGS 44", "ICGV 86325", "ICGV 88145", "ICGV 87354", "ICGV 86326", "ICGV 91278", "ICGV 87378", "ICGV 87921", "ICGV 92206", "ICGV 92234", "ICGV 86011", "ICGV 93470", "ICG 2738", "ICGV 86590", "ICGV 86590", "M 13", "M 13", "ICGV 92267", "ICGV 92267")
	)
	d$variety <- carobiner::replace_values(d$variety,
		c("CG7", "FLEUR11", "FLEUR 11", "ICGV00350", "ICGV91114", "ICGV SM87003", "ICGVSM 87003", "ICGVSM87003", "ICGV-SM99504", "ICGV-SM99507", "ICGS-11", "ICGS-14", "ICR48", "JL-24", "JL24", "TMV2", "TMV micro nutrient", "TMV2 Micronutrients"),
		c("CG 7", "Fleur 11", "Fleur 11", "ICGV 00350", "ICGV 91114", "ICGV-SM 87003", "ICGV-SM 87003", "ICGV-SM 87003", "ICGV-SM 99504", "ICGV-SM 99507", "ICGS 11", "ICGS 14", "ICR 48", "JL 24", "JL 24", "TMV 2", "TMV micronutrient", "TMV micronutrient")
	)

	### yield; from g/m2 to kg/ha
	d$yield <- d$pod * 10
	d$yield_part <- "pod"
	# "DW" in the names of the columns with pod and haulm weight
	dry <- grepl("13-14", d$sheet)
	d$yield_moisture <- ifelse(dry, 0, NA)
	d$yield_isfresh <- ifelse(dry, FALSE, ifelse(i, TRUE, NA))
	d$dmy_residue <- ifelse(dry, d$haulm * 10, NA)
	d$fwy_residue <- ifelse(dry, NA, d$haulm * 10)
	d$plant_density <- ifelse(dry, d$plants / d$plot_area, d$density) * 10000
	# from a subsample of the pods, or from the seed weight of the plot
	d$shelling_percentage <- 100 * ifelse(dry, d$sub_seed / d$sub_pod, d$seed / d$pod)
	# seed weight equal to pod weight
	d$shelling_percentage[which(d$shelling_percentage > 95)] <- NA
	d$seed_weight <- 1000 * d$sub_seed / d$sub_seeds

	d <- d[, !(names(d) %in% c("sheet", "pod", "haulm", "density", "plants", "sub_pod", "sub_seed", "sub_seeds", "seed"))]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
