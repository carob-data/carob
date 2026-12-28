# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# none


carob_script <- function(path) {

"
Screening of rice Genebank germplasm for yield and selection of new drought tolerance donors.

N/A
"

issues <- "
	The paper (doi:10.1016/j.fcr.2013.03.016) could not be read; the drought management of 2006DS upland is unknown.
	2006DS lowland control: 421 of the 960 entries have zero yield; most of these did not flower.
	Treatment r in 2008DS is assumed to be reproductive-stage drought; it is not defined in the data.
"

notes <- "
	Entry means of five screening trials of genebank rice at IRRI, dry seasons 2006 to 2009.
	2006DS lowland: the biomass column has the numbers 1 to 74 in order; it is not used.
	2006DS upland: biomass of 0 without a yield, and negative biomass and harvest index, are set to NA.
	Zero yields are kept as crop failure, as other entries were harvested in the same trial.
	The 2006DS lowland control has no replicates; the other means are of replicated plots.
	Has no trials in common with doi:10.7910/DVN/VGMYUA (2014 to 2021), but shares some accessions.
	Missing: planting and harvest dates, fertilizer, design, number of replicates and IRGC numbers.
	NOT PROCESSED: standard errors, and the table with yield frequencies of 2009DS.
"

	uri <- "doi:10.7910/DVN/29135"
	group <- "varieties_other"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = "doi:10.1016/j.fcr.2013.03.016",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;dmy_total;harvest_index;flowering_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "GBank_Data.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="06DS_Lc", skip=1, na=c("", "no data"))
	r2 <- carobiner::read.excel(f, sheet="06DS_U", skip=6, na=c("", "no data"))
	# two blocks (control and stress) side by side in 07_DSU and 09DS
	r3 <- carobiner::read.excel(f, sheet="07_DSU", skip=3, col_names=FALSE, na=c("", "no data"))
	r4 <- carobiner::read.excel(f, sheet="08DS", skip=1, na=c("", "no data"))
	r5 <- carobiner::read.excel(f, sheet="09DS", skip=3, col_names=FALSE, na=c("", "no data"))

	d1 <- data.frame(
		trial_id = "2006DS_lowland",
		treatment = "control",
		variety_code = as.character(r1[["Ent#"]]),
		variety = trimws(r1$Name),
		flowering_days = as.numeric(r1$DTF),
		plant_height = as.numeric(r1[["Pl Ht"]]),
		yield = as.numeric(r1$GY14),
		dmy_total = as.numeric(r1$TDMY),
		harvest_index = as.numeric(r1[["HI %"]])
	)
	d2 <- data.frame(
		trial_id = "2006DS_upland",
		treatment = "upland",
		variety_code = as.character(r2[["Ent#"]]),
		variety = trimws(r2[["Entry Name"]]),
		flowering_days = as.numeric(r2$DTF),
		plant_height = as.numeric(r2$Ht),
		yield = as.numeric(r2$GY14),
		dmy_total = as.numeric(r2$TDMY),
		harvest_index = as.numeric(r2$HI)
	)
	d3 <- data.frame(
		trial_id = "2007DS_upland",
		treatment = c(r3[[3]], r3[[16]]),
		variety_code = as.character(c(r3[[1]], r3[[14]])),
		variety = trimws(c(r3[[2]], r3[[15]])),
		flowering_days = as.numeric(c(r3[[4]], r3[[17]])),
		yield = as.numeric(c(r3[[5]], r3[[18]])),
		dmy_total = as.numeric(c(r3[[6]], r3[[19]])),
		harvest_index = as.numeric(c(r3[[7]], r3[[20]]))
	)
	d4 <- data.frame(
		trial_id = "2008DS",
		treatment = ifelse(r4$trt == "c", "control", "stress"),
		variety_code = as.character(r4[["Ent#"]]),
		variety = trimws(r4$Designation),
		flowering_days = as.numeric(r4$DTF),
		plant_height = as.numeric(r4$Ht),
		yield = as.numeric(r4[["GY 14"]]),
		dmy_total = as.numeric(r4$TDMY),
		harvest_index = as.numeric(r4$HI)
	)
	d5 <- data.frame(
		trial_id = "2009DS",
		treatment = rep(c("control", "stress"), each=nrow(r5)),
		variety_code = as.character(c(r5[[1]], r5[[1]])),
		variety = trimws(c(r5[[2]], r5[[2]])),
		plant_height = as.numeric(c(r5[[3]], r5[[13]])),
		flowering_days = as.numeric(c(r5[[4]], r5[[14]])),
		dmy_total = as.numeric(c(r5[[5]], r5[[15]])),
		yield = as.numeric(c(r5[[6]], r5[[16]]))
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5)
	d <- d[!is.na(d$variety_code), ]

	# TDMY of 2006DS lowland is a running number (1 to 74), not a biomass
	d$dmy_total[d$trial_id == "2006DS_lowland"] <- NA
	# 2006DS upland: 0 where nothing was harvested; negative means are not possible
	d$dmy_total[which(d$dmy_total <= 0 & (d$trial_id == "2006DS_upland"))] <- NA
	d$harvest_index[which(d$harvest_index < 0)] <- NA

	d$planting_date <- substr(d$trial_id, 1, 4)
	d$stress <- ifelse(d$treatment == "stress", "drought", ifelse(d$treatment == "control", "none", NA))
	d$flooded <- ifelse(grepl("upland", d$trial_id), FALSE, ifelse(grepl("lowland", d$trial_id), TRUE, NA))
	d$trial_id <- paste0(d$trial_id, "_", d$treatment)

	d$season <- "dry"
	d$irrigated <- TRUE
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$adm2 <- "Los Baños"
	d$location <- "IRRI, Los Banos"
	d$latitude <- 14.1675
	d$longitude <- 121.2536
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
