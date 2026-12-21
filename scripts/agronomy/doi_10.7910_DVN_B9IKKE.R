# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# photosynthesis: leaf photosynthesis at flowering (umol/m2/s)
# gs: stomatal conductance at flowering (mol/m2/s)
# mobilization_eff: stem carbohydrate mobilization efficiency (%)
# stem_reserve_mob: stem reserve mobilization (%)
# stem_sugar: stem soluble sugar concentration (mg/g)
# stem_starch: stem starch concentration (mg/g)
# stem_length: stem length (cm)
# ssw: specific stem weight (g/cm)

carob_script <- function(path) {

"
Replication Data for: Disentangling the Roles of Plant Water Status and Stem Carbohydrate Remobilization on Rice Harvest Index Under Drought

Harvest index is an important component of grain yield and is typically reduced by reproductive stage drought stress in rice. Multiple drought response mechanisms can affect harvest index including plant water status and the degree of stem carbohydrate mobilization during grain filling. In this study, we aimed to dissect the contributions of plant water status and stem carbohydrate mobilization to harvest index. Pairs of genotypes selected for contrasting harvest index but similar biomass and days to flowering were characterized at ICAR-RCER, Patna, India and at IRRI, Philippines. Multiple traits were related with harvest index across experiments, including mobilization efficiency at both sites as indicated by groupings in principal component analysis, and plant water status as indicated by direct correlations. Biomass-related traits were positively correlated with harvest index at IRRI but biomass was negatively correlated with harvest index at ICER-RCER, Patna. We observed that some pairs of genotypes showed differences in harvest index across environments, whereas other showed differences in harvest index only under drought. Of all time points measured when all genotypes were considered together, the stem carbohydrate levels at maturity were most consistently (negatively) correlated with harvest index under drought, but not under well-watered conditions. However, in the pairs of genotypes grouped as those whose differences in harvest index were stable across environments, improved plant water status resulted in a greater ability to both accumulate and remobilize stored carbohydrate, i.e. starch. By distinguishing between genotypes whose harvest index was improved across conditions as opposed to specifically under drought, we can attribute the mechanisms behind the stable high-harvest index genotypes to be more related to stem carbohydrate remobilization than to plant water status. The stable high-harvest index lines in this study (Aus 257 and Wanni Dahanala) may confer mechanisms to improve harvest index that are independent of drought response and therefore may be useful for breeding improved rice varieties.
"

issues <- "
	Patna yield moisture is not stated; IRRI yield is at 14% moisture.
	IRRI 2019DS Plot column holds genotype names, so plot_id, rep, photosynthesis, and gs could not be linked.
	IRRI has fewer than 56 plots in several season x treatment blocks; 9 plots lack grain yield (kept for other traits).
	Stem sugar/starch units (mg/g), stem DW10 (g per 10 stems), and DTF (days after sowing) are inferred.
	Patna gs ME.csv mobilization efficiency disagrees with Patna both trts all traits.xlsx on some plots; xlsx used.
"

notes <- "
	Coordinates, fertilizer rates, spacing, and planting method taken from publication doi:10.1186/s12284-023-00631-6.
	IRRI genotype and rep linked from IRRI PSN gs ME.csv and sol sugar starch stages.csv; photosynthesis/gs merged for 2018WS-2019DS.
	IRRI GY14 and straw biomass (g/m2) x10 to kg/ha; HI fraction x100 to %; stem DW10 / 10 to g/stem.
	Patna GY, straw, and biological yield (g/m2) x10 to kg/ha; tillers/m2 x10000 to stem_density.
	Repeated stage/DAP traits (plant_height, dw_stems, stem_sugar, stem_starch, stem_length, ssw) stored in long.
	MISSING: exact planting and harvest dates, irrigation amounts, and drought imposition dates.
	NOT PROCESSED
	Patna gs ME.csv: subset of Patna both trts all traits.xlsx with identical photosynthesis/gs.
	IRRI PSN gs ME.csv / sol sugar starch stages.csv: HI class/pair/selection flags and same-date photosynthesis/gs.
"

	uri <- "doi:10.7910/DVN/B9IKKE"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI; CISH; RCER",
		publication = "doi:10.1186/s12284-023-00631-6",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;harvest_index",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-11-30",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 2
	)

	f1 <- ff[basename(ff) == "IRRI both trts all traits.xlsx"]
	f2 <- ff[basename(ff) == "Patna both trts all traits.xlsx"]
	f3 <- ff[basename(ff) == "IRRI PSN gs ME.csv"]
	f4 <- ff[basename(ff) == "sol sugar starch stages.csv"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)

	# Standardize treatment labels across IRRI and Patna files
	trt <- function(x) ifelse(x %in% c("drought", "S", "RS"), "drought", "WW")

	## IRRI
	season <- paste0(ifelse(nchar(r1$Expt) == 4, "20", ""), r1$Expt)
	d1 <- data.frame(
		location = "IRRI, Los Banos",
		country = "Philippines",
		adm1 = "Laguna",
		year_season = season,
		treatment = trt(r1$Trt),
		plot = r1$Plot,
		harvest_index = r1$HI * 100,
		plant_height_flowering = r1[["Plant ht - flowering"]],
		plant_height = r1[["Plant ht - harvest"]],
		stem_dw_flowering = r1[["stem DW10 - flowering"]] / 10,
		stem_dw_maturity = r1[["stem DW10 - maturity"]] / 10,
		mobilization_eff = r1$ME,
		stem_sugar_flowering = r1[["stem sol sugar - 90DAS flowering"]],
		stem_sugar_maturity = r1[["stem sol sugar -111DAS"]],
		stem_starch_flowering = r1[["stem starch - 90DAS flowering"]],
		stem_starch_maturity = r1[["stem starch -111DAS"]],
		flowering_days = r1$DTF,
		dmy_residue = r1[["Straw biomass"]] * 10,
		yield = r1$GY14 * 10,
		yield_moisture = 14
	)

	# 2019DS: "Plot" holds the genotype; plot number and rep unknown
	i <- d1$year_season == "2019DS"
	g19 <- ifelse(i, d1$plot, NA)
	d1$plot[i] <- NA
	d1$plot <- as.integer(d1$plot)

	k <- rbind(
		r3[, c("Season", "Plot", "Genotype", "Rep", "Trt")],
		r4[, c("Season", "Plot", "Genotype", "Rep", "Trt")]
	)
	k$Trt <- trt(k$Trt)
	k <- unique(k)
	colnames(k) <- c("year_season", "plot", "variety", "rep", "treatment")
	k <- k[k$year_season != "2019DS", ]
	d1$variety_tmp <- g19
	d1 <- merge(d1, k, by=c("year_season", "plot", "treatment"), all.x=TRUE)
	d1$variety[!is.na(d1$variety_tmp)] <- d1$variety_tmp[!is.na(d1$variety_tmp)]
	d1$variety_tmp <- NULL

	ps <- data.frame(
		year_season = r3$Season,
		plot = r3$Plot,
		treatment = trt(r3$Trt),
		photosynthesis = r3[["Photosynthesis...flowering"]],
		gs = r3[["stomatal.conductance...flowering"]]
	)
	d1 <- merge(d1, ps, by=c("year_season", "plot", "treatment"), all.x=TRUE)

	## Patna
	d2 <- data.frame(
		location = "ICAR-RCER, Patna",
		country = "India",
		adm1 = "Bihar",
		year_season = paste0("20", r2$Expt),
		treatment = trt(r2$Trt),
		plot = as.integer(r2$Plot),
		rep = as.integer(r2$Rep),
		variety = r2$Genotype,
		harvest_index = r2$HI,
		photosynthesis = r2$Photosynthesis,
		gs = r2[["stomatal conductance"]],
		flowering_days = r2$DTF,
		stem_density = r2[["No of Tiller/m2"]] * 10000,
		yield = r2[["GY g/m2"]] * 10,
		dmy_residue = r2[["Straw biomass g/m2"]] * 10,
		dmy_total = r2[["Biological yield g/m2"]] * 10,
		plant_height = r2[["Plant ht"]],
		stem_dw_anthesis = r2[["stem dry wt anthesis"]],
		stem_dw_maturity = r2[["stem dry wt maturity"]],
		stem_length_anthesis = r2[["stem length anthesis"]],
		stem_length_maturity = r2[["stem length maturity"]],
		ssw_anthesis = r2[["SSW anthesis"]],
		ssw_maturity = r2[["SSW maturity"]],
		stem_reserve_mob = r2$SRM,
		mobilization_eff = r2$ME
	)

	d <- carobiner::bindr(d1, d2)
	d$variety[d$variety == "WANNI DAHANALA"] <- "Wanni Dahanala"
	d$variety[d$variety == "E Zi 124"] <- "E ZI 124"
	d$stress <- ifelse(d$treatment == "drought", "drought", "none")
	d$treatment <- ifelse(d$treatment == "drought", "drought-reproductive stage", "well-watered")
	d$season <- ifelse(grepl("WS", d$year_season), "wet", "dry")
	d$planting_date <- substr(d$year_season, 1, 4)
	d$trial_id <- paste(d$location, d$year_season, d$treatment, sep="_")
	d$year_season <- NULL
	d$plot_id <- as.character(d$plot)
	d$plot <- NULL
	d$record_id <- seq_len(nrow(d))

	# Repeated stage/DAP traits in long format
	dlong <- data.frame(
		record_id = rep(d[["record_id"]], 5),
		growth_stage = rep(c("flowering", "maturity", "anthesis", "flowering", "maturity"), each = nrow(d)),
		DAP = rep(c(NA_integer_, NA_integer_, NA_integer_, 90L, 111L), each = nrow(d)),
		plant_height = c(d[["plant_height_flowering"]], d[["plant_height"]], rep(NA_real_, 3 * nrow(d))),
		dw_stems = c(d[["stem_dw_flowering"]], d[["stem_dw_maturity"]], d[["stem_dw_anthesis"]], rep(NA_real_, 2 * nrow(d))),
		stem_sugar = c(rep(NA_real_, 3 * nrow(d)), d[["stem_sugar_flowering"]], d[["stem_sugar_maturity"]]),
		stem_starch = c(rep(NA_real_, 3 * nrow(d)), d[["stem_starch_flowering"]], d[["stem_starch_maturity"]]),
		stem_length = c(rep(NA_real_, nrow(d)), d[["stem_length_maturity"]], d[["stem_length_anthesis"]], rep(NA_real_, 2 * nrow(d))),
		ssw = c(rep(NA_real_, nrow(d)), d[["ssw_maturity"]], d[["ssw_anthesis"]], rep(NA_real_, 2 * nrow(d)))
	)
	val_cols <- c("plant_height", "dw_stems", "stem_sugar", "stem_starch", "stem_length", "ssw")
	dlong <- dlong[rowSums(!is.na(dlong[, val_cols])) > 0, ]

	keep_cols <- names(d)[!grepl("plant_height|stem_dw|stem_length|stem_sugar|stem_starch|ssw_", names(d))]
	d <- d[, keep_cols]
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	# Fertilizer rates from doi:10.1186/s12284-023-00631-6 (Patna: 120-60-40 kg/ha N-P2O5-K2O; IRRI: 100-14-14 kg/ha N-P-K)
	d$N_fertilizer <- ifelse(d$location == "ICAR-RCER, Patna", 120, 100)
	d$P_fertilizer <- ifelse(d$location == "ICAR-RCER, Patna", 60 / 2.29, 14)
	d$K_fertilizer <- ifelse(d$location == "ICAR-RCER, Patna", 40 / 1.2051, 14)
	d$plant_spacing <- (15 + 20) / 2
	d$row_spacing <- (20 + 25) / 2
	d$N_splits <- ifelse(d$location == "ICAR-RCER, Patna", 3L, 2L)
	d$planting_method <- "transplanting"
	d$flooded <- TRUE
	d$longitude <- ifelse(d$country == "Philippines", 121.25000, 85.25)
	d$latitude <- ifelse(d$country == "Philippines", 14.16667, 25.50)
	d$geo_from_source <- TRUE # from publication

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
