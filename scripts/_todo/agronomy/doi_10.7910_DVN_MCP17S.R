# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# root_dw: root dry weight per 4-cm soil core by soil depth layer in long table (g/core)
# root_deep: root dry weight at 15-30 cm as percentage of 0-30 cm (%)
# biomass: 2018DS biomass column (kg/ha; inconsistent with GY14/HI as total or straw)
# NP_treatment: 2018DS nutrient treatment code (+N+P, +N+0P, 0N+0P)
# maturity_group: 2012DS drought maturity group (early, med, late)


carob_script <- function(path) {

"
Aus rice root architecture variation contributing to grain yield under drought suggests a key role of nodal root diameter class

The aus rice variety group originated in stress‐prone regions and is a promising source for the development of new stress‐tolerant rice cultivars. In this study, an aus panel (~220 genotypes) was evaluated in field trials under well‐watered and drought conditions and in the greenhouse (basket, herbicide and lysimeter studies) to investigate relationships between grain yield and root architecture, and to identify component root traits behind the composite trait of deep root growth. In the field trials, high and stable grain yield was positively related to high and stable deep root growth (r = 0.16), which may indicate response to within‐season soil moisture fluctuations (i.e., plasticity). When dissecting component traits related to deep root growth (including angle, elongation and branching), the number of nodal roots classified as 'large‐diameter' was positively related to deep root growth (r = 0.24), and showed the highest number of colocated genome‐wide association study (GWAS) peaks with grain yield under drought. The role of large‐diameter nodal roots in deep root growth may be related to their branching potential. Two candidate loci that colocated for yield and root traits were identified that showed distinct haplotype distributions between contrasting yield/stability groups and could be good candidates to contribute to rice improvement.
"

	issues <- "
	Fertilizer wording in paper is ambiguous (product vs elemental for AS/SSP); 15w is \"WW0N+P\" in paper vs \"0P+0N\" in descriptors (descriptors used; non-zero NPK left NA).
	2018DS \"Biomass\" is inconsistent with GY14/HI as either total or straw biomass; kept as biomass.
	Some genotype means are negative (yield to -700, straw to -3800 kg/ha, likely model BLUEs/BLUPs); kept as recorded.
"

	notes <- "
	Aus rice panel (~220 genotypes) field trials at IRRI (2010DS-2018DS genotype means; 2019WS plot-level; Liao et al. 2022, doi:10.1111/pce.14272).
	Yield and straw g/m2 x 10 -> kg/ha (14% MC); management from paper (17-d transplanting, 25 x 20 cm, 3 m plots); root DW layers in long.
	Genotype spelling variants across sheets kept as recorded (GS_accno -> variety_code, GS_varname -> variety_alt); georeferenced to IRRI (geo_from_source = FALSE).
	Missing: Exact planting/harvest dates (only season year given) and 2019WS plot rep not reported.
	Not processed: RGR (2011-2012, unclear treatment), Plas RDW, GY/straw reductions, 2019WS root sampling sheets, greenhouse studies (BG02, BG11, Aberdeen), Table S1.
"

	uri <- "doi:10.7910/DVN/MCP17S"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI; HUNAU; UABERDEEN",
		publication = "doi:10.1111/pce.14272",
		project = NA,
		design = "alpha lattice (2019: RCBD); 3 replications",
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;dmy_residue;flowering_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "aus compilation for Dataverse.xlsx"]

	ids <- function(r, name) {
		data.frame(
			variety = trimws(r[[name]]),
			variety_alt = trimws(r$GS_varname),
			variety_code = ifelse(r$GS_accno == "na", NA, r$GS_accno)
		)
	}

	r1 <- carobiner::read.excel(f1, sheet="2010DS")
	d1s <- data.frame(ids(r1, "Name"), trial_id="2010DS_RS", stress="drought",
		yield = r1[["Grain Yield Stress"]] * 10,
		dmy_residue = r1[["Straw mass stress"]] * 10,
		flowering_days = r1[["DTF stress"]],
		canopy_temperature = r1[["2010 IR ave"]])
	d1c <- data.frame(ids(r1, "Name"), trial_id="2010DS_WW", stress="none",
		yield = r1[["Grain Yield Control"]] * 10,
		dmy_residue = r1[["Straw mass control"]] * 10,
		flowering_days = r1[["DTF control"]])

	r2 <- carobiner::read.excel(f1, sheet="2011DS")
	d2s <- data.frame(ids(r2, "Genotype"), trial_id="2011DS_RS", stress="drought",
		yield = r2[["Grain Yield Stress"]] * 10,
		dmy_residue = r2[["Straw mass stress"]] * 10,
		flowering_days = r2[["DTF stress"]],
		canopy_temperature = r2[["2011 IR ave"]],
		root_dw_0_30 = r2[["Root DW 0-30 stress"]],
		root_dw_0_15 = r2[["Root DW A stress"]],
		root_deep = r2[["% Deep Root 15-30 stress"]])
	d2c <- data.frame(ids(r2, "Genotype"), trial_id="2011DS_WW", stress="none",
		yield = r2[["Grain Yield Control"]] * 10,
		dmy_residue = r2[["Straw mass control"]] * 10,
		flowering_days = r2[["DTF control"]])

	r3 <- carobiner::read.excel(f1, sheet="2012DS_all")
	d3c <- data.frame(ids(r3, "Genotype"), trial_id="2012DS_WW", stress="none",
		yield = r3[["Grain Yield Control"]] * 10,
		flowering_days = r3[["DTF control"]],
		root_dw_0_15 = r3[["RDW A control"]],
		root_dw_15_30 = r3[["RDW B control"]],
		root_deep = r3[["% Deep Root 15-30 control"]])

	get2012s <- function(sheet, grp, name) {
		r <- carobiner::read.excel(f1, sheet=sheet)
		data.frame(ids(r, name), trial_id=paste0("2012DS_RS_", grp), stress="drought", maturity_group=grp,
			yield = r[["Grain Yield Stress"]] * 10,
			dmy_residue = r[["Straw mass stress"]] * 10,
			flowering_days = r$DTF,
			canopy_temperature = r[["IR ave"]],
			root_dw_0_15 = r[["Root DW 0-15 cm"]],
			root_dw_15_30 = r[["Root DW 15-30 cm"]],
			root_deep = r[[grep("deep roots", names(r), ignore.case=TRUE)]])
	}
	d3e <- get2012s("2012DS stress early", "early", "Genotype")
	d3m <- get2012s("2012DS stress med", "med", "Genotype")
	d3l <- get2012s("2012DS stress late", "late", "Name")

	r4 <- carobiner::read.excel(f1, sheet="2018DS", na=c("", "NA"))
	d4 <- data.frame(
		variety = trimws(r4$Genotype),
		trial_id = r4$Expt,
		stress = ifelse(grepl("rs", r4$Expt), "drought", "none"),
		biomass = r4$Biomass * 10,
		flowering_days = r4$DTF,
		yield = r4[["GY 14"]] * 10,
		harvest_index = r4$HI * 100
	)
	np <- c("13rs-18DS"="+N+P", "13w-18DS"="+N+P", "14w-18DS"="+N+0P", "15w-18DS"="0N+0P")
	d4$NP_treatment <- np[d4$trial_id]

	f5 <- ff[basename(ff) == "19WS-Expt.3-data summary.xlsx"]
	r5 <- carobiner::read.excel(f5, sheet="harvest", skip=1)
	d5 <- data.frame(
		trial_id = paste0("2019WS_", r5$Expt),
		stress = ifelse(r5$Expt == "3rs", "drought", "none"),
		variety = trimws(r5$Genotype),
		plot_id = as.character(r5$Plot),
		yield = r5[["grain yield (g/m2)"]] * 10,
		dmy_residue = r5[["Biomass(g/m2)"]] * 10,
		harvest_index = r5$HI * 100
	)

	d <- carobiner::bindr(d1s, d1c, d2s, d2c, d3c, d3e, d3m, d3l, d4, d5)
	d$record_id <- seq_len(nrow(d))

	dlong <- data.frame(
		record_id = rep(d$record_id, 3),
		depth_top = rep(c(0, 15, 0), each = nrow(d)),
		depth_bottom = rep(c(15, 30, 30), each = nrow(d)),
		root_dw = c(d$root_dw_0_15, d$root_dw_15_30, d$root_dw_0_30)
	)
	dlong <- dlong[!is.na(dlong$root_dw), ]
	d$root_dw_0_15 <- d$root_dw_15_30 <- d$root_dw_0_30 <- NULL

	d$season <- ifelse(grepl("WS", d$trial_id), "wet", "dry")
	d$planting_date <- ifelse(grepl("18DS", d$trial_id), "2018", substr(d$trial_id, 1, 4))
	d$treatment <- d$trial_id
	d$N_fertilizer <- ifelse(d$NP_treatment %in% "0N+0P", 0, NA)
	d$P_fertilizer <- ifelse(d$NP_treatment %in% c("0N+0P", "+N+0P"), 0, NA)
	d$K_fertilizer <- ifelse(d$NP_treatment %in% "0N+0P", 0, NA)

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$flooded <- d$stress == "none"
	d$planting_method <- "transplanting"
	d$transplanting_days <- 17
	d$row_spacing <- 25
	d$plant_spacing <- 20
	d$plot_length <- 3

	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	d$latitude <- 14.1675
	d$longitude <- 121.2536
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"

	carobiner::write_files(path, meta, d, long = dlong, issues=issues, notes=notes)
}
