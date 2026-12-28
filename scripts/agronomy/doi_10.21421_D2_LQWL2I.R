# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data on biological control and plant growth promotion traits of Streptomyces species under greenhouse and field conditions in Chickpea

This dataset shows the seven most promising isolates of Streptomyces (BCA-546,BCA-659,BCA-667, BCA-689, BCA-698, CAI-133, and CAI-8) were evaluated for their physiological, plant growth-promoting traits and antagonistic activity under in vitro and in planta conditions and also performed their plant growth promoting activity under green house conditions. At 45 days after sowing, observations including the root length, root volume, leaf area, leaf weight, root weight, shoot weight and nodule weight were recorded, whereas at final harvest, the shoot weight, root weight, pod numbers and pod weight were recorded. The experiments were laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m × 3 ridges (rows) in 2012 Rabi season, nodule number, leaf area, leaf weight, pod number, shoot weight and root weight were recorded at 60 days. At final harvest, parameters including seed weight, seed number, stover yield, grain yield and total dry matter were recorded. soil samples were collected from the top 15 cm of the soil profile at the harvest stage and analysed for total nitrogen, available phosphorous and organic carbon %. Data sets were analysed and published. Publication details can be found below in publication section        Experiment location on Google Map
"

issues <- "
	Plot size is \"4 m x 3 ridges\" (area in m2 not stated).
	The field is BP-13 in this dataset, but BP-11 for the same control plots in doi:10.21421/D2/VR7CIY.
	Control plots: the grain yields are 1700, 1660 and 1662 kg/ha (replicates 1, 2, 3), but 1707, 1700 and 1662 in doi:10.21421/D2/VR7CIY. The stover yields of replicates 1 and 2 are 100 kg/ha lower and higher. These are the same plots: by replicate, the numbers of nodules (9, 15, 13) and pods (38, 46, 44) are the same, and other values differ in one digit (e.g. leaf area 725, 705 and 655 in replicate 1). Thus one of the yields is a data error in the source, not another measurement. It is not known which yields are right.
"

notes <- "
	Station field chickpea trial of seven Streptomyces seed inoculants (BCA-546, BCA-659, BCA-667, BCA-689, BCA-698, CAI-133, CAI-8) plus an uninoculated control at ICRISAT Patancheru (field BP-13), 2012 rabi season, RCBD with 3 replicates.
	Field agronomic file: grain, stover, and total dry matter are in t/ha (x1000 -> kg/ha). Grain + stover = dry matter on every row -> dry basis (yield_moisture = 0).
	Field 60 DAS nodule counts and field rhizosphere soil measurements (60 and 100 DAS, 0-15 cm, 2 replicates) are stored in the long table linked via record_id.
	Coordinates, elevation, variety (ICCV 2), soil texture (0-15 cm), Olsen P method, and irrigation are from the associated paper (doi:10.1007/s40003-017-0278-2).

	Missing: N_fertilizer, P_fertilizer, K_fertilizer, harvest_date.

	Not processed: Biological control and plant growth-promotion traits of glasshouse.xlsx: glasshouse/pot trial data (not field agronomic observations).
	Not processed: Antagonistic potential of the seven actinomycetes.xlsx: in vitro dual-culture ratings.
	Not processed: Effect of temperature of seven actinomycetes.xlsx: in vitro temperature/pH/salinity/fungicide/metabolite assays.
	Not processed: Metadata docx files: unit notes used above.
	Not processed: Field agronomic sheet: Leaf area (cm2/plant), Pod number (per plant), Seed number (per plant), Seed weight (g/plant), Leaf weight (g/plant), Shoot weight (g/plant), Root weight (g/plant), Pod weight (g/plant) — per-plant measurements without plant density cannot be converted to per-hectare values.
	duplicate_of: the 3 control plots are also in doi:10.21421/D2/VR7CIY.
"

	uri <- "doi:10.21421/D2/LQWL2I"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "ICRISAT",
		publication = "doi:10.1007/s40003-017-0278-2",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;nodule_plant",
		related_to = "overlaps:doi_10.21421_D2_VR7CIY",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 1
	)

	f <- ff[basename(ff) == "Effect of the seven actinomycetes on agronomic.xlsx"]
	f2 <- ff[basename(ff) == "Effect of the seven actinomycetes on the rhizosphere.xlsx"]
	r <- carobiner::read.excel(f, na="NA")
	r2 <- carobiner::read.excel(f2, na="NA")
	trt <- trimws(as.character(r$Treatment))

	# Field data
	d <- data.frame(
		trial_id = "Patancheru_2012",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		site = "ICRISAT field BP-13",
		latitude = 17.50,
		longitude = 78.26667,
		elevation = 549,
		geo_from_source = TRUE, # from paper
		geo_uncertainty = 1500,
		variety = "ICCV 2",
		crop = "chickpea",
		treatment = trt,
		seed_treatment = trt,
		inoculant = ifelse(trt == "Control", NA_character_, trt),
		inoculated = trt != "Control",
		rep = as.integer(r[["Replication number"]]),
		planting_date = "2012",
		season = "rabi",
		yield = as.numeric(r[["Grain weight"]]) * 1000,
		dmy_residue = as.numeric(r[["Stover weight"]]) * 1000,
		dmy_total = as.numeric(r[["Dry matter"]]) * 1000,
		yield_part = "seed",
		yield_moisture = 0,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		# site soil (0-15 cm) from the paper
		soil_clay = 53,
		soil_silt = 21,
		soil_sand = 25
	)

	d$record_id <- seq_len(nrow(d))
	dkey <- paste(d$seed_treatment, d$rep, sep="|")

	# Field 60 DAS nodule count in long
	l1 <- data.frame(
		record_id = d$record_id[match(paste(trt, as.integer(r[["Replication number"]]), sep="|"), dkey)],
		DAP = 60L,
		nodule_plant = as.numeric(r[["Nodule no plant"]])
	)
	# Field rhizosphere soil (60 and 100 DAS, 0-15 cm) in long
	lsoil <- data.frame(
		record_id = d$record_id[match(paste(trimws(as.character(r2$Treatment)), as.integer(r2[["Replication number"]]), sep="|"), dkey)],
		DAP = as.integer(r2$Days),
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = as.numeric(r2[["Organic Carbon"]]),
		soil_N_total = as.numeric(r2$Nitrogen),
		soil_P = as.numeric(r2$Phosphorus)
	)

	dlong <- merge(l1, lsoil, by = c("record_id", "DAP"), all = TRUE)
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	soilmeta <- data.frame(variable = "soil_P", method = "Olsen")

	# the control plots have nearly the same grain and stover yields as in VR7CIY (differences of 0 to 100 kg/ha), see issues
	d$duplicate_of <- ifelse(d$treatment == "Control", "doi_10.21421_D2_VR7CIY", NA)
	# keep these records when compiling, because the experiment has no other control plots
	d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}
