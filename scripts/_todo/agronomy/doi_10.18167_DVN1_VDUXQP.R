# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sample_matrix: compartment that was sampled ("soil" or "mulch")
# fauna_phylum: macroinvertebrate phylum
# fauna_class: macroinvertebrate class
# fauna_order: macroinvertebrate order
# fauna_family: macroinvertebrate family
# fauna_genus: macroinvertebrate genus
# fauna_species: macroinvertebrate species
# fauna_common: macroinvertebrate common name
# fauna_trophic_group: macroinvertebrate trophic group
# fauna_density: macroinvertebrate density (individuals/m2)

## NEW VALUES
# OM_type: pig slurry

carob_script <- function(path) {

"
Replication Data for: Does fertilization type drive soil and mulch macroinvertebrate communities in a sugarcane agroecosystem? Evidences from a 10-year field trial

Macroinvertebrates play a central role in processes supporting soil fertility. In the framework of the ecological intensification of agriculture, the choice of management practices should be guided by their ability to support these beneficial organisms supplying ecosystem services. This study aims at investigating the specific effect of partial substitution of synthetic fertilizers by locally produced organic fertilizers at a similar level of major nutrient inputs on macroinvertebrate’s abundance and diversity in sugarcane agroecosystems, on a Nitisol. Invertebrates visible to the naked eye were sampled in 2013, 2016, 2019 and 2023 using the standardized TSBF method on a long term experimental field trial in Réunion island. The individuals were identified and soil samples were analyzed for physico-chemical properties. Despite the low response of macroinvertebrates to the fertilizer type, total macroinvertebrate abundance increased over time, especially isopods and earthworms. The input of organic carbon via the return of litter to the soil surface and the root turnover after each harvest enables soil macroinvertebrates to be more abundant even after the replanting tillage. Mulching and root turnover are therefore important levers to consider for promoting macroinvertebrates in sugarcane agroecosystems.
"

issues <- "
	The publication states that every plot received on average 50, 150 and 215 kg/ha/yr
	of N, P and K (in that order), without saying whether these are elemental or oxide
	rates, and without the split between organic and synthetic fertilizer per treatment;
	50 kg N/ha/yr is low for the stated 120-140 t/ha yield target, so N and P may have
	been transposed. N/P/K rates are therefore not set.
	Sample SF116 has two Scolopendridae rows for the same soil monolith (32 and 384
	individuals/m2); both are kept.
	Sample PL116 (soil, Scolopendromorpha) has 4 individuals per 625 cm2 but 16
	individuals/m2 instead of 64; the density as reported is kept.
"

notes <- "
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer,
	Missing: K_fertilizer, harvest_date.
	Long-term sugarcane fertilization trial of the SOERE PRO network at La Mare
	(Sainte-Marie, Réunion); RCBD with 5 fertilization treatments x 5 blocks.
	d = one record per plot and macrofauna campaign (soil chemistry); long = TSBF
	macroinvertebrate densities of the soil (0-30 cm) and of the mulch layer.
	Design, coordinates, variety, plot size and planting from the publication. The
	publication reports plots of 294 m2 (28 x 10.5 m), which includes the 1.5 m between
	plots; the design figure gives 28 x 9 m for the 6 cane rows.
	soil_pH_KCl = pH.H2O - delta.pH, as delta.pH is defined in the workbook and in the
	publication. Soil chemistry is a depth-weighted 0-30 cm value computed by the
	authors from 0-10, 10-20 and 20-40 cm cores.
	The workbook labels the soil samples with the year of the macrofauna campaign; the
	publication states that the soil samples used were taken in 2013, 2015, 2018 and
	2022, which is what soil_sample_date gives.
	November 2013 is a pre-treatment campaign under a Brachiaria cover, before the cane
	was planted and before the first fertilizer application (15 of the 25 plots).
	84 of the 100 plot-campaigns have macrofauna: 15 in 2013, 25 in 2016, 25 in 2019 and
	19 in 2023 (the publication states that 3 PS and 3 PL plots were not sampled in
	2023). The missing plot-campaigns were not sampled, so they are not zeros.
	Not processed: Abundance_indiv_625cm2 (1/16 of Abundance_indiv_m2); Site (French
	plot code, which changed between campaigns for the SS1 and SS2 plots); Sample.bis
	(sample x matrix code, but set to MULCH on 19 soil rows of the 2016 campaign).
"

	uri <- "doi:10.18167/DVN1/VDUXQP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.agee.2024.109431",
		project = "SOERE PRO",
		design = "RCBD; 5 fertilization treatments x 5 blocks",
		data_type = "experiment",
		treatment_vars = "treatment;OM_type;OM_used",
		response_vars = "fauna_density;soil_pH;soil_SOC;soil_N_total;soil_P;soil_CEC",
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Dataverse_Macrofauna_240229.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Soil parameters")
	r2 <- carobiner::read.excel(f, sheet="Macrofauna Densities", na="NA(notassigned)")

	mod <- trimws(r1$Modality)
	year <- as.integer(r1$Year)
	## the soil samples used are those of the year before each macrofauna campaign
	sdate <- c("2013"="2013", "2016"="2015", "2019"="2018", "2023"="2022")

	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		trial_id = paste0("SOERE_PRO_", year),
		LTE_name = "SOERE PRO Réunion",
		sample_id = trimws(r1$Sample),
		## 2013 is a pre-treatment campaign under the Brachiaria cover crop
		crop = ifelse(year == 2013, "brachiaria", "sugarcane"),
		variety = ifelse(year == 2013, NA_character_, "R579"),
		date = as.character(year),
		soil_sample_date = unname(sdate[as.character(year)]),
		depth_top = 0,
		depth_bottom = 30,
		treatment = mod,
		fertilizer_used = year != 2013,
		OM_used = (mod != "SF") & (year != 2013),
		OM_type = ifelse(year == 2013, "none",
			c(PL="poultry litter", PS="pig slurry", SF="none", SS1="sludge", SS2="sludge")[mod]),
		rep = as.integer(r1$Replicate),
		block_id = as.character(as.integer(r1$Replicate)),
		plot_id = paste0(mod, "_", as.integer(r1$Replicate)),
		soil_pH = r1[["pH.H2O"]],
		soil_pH_KCl = r1[["pH.H2O"]] - r1[["delta.pH"]],
		soil_SOC = r1$Corg,
		soil_N_total = r1$Ntot * 1000,
		soil_P = r1$Pavail,
		soil_CEC = r1$CEC,
		soil_K_exch = r1$Kexch,
		soil_Na_exch = r1$Naexch,
		soil_Ca_exch = r1$Caexch,
		soil_Mg_exch = r1$Mgexch,
		stress = "none"
	)

	## cane planted in February 2014 and replanted after the 7th harvest in 2021
	d$planting_date <- ifelse(year == 2013, NA_character_, ifelse(year == 2023, "2021", "2014-02"))
	## 6 cane rows of 28 m, 1.5 m apart (design figure)
	d$plot_length <- 28
	d$plot_width <- 9
	d$plot_area <- 252
	d$row_spacing <- 150
	d$soil_type <- "Nitisol"

	d$country <- "Réunion"
	d$location <- "Sainte-Marie"
	d$site <- "La Mare research station"
	## 20°54'12.2"S 55°31'46.6"E, given in the publication
	d$latitude <- -20.9034
	d$longitude <- 55.5296
	d$geo_uncertainty <- 200
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	long <- data.frame(
		record_id = d$record_id[match(trimws(r2$Sample), d$sample_id)],
		order = seq_len(nrow(r2)),
		sample_matrix = tolower(trimws(r2$Matrix)),
		fauna_phylum = r2$Phylum,
		fauna_class = r2$Class,
		fauna_order = r2$Order,
		fauna_family = r2$Family,
		fauna_genus = r2$Gender,
		fauna_species = r2$Species,
		fauna_common = r2$Common.name,
		fauna_trophic_group = r2$Trophic.group,
		fauna_density = r2$Abundance_indiv_m2
	)

	## available P was measured with the Olsen-Dabin method (workbook)
	vmeta <- data.frame(variable="soil_P", method="Olsen-Dabin")

	carobiner::write_files(path, meta, d, long=long, var_meta=vmeta, issues=issues, notes=notes)
}
