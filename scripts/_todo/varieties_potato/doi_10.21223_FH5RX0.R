# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tuber_phenolics: total phenolic compounds in tubers, expressed as chlorogenic acid (mg/100 g dry weight).
# tuber_anthocyanins: total anthocyanins in tubers (mg/100 g dry weight).
# tuber_chlorogenic_acid: chlorogenic acid in tubers (mg/100 g dry weight).
# tuber_caffeic_acid: caffeic acid in tubers (mg/100 g dry weight).
# tuber_tryptophan: tryptophan in tubers (mg/100 g dry weight).
# tuber_antioxidant_capacity: antioxidant capacity of tubers (mg/100 g dry weight).
# variety_species: botanical species or subspecies of the variety.

carob_script <- function(path) {

"
Dataset for: Stability analysis for nutritional contents (phenolics) on 40 native potato cultivars -2009

'The analysis of phenolic content in potato cultivars aims to evaluate their nutritional quality and potential as a source of bioactive compounds, known for their health benefits such as antioxidant activity. This study focuses on identifying variations in phenolic content among different genotypes and their interaction with environmental conditions to select varieties with high stability and consistent phenolic concentrations.

Forty native potato cultivars were evaluated to analyze the magnitude and nature of Genotype (G), Environment (E), and GxE interaction effects on phenolic compound concentrations in the tropical highlands of Peru, as well as to study the contribution of soil fertility to the phenolic content in potato tubers. The cultivars were grown in randomized complete block designs with three replications of one hill per plot in six sites in the central Peruvian Andes in 2010: Ccasapata (3765 masl), Sotopampa (3754 masl), Ccollpaccasa (4067 masl), Conayca (4178 masl), La Victoria (3265 masl), and Rangra (3323 masl). Fully matured tubers were harvested at 150 and 180 days and analyzed via spectrophotometry to determine their phenolic content. This analysis explored the effects of genetic and environmental factors on tuber quality.

Statistical analyses included ANOVA to assess differences between genotypes and environments, as well as the AMMI model (Additive Main Effects and Multiplicative Interaction) to study genotype stability and adaptability. This comprehensive approach provides critical information for breeding programs, strategies to conserve native varieties, and the development of cultivars with outstanding nutritional characteristics that meet market demands and contribute to agricultural biodiversity.'
"

issues <- "
	The abstract describes 40 cultivars at 6 sites; the files have 8 cultivars at 5 sites (no Rangra).
	The unit of antioxidant capacity (mg/100 g) lacks the reference compound.
"

notes <- "
	Missing: yield, fertilizer, irrigation, on_farm.
	Values are the mean of the two laboratory samples of a plot; rep is the last digit of the laboratory code.
	CIP number 704059 (Sotopampa) is a typing error for 704058 (Leona).
	Anthocyanins that were not detected (n.d) are set to 0.
	Dates, layout, soil and source coordinates are only available for Conayca and Sotopampa.
	Exchangeable K of Conayca (4.87) repeats the total of bases and is set to NA.
	Ccasapata has the coordinates of the CIP trial at the same place in doi:10.21223/NFVD8U, and
	La Victoria those of the CIP station in doi:10.21223/N11QJS; Ccollpaccasa is only known to be in Yauli.
	NOT PROCESSED: the Fieldbook sheets, which repeat the data of Results all, and fresh-weight values.
	NOT PROCESSED: soluble soil ions (no unit) and vine killing dates.
"

	uri <- "doi:10.21223/FH5RX0"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP;Yanapai",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety;location",
		response_vars = "yield_moisture;tuber_phenolics;tuber_anthocyanins;tuber_chlorogenic_acid;tuber_tryptophan;tuber_caffeic_acid;tuber_antioxidant_capacity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "TPHE200911_MRSCAC_Stability_Field.xls"]
	f2 <- ff[basename(ff) == "TPHE200912_SOTOP_Stability_Field.xls"]

	# results for all sites
	r <- carobiner::read.excel(f1, sheet="Results all", skip=5, na=c("", "NA"), col_names=c("no", "species", "cip", "name",
		"site", "lab_code", "rep", "sample", "CFT", "AT", "chlorogenic", "tryptophan", "caffeic", "antioxidant", "DM"))
	r$lab_code <- round(as.numeric(r$lab_code), 1)
	r$AT[r$AT == "n.d"] <- 0
	traits <- c("CFT", "AT", "chlorogenic", "tryptophan", "caffeic", "antioxidant", "DM")
	r[traits] <- lapply(r[traits], as.numeric)

	d <- aggregate(r[traits], r[c("site", "lab_code")], mean)
	# only the first laboratory sample of a plot has the cultivar
	cv <- r[!is.na(r$cip), c("site", "lab_code", "species", "cip", "name")]
	d <- merge(d, cv, by=c("site", "lab_code"))
	d$cip[d$cip == 704059] <- 704058
	species <- c(Adg="Solanum tuberosum subsp. andigena", Gon="Solanum goniocalyx", Stn="Solanum stenotomum")

	d <- data.frame(
		site = d$site,
		rep = as.integer(round(10 * (d$lab_code %% 1))),
		variety = gsub("\\s*-", "-", gsub("\u00a0", " ", d$name)),
		variety_code = paste0("CIP", d$cip),
		variety_species = species[d$species],
		yield_moisture = 100 - d$DM,
		tuber_phenolics = d$CFT,
		tuber_anthocyanins = d$AT,
		tuber_chlorogenic_acid = d$chlorogenic,
		tuber_tryptophan = d$tryptophan,
		tuber_caffeic_acid = d$caffeic,
		tuber_antioxidant_capacity = d$antioxidant
	)
	d$treatment <- d$variety

	# soil of the two sites with a workbook
	get_soil <- function(f, site) {
		s <- carobiner::read.excel(f, sheet="Soil_analysis")
		s <- setNames(as.list(s$Data1), s$Abbreviture)
		s <- lapply(s[c("SOILPH", "SOILEC", "CACO3", "ORGM", "NITR", "PHOS", "POT", "SAND", "LIME", "CLAY", "SCEC",
			"EXCA2", "EXMG2", "EXK", "EXNA", "AL3H", "BSAT", "SOILFE", "SOILCU", "SOILZN", "SOILB", "SOILMN")], as.numeric)
		data.frame(
			site = site,
			soil_pH = s$SOILPH,
			soil_EC = s$SOILEC,
			soil_CaCO3 = s$CACO3 * 10,		# % to g/kg
			soil_SOM = s$ORGM,
			soil_N_total = s$NITR * 10000,	# % to mg/kg
			soil_P = s$PHOS,
			soil_K = s$POT,
			soil_sand = s$SAND,
			soil_silt = s$LIME,				# "Lime" is silt (limo)
			soil_clay = s$CLAY,
			soil_CEC = s$SCEC,
			soil_Ca_exch = s$EXCA2,
			soil_Mg_exch = s$EXMG2,
			soil_K_exch = s$EXK,
			soil_Na_exch = s$EXNA,
			soil_ex_acidity = s$AL3H,
			soil_BS = s$BSAT,
			soil_Fe = s$SOILFE,
			soil_Cu = s$SOILCU,
			soil_Zn = s$SOILZN,
			soil_B = s$SOILB,
			soil_Mn = s$SOILMN
		)
	}
	soil <- rbind(get_soil(f1, "Conayca"), get_soil(f2, "Sotopampa"))
	soil$soil_texture <- c("sandy loam", "loam")
	# equal to the total of bases, and not possible with a CEC of 11.3 and 78 mg/kg available K
	soil$soil_K_exch[soil$site == "Conayca"] <- NA

	# dates, layout and location of Conayca and Sotopampa are from the Minimal and Installation sheets
	# elevation of the other sites is from the abstract
	sites <- data.frame(
		site = c("Conayca", "Sotopampa", "La Victoria", "Cassapata", "Collpacassa"),
		location = c("Conayca", "Sotopampa", "La Victoria", "Ccasapata", "Ccollpaccasa"),
		adm1 = c("Huancavelica", "Huancavelica", "Junín", "Huancavelica", "Huancavelica"),
		adm2 = c("Huancavelica", "Acobamba", "Huancayo", "Acobamba", "Huancavelica"),
		adm3 = c("Conayca", "Paucara", "San Agustin", "Paucara", "Yauli"),
		latitude = c(-12.5292, -12.78164, -12.0264, -12.7742, -12.7712),
		longitude = c(-75.0074, -74.74058, -75.2449, -74.7643, -74.8514),
		elevation = c(4178, 3730, 3265, 3765, 4067),
		geo_from_source = c(TRUE, TRUE, FALSE, FALSE, FALSE),
		geo_uncertainty = c(NA, NA, 2000, 2000, 10000),
		# all coordinates checked to fall in the district (adm3) of GADM 4.1
		geo_source = c(NA, NA, "CIP station La Victoria (doi:10.21223/N11QJS)", "doi:10.21223/NFVD8U", "LLM memory"),
		planting_date = c("2009-11-25", "2009-12-03", "2009", "2009", "2009"),
		harvest_date = c("2010-05-21", "2010-04-22", "2010", "2010", "2010"),
		plot_area = c(2.7, 2.7, NA, NA, NA),
		plant_spacing = c(30, 30, NA, NA, NA),
		row_spacing = c(90, 90, NA, NA, NA),
		seed_density = c(37037, 37037, NA, NA, NA),
		soil_sample_date = c("2010-01-24", NA, NA, NA, NA)
	)
	sites <- merge(sites, soil, by="site", all.x=TRUE)
	d <- merge(d, sites, by="site")
	d$site <- NULL

	d$trial_id <- paste0(d$location, "_2009")
	d$country <- "Peru"
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
