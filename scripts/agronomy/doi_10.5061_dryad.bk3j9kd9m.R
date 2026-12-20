# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
   
"
Sustainable landscape, soil and crop management practices enhance biodiversity and yield in conventional cereal systems

1. Input-driven, modern agriculture is commonly associated with large-scale threats to biodiversity, the disruption of ecosystem services and long-term risks to food security and human health. A switch to more sustainable yet highly productive farming practices seems unavoidable. However, an integrative evaluation of targeted management schemes at field and landscape scales is currently lacking. Furthermore, the often-disproportionate influence of soil conditions and agrochemicals on yields may mask the benefits of biodiversity-driven ecosystem services.

2. Here, we used a real-world ecosystem approach to identify sustainable management practices for enhanced functional biodiversity and yield on 28 temperate wheat fields. Using path analysis, we assessed direct and indirect links between soil, crop and landscape management with natural enemies and pests, as well as follow-on effects on yield quantity and quality. A paired-field design with a crossed insecticide-fertilizer experiment allowed us to control for the relative influence of soil characteristics and agrochemical inputs.

3. We demonstrate that biodiversity-enhancing management options such as reduced tillage, crop rotation diversity and small field size can enhance natural enemies without relying on agrochemical inputs. Similarly, we show that in this system controlling pests and weeds by agrochemical means is less relevant than expected for final crop productivity.

4. Synthesis and applications: Our study highlights soil, crop and landscape management practices that can enhance beneficial biodiversity while reducing agrochemical usage and negative environmental impacts of conventional agriculture. The diversification of cropping systems and conservation tillage are practical measures most farmers can implement without productivity losses. Combining local measures with improved landscape management may also strengthen the sustainability and resilience of cropping systems in light of future global change.
"
   
issues <- "
	Verify plot-level N_fertilizer on fields where Field_Nfertilization == 0 (e.g. P10F20) yet Nitrogen treatment == Yes (set to NA rather than 0).
	Single Würzburg regional coordinate is used for all 28 fields (geo_from_source = FALSE) because individual field coordinates are not provided.
"

notes <- "
	Biomass_plant is described in Metadata as dry plant biomass excluding grain in t/ha, but raw values (296-1719) are 100x higher than t/ha (matching g/m2); converted by * 10 to dmy_residue (kg/ha, 2,962-17,188 kg/ha).
	Crossed experimental treatments are fertilizer exclusion/application (Nitrogen Yes/No -> fertilizer_used) and insecticide (beta-cyfluthrin -> insecticide_used).
	Rust_sum (number of rust-infested leaves out of 50 at booting/flowering) is mapped to disease = rust and disease_incidence (%).
	Topsoil_type holds soil texture classes (loam, sandy clay loam, sandy loam) and is mapped to soil_texture (0-15 cm).
	Sowing_date Excel serials use standard origin 1899-12-30; harvest_date = 2014 from paper.
	P and K fertilizer rates are not reported in the dataset.
"

	uri <- "doi:10.5061/dryad.bk3j9kd9m"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=NA,
		#"University of Würzburg; Leibniz University Hannover",
		data_organization = "JMU; LUH",
		publication = "doi:10.1111/1365-2664.13821",
		project = NA,
		data_type = "on-farm experiment",
		treatment_vars = "fertilizer_used;insecticide_used",
		response_vars = "yield;dmy_residue",
		carob_contributor = "Cedric Ngakou",
		carob_effort = NA,
		carob_date = "2025-07-03",
		carob_completion = 100,
		design = "paired-field design with crossed insecticide x fertilizer plots (28 fields)"
	)

	f <- ff[basename(ff) == "Data_Redlich_et_al.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Data")

	d <- data.frame(
		trial_id = r$Field,
		plot_id = r$Plot,
		treatment = paste0("N:", r$Nitrogen, ";Insecticide:", r$Insecticide),
		yield = r$Yield * 1000, # t/ha -> kg/ha (moisture-adjusted dry weight)
		yield_isfresh = FALSE,
		dmy_residue = r$Biomass_plant * 10, # g/m2 -> kg/ha dry biomass excluding grain
		seed_weight = r$adj_TKW,
		soil_SOC = r$SOC_soil,
		soil_texture = gsub("_", " ", r$Topsoil_type),
		soil_pH = r$Soil_pH,
		depth_top = 0,
		depth_bottom = 15,
		fertilizer_used = r$Nitrogen == "Yes",
		N_fertilizer = ifelse(r$Nitrogen == "No", 0, ifelse(r$Field_Nfertilization == 0, NA_real_, r$Field_Nfertilization)),
		insecticide_used = grepl("Yes", r$Insecticide),
		insecticide_product = ifelse(grepl("Yes", r$Insecticide), "beta-cyfluthrin", NA_character_),
		land_prep_method = ifelse(r$Soil_prep == "plough", "ploughing", "reduced tillage"),
		land_prep_implement = carobiner::replace_values(r$Soil_prep, c("plough", "cultivator", "harrow"), c("mouldboard plough", "cultivator", "disc harrow")),
		planting_date = as.character(as.Date(r$Sowing_date, origin = "1899-12-30")),
		harvest_date = "2014",
		plot_area = 12 * 14, # m2
		seed_rate = r$Seeding_rate,
		previous_crop = gsub("winter_|_", "", tolower(r$Previous_crop)),
		variety = r$Cultivar,
		disease = "rust",
		disease_incidence = as.character(r$Rust_sum / 50 * 100), # infested leaves out of 50 -> %
		crop = "wheat",
		country = "Germany",
		location = "Würzburg",
		longitude = 9.95,
		latitude = 49.78, # Würzburg region from paper
		geo_from_source = FALSE,
		on_farm = TRUE,
		is_survey = FALSE,
		yield_part = "grain"
	)

	d$previous_crop <- gsub("sugarbeet", "sugar beet", d$previous_crop)
	d$previous_crop <- gsub("osr", "rapeseed", d$previous_crop)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

