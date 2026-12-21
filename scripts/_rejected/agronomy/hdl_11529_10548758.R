# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Only 10-year mean system rice equivalent yield (REY) across 2-3 rotation crops is reported; individual crop/year yields are absent and cannot be recovered.

## NEW VARIABLES
# infiltration_rate: steady-state soil infiltration rate measured by double-ring infiltrometer (cm/h)
# rice_equivalent_yield: 10-year mean system rice equivalent yield across rotation crops (kg/ha)
# soil_DHA: soil dehydrogenase enzyme activity (ug TPF/g soil/24 h)
# soil_GLUC: soil beta-glucosidase enzyme activity (ug PNP/g soil/h)

carob_script <- function(path) {

"
Impact of long term conservation agriculture on soil quality under cereal based systems of North West India

Indo Gangetic plains of India. Hence, we evaluated long-term (10 years) effect of conservation agriculture (CA) practices on soil quality improvement under six different cropping scenarios (Sc), i.e. Sc1-represented by transplanted puddled rice (TPR) followed by conventional tilled broadcasted wheat (CT-wheat) with residue removal, Sc2-TPR rice followed by zero tillage (ZT) wheat and ZT-mung bean with partial residue retention, Sc3- direct seeded rice (DSR) followed by ZT-wheat and ZT-mung bean with full residue retention, Sc4-DSR is replaced by ZT-maize followed by ZT-wheat and ZT-mung bean, Sc5 and Sc6 were – Sc3 integrated with sub surface drip irrigation (SDI) and Sc4 + SDI, respectively. Soil samples were collected from 0 to 5, 5–15 and 15–30 cm soil depth from each scenario after harvesting of wheat in 2019. Results showed that, reduction in bulk density (BD), soil penetration resistance (SPR) and enhancement of water holding capacity and infiltration were associated with CA based scenarios (Sc3–Sc6). Scenario 3 recorded lowest BD of 1.39 and 1.58 g cm-3 at 0–5 and 5–15 cm soil depth, respectively. CA based Sc6 recorded highest infiltration rate (1.48 cm hr-1) and lowest was associated with Sc1 (0.5 cm hr-1). The enrichment of soil organic carbon (SOC) content, stock, available nitrogen and potassium was mainly confined to upper surface soil layer (0–5 cm). The SOC content and stock in CA based scenarios (average of Sc3 to Sc6) was 41–57 and 69–94% higher than Sc1 at 0–5 cm soil layer. Available nitrogen was increased by 23–50 and 64–98% and available potassium increased by 13–28 and 42–71% in 0–5 and 5–15 cm soil depth, respectively in CA based scenarios over Sc1. Similarly, microbial biomass carbon (MBC) and dehydrogenase (DHA) activity in top soil layer under CA based scenarios was increased by 177–195 and 67–107% over Sc1, respectively. The maximum SQI was registered with Sc6 (0.91) followed by Sc4 (0.89) and least was recorded in Sc1 (0.65) at 0–5 cm soil depth. Maize-wheat based cropping system recorded higher SQI over rice–wheat based cropping system. Sustainable yield index was strongly related with key soil quality indicators and also positively correlated with SQI. Thus our study suggests that CA based maize-wheat-mung bean cropping system should be recommended for better soil quality and yield sustainability in North West India.
"

notes <- "
	Plot-level infiltration, penetration resistance (MPa x1000 to kPa), and 10-year system REY (t/ha x1000 to kg/ha) kept in d; three soil depth layers (0-5, 5-15, 15-30 cm) stored in long.
	Available N, P, K (kg/ha) converted to mg/kg using layer thickness and bulk density; DTPA Fe, Zn, Cu, Mn already in mg/kg (Table 4 of publication).
	Volumetric water content (VWC %) converted to layer soil_SWC (mm = VWC/100 * thickness_cm * 10); SOC (g/kg) / 10 to %.
	Per-crop N-P2O5-K2O rates from Table 1 are not assigned to multi-crop soil rows.
	Soil type, texture, Olsen P method, irrigation status, and May 2019 sampling date from doi:10.1016/j.geoderma.2021.115391.
	MISSING: individual crop yields, planting/harvest dates, and per-crop fertilizer rates on soil rows.
	NOT PROCESSED
	0-5 cm, 5-15 cm, 15-30 cm sheets: depth subsets of Sheet1 plus derived SQI/CHI scores; SOC stock (derived from SOC, BD, depth).
"

	uri <- "hdl:11529/10548758"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICAR;CIMMYT;DWR",
		publication = "doi:10.1016/j.geoderma.2021.115391",
		project = NA,
		carob_date = "2026-10-12",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "crop_rotation;land_prep_method;planting_method;irrigation_method",
		response_vars = "infiltration_rate;soil_penetration_resistance;rice_equivalent_yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,
		carob_effort = 3
	)

	f1 <- ff[basename(ff) == "Dibakar et al 2021_Geoderma.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Sheet1")

	mgmnt <- data.frame(
		sc = 1:6,
		treatment = c(
			"transplanted puddled rice -> conventional tillage broadcasted wheat (TPR-CTW)",
			"transplanted puddled rice -> zero-tillage wheat -> zero-tillage mung bean (TPR-ZTWMb)",
			"zero-tillage direct-seeded rice -> zero-tillage wheat -> zero-tillage mung bean (ZTDSR-ZTWMb)",
			"zero-tillage maize -> zero-tillage wheat -> zero-tillage mung bean (ZTM-ZTWMb)",
			"zero-tillage direct-seeded rice -> zero-tillage wheat -> zero-tillage mung bean + subsurface drip (ZTDSR-ZTWMb+SDI)",
			"zero-tillage maize -> zero-tillage wheat -> zero-tillage mung bean + subsurface drip (ZTM-ZTWMb+SDI)"
		),
		crop_rotation = c(
			"rice;wheat",
			"rice;wheat;mung bean",
			"rice;wheat;mung bean",
			"maize;wheat;mung bean",
			"rice;wheat;mung bean",
			"maize;wheat;mung bean"
		),
		planting_method = c("transplanting;broadcasting", "transplanting;drilling", rep("drilling", 4)),
		land_prep_method = c("puddled;conventional", "puddled;none", rep("none", 4)),
		irrigation_method = c(rep("flood", 4), "subsurface drip", "subsurface drip")
	)

	# Plot-level table (18 plots = 6 scenarios x 3 reps)
	plots <- unique(r1[, c("Rep", "Sc", "Infiltration", "SPR", "REY")])
	d <- data.frame(
		rep = as.integer(plots$Rep),
		sc = as.integer(plots$Sc),
		infiltration_rate = as.numeric(plots$Infiltration), # cm/h
		soil_penetration_resistance = as.numeric(plots$SPR) * 1000, # MPa to kPa
		rice_equivalent_yield = as.numeric(plots$REY) * 1000 # t/ha to kg/ha
	)
	d <- merge(d, mgmnt, by="sc")
	d$record_id <- seq_len(nrow(d))

	# Depth-profile soil measurements (0-5, 5-15, 15-30 cm) in long format
	depths <- do.call(rbind, strsplit(r1$Depth, "-"))
	depth_top <- as.numeric(depths[, 1])
	depth_bottom <- as.numeric(depths[, 2])
	thick <- depth_bottom - depth_top
	dlong <- data.frame(
		rep = as.integer(r1$Rep),
		sc = as.integer(r1$Sc),
		depth_top = depth_top,
		depth_bottom = depth_bottom,
		soil_SWC = r1$VWC / 100 * thick * 10, # VWC (%) to mm water in layer
		soil_pH = r1$pH,
		soil_EC = r1$Ec, # dS/m = mS/cm
		soil_bd = r1$BD,
		soil_SOC = r1$`SOC (g kg)` / 10, # g/kg to %
		soil_N = r1$`Av N` * 10 / (thick * r1$BD), # kg/ha to mg/kg
		soil_P = r1$`Av P` * 10 / (thick * r1$BD), # kg/ha to mg/kg
		soil_K = r1$`Av K` * 10 / (thick * r1$BD), # kg/ha to mg/kg
		soil_Fe = r1$`Av Fe`, # already mg/kg (Table 4)
		soil_Zn = r1$`AV Zn`, # already mg/kg (Table 4)
		soil_Cu = r1$`Av Cu`, # already mg/kg (Table 4)
		soil_Mn = r1$`Av Mn`, # already mg/kg (Table 4)
		soil_MBC = r1$MBC,
		soil_ALP = r1$ALKP,
		soil_ACP = r1$ACDP,
		soil_DHA = r1$DHA,
		soil_GLUC = r1$GLUC
	)
	dlong <- merge(d[, c("rep", "sc", "record_id")], dlong, by=c("rep", "sc"))
	dlong$rep <- dlong$sc <- NULL

	d$sc <- NULL
	d$crop <- "wheat" # soil sampled immediately after wheat harvest in May 2019
	d$country <- "India"
	d$adm1 <- "Haryana"
	d$adm2 <- "Karnal"
	d$location <- "CSSRI, Karnal"
	d$longitude <- 76.9555
	d$latitude <- 29.70575
	d$elevation <- 243
	d$geo_from_source <- TRUE
	d$soil_type <- "Haplic Solonetz (siltic)"
	d$soil_texture <- "loam"
	d$soil_P_method <- "Olsen"
	d$soil_sample_date <- "2019-05"
	d$CA_years <- 10
	d$is_survey <- FALSE
	d$on_farm <- FALSE
	d$irrigated <- TRUE
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, long=dlong, notes=notes)
}
