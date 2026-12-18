# R script for "carob"
# license: GPL (>=3)

## NOTES
# International wheat nursery processed with proc_wheat (RawData, Loc_data, EnvData).
# Coordinates and country come from those files. geo_from_source is set inside proc_wheat.
# 33RD SEMI-ARID WHEAT SN_90 (Pakistan, 2015-2016 cycle) planting year typo 2014-11-13 corrected to 2015-11-13.

carob_script <- function(path) {

"33rd Semi-Arid Wheat Screening Nursery

The Semi-Arid Wheat Screening Nursery (SAWSN) is a single replicate trial that contains diverse spring bread wheat (Triticum aestivum) germplasm adapted to low rainfall, drought prone, semi-arid environments typically receiving less than 500 mm of water available during the cropping cycle. CIMMYT's breeding approach attempts to combine high yield potential with drought resistance for ME4. The combination of water-use efficiency and water responsive traits plus yield potential is important in drought environments where rainfall is frequently erratic across years. When rains are significantly above average in certain years, the crop must respond appropriately (water responsive) with higher yields, while expressing resistance to the wider suite of diseases that appear under more favorable conditions. Constraints including leaf, stem and yellow rusts, and Septoria spp., Fusarium spp., Pyrenophora tritici-repentis tan spot, nematodes and root rots must be considered. It is distributed to 120 locations, and contains 150-250 entries."

	uri <- "hdl:11529/10983"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=5, minor=2,
		data_organization = "CIMMYT",
		publication = NA,
		project = "33rd Semi-Arid Wheat Screening Nursery",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety_code",
		response_vars = "yield",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-10-31",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 70,
		carob_effort = 0.2
	)

	proc_wheat <- carobiner::get_function("proc_wheat", path, group)
	d <- proc_wheat(ff)
	# All other Pakistan sites in 33rd SAWSN were sown Nov 2015 and harvested Apr-Jun 2016
	d$wide$planting_date[d$wide$trial_id == "33RD SEMI-ARID WHEAT SN_90" & d$wide$planting_date == "2014-11-13"] <- "2015-11-13"
	carobiner::write_files(path, meta, d$wide, d$long)
}

