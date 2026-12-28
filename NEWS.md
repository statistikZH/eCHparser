# eCHparser (development version)

* New parser functions for eCH-0252 election files: `parse_eCH_0252_elections_info()` and `parse_eCH_0252_elections_result()`.
* New function `join_eCH_0252_infos_results()` to combine election infos and results.
* `parse_eCH_0252_elections_result()` can be restricted to specific election groups with `electionGroup_ids`.
* Faster parsing of election result files (one pivot per election instead of per counting circle and candidate).
* Fixed: `strip_namespaces()` example, column order of info files no longer depends on the system locale.
* Extended test suite for all eCH-0252 parsers.

# eCHparser 0.1.0

* Function to create XLSX template files for majority and proportional elections
* Builder function to turn election dataframes into valid XML files in the format of eCH-0157
* Various wrapper functions to read and enrich template files or directly convert templates from XLSX to XML

# eCHparser 0.0.1

* Parser function to turn vote result files in the format eCH-0252 into dataframes
* Parser function to turn election files in the format eCH-0157 into dataframes
