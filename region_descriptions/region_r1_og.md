# Region R1_OG Attributes

## Attribute List

### `Is Old Growth?`
- Final old-growth decision for each stand-year.
- `1` = old growth, `0` = not old growth, `2` = unable to assess because required inputs were missing.

### `Comment`
- Reason text explaining why a stand-year was not old growth or could not be assessed.

### `OG Large`
- Indicator that live tree density met the minimum TPA threshold for large trees.

### `OG Large Old`
- Indicator that live tree density meeting age/DBH requirements met the minimum TPA threshold.

### `OG BA`
- Indicator that live basal area for trees >= 5 inches DBH met the minimum threshold.

### `TPA Live`
- Computed live trees-per-acre used in old-growth threshold checks.

### `TPA Meeting Age/DBH`
- Trees-per-acre that pass both tree-age and DBH requirements.

### `Live BA/Acre >= 5" DBH`
- Live basal area per acre from trees with DBH >= 5 inches.

### `Min TPA Meeting Age/DBH`
- Required minimum TPA threshold from the Region 1 old-growth lookup tables.

### `Min Tree Age`
- Required minimum tree age threshold used in the old-growth tests.

### `Min Tree DBH`
- Required minimum DBH threshold used in the old-growth tests.

### `Min Live BA/Acre >= 5" DBH`
- Required minimum live BA threshold for trees >= 5 inches DBH.

### `OG Zone`
- Region 1 old-growth zone assigned from forest/state context.

### `OG Habitat Group`
- Habitat type grouping used to map old-growth thresholds.

### `OG Vegtype`
- Old-growth vegetation type selected from zone, habitat group, and dominant species.

### `OG Forest Type Numeric`
- Numeric old-growth forest type code derived from lookup mappings.

### `Domspp`
- Dominant species code used for old-growth vegetation type matching.

### `Forest Type`
- FVS forest type value used in decision logic (`999` forces not old growth).

### `Habitat Type Code`
- Habitat code (`PV_CODE`) from inventory linkage used in habitat-group mapping.

### `PV Ref Code`
- Reference habitat code used for habitat-group assignment logic.

### `Case Id`, `Stand Id`, `FVS Cycle Year`, `Inventory Year`
- Primary identifiers for run/case/stand and the evaluated year.

### `Project Name`
- Project name passed through from run arguments when provided.

### `Region`, `State`, `Forest`, `District`, `Number of Plots`
- Stand context fields carried into output for reporting and traceability.

## Notes

- `R1_OG` uses the standalone `R1OG` pipeline.
- Output rows are keyed by stand-year (`Case Id` + `FVS Cycle Year`), with one output row per evaluated stand-year record.
- Base metrics are appended only when `includeBaseMetrics = TRUE`:
`CAN_COV`, `BA`, `TPA`, `QMD`, `ZSDI`, `RSDI`, `BA_STM`, `TPA_STM`, `QMD_STM`, `ZSDI_STM`, `RSDI_STM`, `BA_WT_DIA`, `BA_WT_HT`, `QMD_TOP20`.
- Volume columns are appended only when `addVolume = TRUE`:
`VOL1`, `VOL2`, `VOL3`, `DEADVOL1`, `DEADVOL2`, `DEADVOL3`.
- Optional module outputs can be appended when enabled:
`addCompute` (`FVS_COMPUTE`), `addPotFire` (`FVS_POTFIRE` / `FVS_POTFIRE_EAST`), `addFuels` (`FVS_FUELS`), `addCarbon` (`FVS_CARBON`).
- `customVars` can append additional attributes when a valid custom variable definition file is provided.
- `customOutputFns` can append additional custom columns. Each function is run per stand-year with signature `function(data, context)` and should return a one-row result.
- If multiple custom outputs return the same column name, duplicate names are auto-renamed with numeric suffixes (for example, `Metric`, `Metric2`).
- `addHSS`, `output`, and `excludeAttributes` are accepted for compatibility but are not used directly in `R1OG()` output assembly.
- Console progress includes a final runtime line:
`Total processing time: <hours> hours <minutes> minutes <seconds> seconds`.
