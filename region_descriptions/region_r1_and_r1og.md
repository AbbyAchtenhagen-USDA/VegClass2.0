# Region R1_and_R1OG Attributes

## Summary

`R1_and_R1OG` runs `R1_OG` first for Region 1 old-growth classification fields, then appends Region 1 outputs from the standard `main(region = 1)` pathway.

## Base Structure

- All `R1_OG` output columns are retained.
- Region 1 columns are appended by stand-year keys (`CaseID`, `StandID`, and `Year`).
- If a Region 1 column name already exists in `R1_OG` output, the appended Region 1 column is renamed with `_R1`.

## Notes

- In `R1_and_R1OG`, standalone `R1_OG` contributes only R1_OG-specific classification outputs.
- core metrics (`CAN_COV`, `BA`, `TPA`, `QMD`, `ZSDI`, `RSDI`, `BA_STM`, `TPA_STM`, `QMD_STM`, `ZSDI_STM`, `RSDI_STM`, `BA_WT_DIA`, `BA_WT_HT`, `QMD_TOP20`) are sourced from `main(region = 1)`.
- Optional module outputs (`addCompute`, `addPotFire`, `addFuels`, `addCarbon`, `addVolume`) are sourced from `main(region = 1)`.
- Custom variables and custom output script columns are sourced from `main(region = 1)`.
- `use_proj_attributes` controls how `R1_OG` selects tree attributes:
`TRUE` uses projection-year attributes;
`FALSE` uses each stand's inventory-year (`INV_YEAR`) attributes and subtracts 1 from tree age.
- Inventory table linkage settings (`InvDB`, `InvStandTbl`) are required the same way as `R1_OG`.
- `excludeAttributes` is applied after combining columns.
