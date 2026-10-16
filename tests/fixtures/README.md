# Legacy survey fixture

`legacy-session.R` contains the original mock inputs and the session assembled by the authoritative local v0.3.0 functions before this revision. `legacy-session.json` is the JSON serialization of the same record, using the existing export options.

The mock adds an expert component with the original custom code **K**, and selects it for Product 3. It also retains the original combined outcome **B**, plasma HIV RNA threshold, remission-duration percentiles, prioritization, and monitoring records. These original fixtures remain unchanged.

`schema-1.4-session.R` and `schema-1.4-session.json` capture the actual pre-revision working-copy model using five synthetic products. They retain the retired Q3, product labels, assessment points, percentile estimates, eligibility flags, numeric regimen fields, and standard contemporary ART code **K**. They were captured before the schema 2.0 model was introduced. Tests also exercise the supported 1.2 and 1.3 scalar monitoring representations using this earlier record.

Recovery must preserve every historical source record under `legacy_session`. Only original 1.0/1.1 expert-added **K–M** codes are relocated to **L–N** for editable current products. Standard contemporary ART **K** in 1.2–1.4 remains archived and is excluded from the active catalogue; it is never reassigned. Historical percentile estimates, labels, timing, eligibility, and remission-duration judgments must not be reinterpreted as new responses.

`schema-2.0-session.R` and `schema-2.0-session.json` capture the working-copy scenario model immediately before the schema 2.1 polish revision. They retain the original one-person-increment responses and the retired total inpatient-days responses. Recovery preserves the complete source, including any earlier archive, while retaining all current scenario, category, eligibility, regimen and hidden-draft responses. Old off-increment estimates are warned about and preserved without rounding.

The active schema 2.1 mock inputs are defined in `tests/testthat/helper-setup.R`. They exercise independent initial success and conditional failure estimates in increments of five, the revised remission category, five free-text eligibility domains, qualified regimen text, and component-specific count and timing fields. Missingness, hidden drafts, preservation, save/load, and relational exports are covered in the automated tests.
