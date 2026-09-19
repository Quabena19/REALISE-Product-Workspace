# REALISE Instrument to Application Mapping

| Instrument item | Workspace location | Primary input identifiers | Export destination |
|---|---|---|---|
| Opening script and working terms | Start | Display only | Not exported |
| Q1 Areas of expertise | Profile | `expertise_applies`, `expertise_primary`, `expertise_other` | `session.csv` |
| Q2 Professional experience | Profile | `years_experience`, `regions_worked` | `session.csv` |
| Q3 Component-specific expertise | Profile | `component_expertise`, `other_component_expertise` | `session.csv` |
| Q4 Missing components | Components | `missing_components` | `session.csv` |
| Q5 Additional components | Components | `custom_component_name_1` through `_3`; corresponding descriptions | `component_review.csv` |
| Q6 Remove, relabel, or refine | Components | `refinement_component_1` through `_3`; corresponding recommendations | `component_review.csv` |
| Q7 Product construction | Build products | `product_label_1` through `_5`; `product_components_1` through `_5` | `products.csv` |
| Q8 Outcome and availability | Build products | `product_outcome_*`, `product_availability_*`, `product_setting_*` | `products.csv` |
| Selection for detailed assessment | Build products | `product_priority_1` through `_5` | `products.csv` and all product-specific tables |
| Q9 Product conditions | Conditions | `p*_condition_open` and five structured condition fields | `conditions.csv` |
| Q10 Operational outcomes | Conditions; read-only summary carried into Effectiveness | `p*_assessment_point_*`, free-text remission threshold and other remission definition fields, eradication criterion | `outcome_definitions.csv` |
| Q11 Probability of intended outcome | Effectiveness | `p*_prob_<outcome>_p5`, `_p50`, `_p95` | `probability_estimates.csv` |
| Q12 Duration of remission | Effectiveness | `p*_duration_<percentile>_type`, `_value`, `_unit` | `remission_duration_estimates.csv` |
| Q13 Rebound and loss to follow-up | Effectiveness | `p*_rebound_pattern`, `p*_monitoring_stops` | `rebound_and_disengagement.csv` |
| Q14 Monitoring domains | Monitoring | `p*_monitoring_domains`, `p*_monitoring_other` | `monitoring_domains.csv` |
| Q14 Monitoring schedule | Monitoring | `p*_mon_<period>_tests`, `_frequency`, `_setting`, `_triggers` | `monitoring_schedule.csv` |
| Q15 Final assessment | Review and export | `closing_uncertain`, `closing_missing`, `closing_other` | `closing.csv` |

## Application-specific operational fields

- `session_uuid`, `session_code`, `interview_date`, and `facilitator_id` support session management and appear in every CSV schema. The original `facilitator_initials` field is retained in the session record for compatibility; the UI now asks for an assigned facilitator ID.
- Draft/final save actions write a new revision under the full session UUID. Each bundle includes `session.json`, all normalized CSV tables, `validation_report.txt`, and a completion/checksum manifest. App, instrument and schema versions accompany each table.
- `workspace.inputs` stores the recoverable form state; it is not an analysis table. Inapplicable hidden answers are excluded from the canonical product data and normalized CSVs.
- The explicit assessment-point value and unit operationalize the Q11 phrase “at the assessment point recorded in the outcome definition.” This should be confirmed during the pilot.
- The plasma HIV RNA threshold is stored as free text in `remission_hiv_rna_threshold_text`, allowing quantitative thresholds, assay-limit language, or other product-specific criteria without forced numeric conversion.
- Monitoring schedule information is separated into tests, frequency, care setting, and escalation or stopping rules because the Q14 facilitator instruction requests each element.
- Validation status and messages are exported with probability estimates, and the complete session bundle includes `validation_report.txt`.
