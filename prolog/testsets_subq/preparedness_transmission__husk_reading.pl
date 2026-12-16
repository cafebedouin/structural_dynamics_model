% ============================================================================
% CONSTRAINT STORY: preparedness_transmission__husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_transmission__husk_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: preparedness_transmission__husk_reading
 *   human_readable: Memorial Drill-and-Inspection Cycle in Civil Defense Preparedness
 *   domain: institutional/civil_defense/disaster_risk_management
 *
 * SUMMARY:
 *   Civil-defense preparedness is transmitted through a cycle of drills,
 *   exercises, and inspections built to reproduce response knowledge across
 *   generations of staff. This story instantiates the husk reading: the cycle
 *   continues with high fidelity to its forms, and the organizational memory
 *   of how to run it is fully intact, while the operational knowledge it was
 *   meant to transmit has drained out. Compliance is high, adaptive capacity
 *   under novel flood scenarios is low, and inspections reliably detect only
 *   the failure modes their checklists already name. Over the thirty-year
 *   interval, the compliance burden, the theatrical share of activity, and
 *   the extraction all rise together, while the enforcement capacity that
 *   keeps dissent quiet hardens rather than relaxes.
 *
 * KEY AGENTS:
 *   - civil_defense_agency: agenda setter and thin beneficiary (institutional/constrained) - administers the cycle, could change it, bears little of its cost
 *   - local_emergency_managers: payers and local administrators (organized/constrained) - carry liability without a channel for dissent
 *   - frontline_responders: payers (organized/constrained) - perform the rehearsed scripts
 *   - flood_exposed_residents: payers (powerless/trapped) - rely on the certified plan
 *   - protocol_inspectors: enforcement agents (moderate/mobile) - see only the checklist's failure taxonomy
 *   - disaster_risk_researchers: analytical observers (analytical/analytical) - document the unexercised failure modes
 *   - community_mutual_aid_networks: excluded (powerless/trapped) - hold first-hour knowledge, unseated
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_transmission__husk_reading, 0.52).
domain_priors:suppression_score(preparedness_transmission__husk_reading, 0.44).
domain_priors:theater_ratio(preparedness_transmission__husk_reading, 0.72).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_transmission__husk_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(preparedness_transmission__husk_reading, suppression_requirement, 0.44).
narrative_ontology:constraint_metric(preparedness_transmission__husk_reading, theater_ratio, 0.72).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_transmission__husk_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(preparedness_transmission__husk_reading, resistance, 0.28).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_transmission__husk_reading, piton).
narrative_ontology:human_readable(preparedness_transmission__husk_reading, "Memorial Drill-and-Inspection Cycle in Civil Defense Preparedness").
narrative_ontology:topic_domain(preparedness_transmission__husk_reading, "institutional/civil_defense/disaster_risk_management").

domain_priors:requires_active_enforcement(preparedness_transmission__husk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_transmission__husk_reading, 'da3ed8ee-afd2-4b4f-8c02-eef0da350644').
narrative_ontology:cs_kernel_codification('da3ed8ee-afd2-4b4f-8c02-eef0da350644', formalized).
narrative_ontology:cs_authority_grounding('da3ed8ee-afd2-4b4f-8c02-eef0da350644', practice).
narrative_ontology:cs_interpretation_layer_present('da3ed8ee-afd2-4b4f-8c02-eef0da350644').
narrative_ontology:cs_reading_relation('da3ed8ee-afd2-4b4f-8c02-eef0da350644', preparedness_transmission__competence_reading, coexists_with).
narrative_ontology:cs_reading_relation('da3ed8ee-afd2-4b4f-8c02-eef0da350644', preparedness_transmission__hybrid_reading, influences).
narrative_ontology:cs_axiom('da3ed8ee-afd2-4b4f-8c02-eef0da350644', foundational, protocol_compliance_decoupled_from_capability).
narrative_ontology:cs_axiom_status(protocol_compliance_decoupled_from_capability, holdable).
narrative_ontology:cs_axiom_grounding('da3ed8ee-afd2-4b4f-8c02-eef0da350644', protocol_compliance_decoupled_from_capability, empirically_contingent).
narrative_ontology:cs_axiom('da3ed8ee-afd2-4b4f-8c02-eef0da350644', secondary, inspection_validates_known_failure_taxonomy_only).
narrative_ontology:cs_axiom_status(inspection_validates_known_failure_taxonomy_only, holdable).
narrative_ontology:cs_axiom_grounding('da3ed8ee-afd2-4b4f-8c02-eef0da350644', inspection_validates_known_failure_taxonomy_only, empirically_contingent).
narrative_ontology:cs_reference_frame('da3ed8ee-afd2-4b4f-8c02-eef0da350644', memorial_continuity_framework).
narrative_ontology:cs_drift_state('da3ed8ee-afd2-4b4f-8c02-eef0da350644', contemporary_climate_stress, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('da3ed8ee-afd2-4b4f-8c02-eef0da350644', '').
narrative_ontology:cs_kernel_id(preparedness_transmission__husk_reading, preparedness_transmission).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_transmission__husk_reading, civil_defense_agency).
narrative_ontology:constraint_victim(preparedness_transmission__husk_reading, flood_exposed_residents).
narrative_ontology:constraint_victim(preparedness_transmission__husk_reading, frontline_responders).
narrative_ontology:constraint_victim(preparedness_transmission__husk_reading, local_emergency_managers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the drill and inspection standards, funds the cycle, and reports compliance upward as evidence of readiness. Its statutory mandate and budget line rest on the cycle continuing. It has the formal authority to rewrite the standards, but rewriting them would first require conceding that the current ones certify paperwork rather than capability, which is a cost it does not bear while the cycle runs.
narrative_ontology:constraint_stakeholder(preparedness_transmission__husk_reading, civil_defense_agency, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(preparedness_transmission__husk_reading, civil_defense_agency, beneficiary).

% Run the drills at county and municipal level, complete the inspection forms, and carry the legal liability when a flood goes badly. They often know which parts of the protocol are dead letters, but saying so in a form that survives an audit is not available to them; their career depends on a clean compliance record.
narrative_ontology:constraint_stakeholder(preparedness_transmission__husk_reading, local_emergency_managers, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_transmission__husk_reading, local_emergency_managers, agenda_setter).

% Perform the tabletop exercises and evacuation drills, frequently repeating scripts they can predict line by line. Their tacit knowledge of local terrain and population is real but is not what the exercise scores; what is scored is timeliness, documentation, and adherence to the pre-set sequence.
narrative_ontology:constraint_stakeholder(preparedness_transmission__husk_reading, frontline_responders, payer,
    organized, biographical, constrained, local).

% Live in the floodplain and depend on the evacuation plan the drills rehearse. They see the exercise calendar and the inspection certificates and reasonably take them as evidence that someone knows what to do; they bear the consequences if that inference is wrong. Relocating is largely not available to them.
narrative_ontology:constraint_stakeholder(preparedness_transmission__husk_reading, flood_exposed_residents, payer,
    powerless, biographical, trapped, local).

% Check jurisdictions against a written checklist: drill timeliness, attendance records, documented corrective actions. Their findings can only cite failure modes the checklist already names, so an unrecognized vulnerability is recorded as no deficiency found. They are evaluated on inspection throughput, and raising a concern outside the taxonomy carries little institutional reward and some risk.
narrative_ontology:constraint_stakeholder(preparedness_transmission__husk_reading, protocol_inspectors, agenda_setter,
    moderate, biographical, mobile, regional).

% Study after-action reports and compare exercise design against the failure modes that actually dominate flood losses. They can demonstrate the gap, but they hold no authority over the standards, and their findings re-enter the agency only as literature review.
narrative_ontology:constraint_stakeholder(preparedness_transmission__husk_reading, disaster_risk_researchers, observer,
    analytical, generational, analytical, national).

% Neighborhood groups who do the first-hour work in a flood: check on elders, move vehicles, open informal shelters. They hold practical knowledge the exercises do not encode, but they are not seated in exercise design or inspection, and their activity never appears on a compliance record. They would argue that the plan rehearses the wrong thing.
narrative_ontology:constraint_stakeholder(preparedness_transmission__husk_reading, community_mutual_aid_networks, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_transmission__husk_reading, diffuse).
narrative_ontology:fixing_cost_class(preparedness_transmission__husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Affords a common language, shared records, and a legally recognized baseline for response: standardized terminology, known equipment locations, named points of contact, and a funding channel through which preparedness money reaches municipalities at all.
% TRANSFER_FUNCTION: Moves public preparedness funding, staff time, and institutional legitimacy from taxpayers and exposed communities into the civil-defense apparatus and its inspection machinery; what returns to communities is a certification of readiness rather than demonstrated adaptive capability.
% ABSENT_VOICES: Flood-exposed residents and community mutual aid networks, who carry the residual risk and much of the first-hour knowledge, are absent from exercise design, scenario choice, and inspection. Their objection would be that the rehearsed failure modes are not the ones that kill people, and there is no seat in which that objection can be recorded.
% DISAPPEARANCE_RATIONALE: Funding streams, statutory mandates, liability allocation, inspection contracts, and staffing would all reorganize immediately if the cycle vanished, because real institutional arrangements hang from it. Operational adaptive capacity in a novel flood would move comparatively little, since this reading holds that the transmitted content is already thin; the rearrangement would be administrative and legal rather than operational.
% FOUNDING_PROBLEM: Response knowledge in the industrial-era civil-defense system lived with a small number of experts and could not be reproduced at scale across thousands of municipalities; a standardized cycle of drills and inspections was built to encode it into routine, checkable practice, so a new staff member could be made useful without knowing what the last one knew.
% FOUNDING_PROBLEM_CORROBORATION: The founding problem is attested from outside the benefiting parties by disaster-risk researchers and by after-action reviews of actual flood events, which document recurring coordination failures that the cycle was meant to prevent. What is not corroborated from outside the agency is that the cycle still solves it: local responders and independent analysts attest the opposite, while the agency's attestation of continued readiness is produced by the same apparatus it evaluates.
narrative_ontology:disappearance_verdict(preparedness_transmission__husk_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_transmission__husk_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_transmission__husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_transmission__husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_transmission__husk_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_transmission__husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(preparedness_transmission__husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(preparedness_transmission__husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are authored independently. The claimed type is inertial because the coordinating content has atrophied while the forms are maintained. Extractiveness (0.52 at the end of the interval) is moderate: the cycle consumes preparedness budgets, staff time, and community attention and returns certification rather than capability, but no seat converts the flow into rents, which is why the arrangement is claimed as inertial rather than predatory. The theater ratio (0.72) is high: attendance sheets, exercise scripts, corrective-action paperwork, and inspection reports are the bulk of the output, and the operational content they document is thin. Suppression (0.44) is moderate and mostly structural: dissent from the protocol is audit-visible and career-limiting rather than punished outright. Accessibility collapse (0.62): alternatives such as community-based preparedness or scenario-blind exercises exist in principle but are hard to fund and hard to authorize. Resistance (0.28): academic critique and internal dissent exist but do not cohere into opposition. All temporal series run on one shared grid of six time points, so no metric is sampled at a time its neighbors were not.
 *
 * PERSPECTIVAL GAP:
 *   From the administering seat the cycle is coordination: standards, shared records, and a legal basis for funding. From the responder and local-manager seats it is a compliance ritual whose costs are immediate and whose benefits are documents. From the resident seat the certified plan is indistinguishable from actual protection until an event tests it, and from the excluded mutual-aid seat the whole exercise is aimed at the wrong failure modes. The engine computes these per-seat divergences from the declared power, exit, and role data; the authoring does not fix them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiary is the administering agency, which collects budget continuity and legitimacy while bearing little of the cycle's cost; it sits near the beneficiary end. The declared victims are residents, responders, and local managers. Residents are powerless and trapped, so they sit nearest the full-target end. Responders and local managers are organized but constrained in exit, so they sit nearer the middle. Inspectors are declared as neither beneficiary nor victim: they administer the check without collecting from it or paying its main cost.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is live and the mechanism is dead, which is the shape this reading insists on: flood risk is rising, so nobody can claim the founding problem is gone, yet the cycle's operational content has atrophied. Classifying on compliance alone would mislabel the arrangement as coordination; classifying on cost alone would mislabel it as predation. The inertial reading keeps both facts visible: no seat profits enough to be able to defend the ritual's operational content, and no seat is hurt enough to bear the cost of rebuilding it. The receipt surface records gain_flow as diffuse because the absorbed resources are dissipated in maintaining the apparatus rather than captured as rents by any seat, and fixing_cost as prohibitive because rebuilding transmission capacity would require the agency to concede that its compliance record is not evidence of readiness.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where in the structure do the readings of the preparedness_transmission kernel actually disagree: the persistence of protocol form, the transmission of tacit judgment, or the distribution of competence across domains?',
    'Compare the readings'' structural deltas against a common evidence base: exercise-design audits, after-action reviews of novel floods, and post-event performance of protocol-compliant versus protocol-noncompliant jurisdictions.',
    'If the disagreement is located at tacit-judgment transmission, this husk reading and the competence reading are direct rivals over the same evidence; if it is located at cross-domain distribution, the hybrid reading is the correct decomposition and this reading should be scoped to civilian coordination only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement: this constraint is one reading (husk) of the preparedness_transmission kernel, with competence and hybrid as sibling readings.').

omega_variable(
    tacit_transmission_mechanism,
    'Do repeated drills and inspections transmit the tacit judgment needed in a novel flood, or do they transmit only the scripted sequence they rehearse?',
    'Score jurisdictions on unannounced exercises whose failure modes are generated after the drill script is fixed, and compare against performance in actual floods with unanticipated inundation patterns.',
    'If tacit judgment transfers, this reading is refuted for that domain and the constraint is closer to a coordination mechanism with incidental extraction; if only scripts transfer, the extractiveness measure should be read as the cost of a ritual that produces certification rather than capability.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tacit_transmission_mechanism, empirical, 'Whether drill repetition transmits adaptive judgment or only scripted sequence.').

omega_variable(
    suppression_mechanism,
    'Is the pressure that keeps dissenting responders and managers inside the protocol structural (career, funding, liability) or internalized (professional identity fused with the ritual, a belief that the protocol is what competence looks like)?',
    'Post-exit trajectory: track whether people who leave the system still defend the protocol''s adequacy. If the pressure is internalized, it persists after the institutional mechanism is removed.',
    'If internalized, the measured suppression understates the constraint''s hold and reform would require identity-level change, not only mandate change; if structural, altering funding and liability conditions would release most of the pressure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, conceptual, 'Structural vs internalized suppression of dissent inside the preparedness apparatus.').

omega_variable(
    compliance_observable_ambiguity,
    'Does high protocol compliance measure capability, or does it measure the ritual''s success at producing records?',
    'An epsilon-invariance test on the observable: if compliance scores and independently assessed capability scores diverge systematically across the same jurisdictions, the two observables are measuring different constraints and must be decomposed into separate stories.',
    'If they diverge, compliance-based certification should be modeled as its own constraint that affects, but is not identical to, preparedness transmission.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(compliance_observable_ambiguity, conceptual, 'Whether compliance is a valid observable for preparedness transmission.').

omega_variable(
    authority_grounding_framing,
    'Is the drill regime''s authority grounded in practice (the doing is the standard) or in lineage (continuity with a founding civil-defense tradition)?',
    'Check which ground the regime invokes when a standard is challenged: if it defends by pointing to what practitioners do, practice is the ground; if by continuity of mandate and heritage, lineage is.',
    'The choice changes the commitment-system profile and the drift direction: a practice-grounded regime drifts by practice departing from its promise, a lineage-grounded one by authority eroding.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'Under-determined commitment-system framing: practice vs lineage authority grounding.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_transmission__husk_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_transmission__husk_reading, theater_ratio, 0, 0.42).
narrative_ontology:measurement(prep_tr_t6, preparedness_transmission__husk_reading, theater_ratio, 6, 0.5).
narrative_ontology:measurement(prep_tr_t12, preparedness_transmission__husk_reading, theater_ratio, 12, 0.58).
narrative_ontology:measurement(prep_tr_t18, preparedness_transmission__husk_reading, theater_ratio, 18, 0.64).
narrative_ontology:measurement(prep_tr_t24, preparedness_transmission__husk_reading, theater_ratio, 24, 0.68).
narrative_ontology:measurement(prep_tr_t30, preparedness_transmission__husk_reading, theater_ratio, 30, 0.72).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_transmission__husk_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(prep_be_t6, preparedness_transmission__husk_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(prep_be_t12, preparedness_transmission__husk_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(prep_be_t18, preparedness_transmission__husk_reading, base_extractiveness, 18, 0.48).
narrative_ontology:measurement(prep_be_t24, preparedness_transmission__husk_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(prep_be_t30, preparedness_transmission__husk_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_transmission__husk_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(prep_su_t6, preparedness_transmission__husk_reading, suppression_requirement, 6, 0.33).
narrative_ontology:measurement(prep_su_t12, preparedness_transmission__husk_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement(prep_su_t18, preparedness_transmission__husk_reading, suppression_requirement, 18, 0.39).
narrative_ontology:measurement(prep_su_t24, preparedness_transmission__husk_reading, suppression_requirement, 24, 0.42).
narrative_ontology:measurement(prep_su_t30, preparedness_transmission__husk_reading, suppression_requirement, 30, 0.44).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_transmission__husk_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(preparedness_transmission__husk_reading, preparedness_transmission__competence_reading).
narrative_ontology:affects_constraint(preparedness_transmission__husk_reading, preparedness_transmission__hybrid_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the preparedness_transmission kernel is decomposed into three separately authored readings. This story authors the husk reading only; the edges are structural links (shared kernel, shared evidence base), not shared extractiveness. Each reading authors its own epsilon over the same referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
