% ============================================================================
% CONSTRAINT STORY: state_commitment_installation_mechanism__hybrid_cascade_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_commitment_installation_mechanism__hybrid_cascade_reading, []).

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
    narrative_ontology:constraint_vindicates/2,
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
 *   constraint_id: state_commitment_installation_mechanism__hybrid_cascade_reading
 *   human_readable: Hybrid Cascade Installation of State Commitments (French Consulate-Empire Settlement)
 *   domain: historical_sociology/state_formation/cultural_authority
 *
 * SUMMARY:
 *   This constraint is the hybrid_cascade_reading of the kernel
 *   state_commitment_installation_mechanism, instantiated in the
 *   legal-administrative settlement of the French Consulate and Empire
 *   (1799-1815) and its Restoration afterlife. The reading holds that a new
 *   commitment is installed from the apex but does not stabilize there: it
 *   becomes durable only when fringe actors adapt it to local practice and
 *   thereby return to the center a legitimacy the center could not
 *   manufacture alone. Adoption is two-phase: an imposition phase in which
 *   the center decrees and enforces, and a validation phase in which the
 *   periphery interprets, absorbs partial resistance and ratifies. The
 *   settlement's record is the evidence. The Civil Code, the prefectural
 *   system, the Concordat and the fiscal machine were decreed from Paris, yet
 *   they survived Napoleon's fall because the notables, clergy and
 *   administrators who had been made to bear them had also been made to work
 *   them. The Restoration repudiated the man and kept the machine, which is
 *   the clearest single datum for the reading: an installation that had never
 *   been validated below could not have outlived its author.
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - - consular_administrative_apex: Primary beneficiary and rule-setter (institutional/arbitrage) - captures the authority the periphery returns
 *   - - local_notables: Beneficiary and legitimation laborer (organized/constrained) - validate in exchange for office and property title
 *   - - prefectural_administrators: Transmission belt (organized/constrained) - enforce centrally and negotiate locally
 *   - - parish_clergy_oath_bound: Target (organized/identity_locked) - required to bless what dispossessed them
 *   - - conscripted_peasantry: Target (powerless/trapped) - furnish soldiers and taxes
 *   - - women_under_civil_code: Target and exclusion (powerless/identity_locked) - legal minors under the installed Code
 *   - - annexed_department_subjects: Target (powerless/trapped) - receive the commitments at bayonet point
 *   - - urban_radical_republicans: Excluded voice (moderate/constrained) - would contest the settlement's claim to have answered the revolution
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_commitment_installation_mechanism__hybrid_cascade_reading, 0.62).
domain_priors:suppression_score(state_commitment_installation_mechanism__hybrid_cascade_reading, 0.74).
domain_priors:theater_ratio(state_commitment_installation_mechanism__hybrid_cascade_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__hybrid_cascade_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__hybrid_cascade_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__hybrid_cascade_reading, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_commitment_installation_mechanism__hybrid_cascade_reading, tangled_rope).
narrative_ontology:human_readable(state_commitment_installation_mechanism__hybrid_cascade_reading, "Hybrid Cascade Installation of State Commitments (French Consulate-Empire Settlement)").
narrative_ontology:topic_domain(state_commitment_installation_mechanism__hybrid_cascade_reading, "historical_sociology/state_formation/cultural_authority").

domain_priors:requires_active_enforcement(state_commitment_installation_mechanism__hybrid_cascade_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_commitment_installation_mechanism__hybrid_cascade_reading, 'bd24c681-fe35-4ad4-a9b4-ec6253260dcf').
narrative_ontology:cs_kernel_codification('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', formalized).
narrative_ontology:cs_authority_grounding('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', extraction).
narrative_ontology:cs_interpretation_layer_present('bd24c681-fe35-4ad4-a9b4-ec6253260dcf').
narrative_ontology:cs_reading_relation('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', state_commitment_installation_mechanism__endogenous_climb_reading, coexists_with).
narrative_ontology:cs_reading_relation('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', state_commitment_installation_mechanism__exogenous_imposition_reading, influences).
narrative_ontology:cs_axiom('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', foundational, apex_initiation_requires_fringe_validation).
narrative_ontology:cs_axiom_status(apex_initiation_requires_fringe_validation, holdable).
narrative_ontology:cs_axiom_grounding('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', apex_initiation_requires_fringe_validation, empirically_contingent).
narrative_ontology:cs_axiom('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', secondary, two_phase_adoption_absorbs_partial_resistance).
narrative_ontology:cs_axiom_status(two_phase_adoption_absorbs_partial_resistance, holdable).
narrative_ontology:cs_axiom_grounding('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', two_phase_adoption_absorbs_partial_resistance, instrumental).
narrative_ontology:cs_reference_frame('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', apex_installation_with_fringe_validation).
narrative_ontology:cs_drift_state('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', contemporary_historiography, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bd24c681-fe35-4ad4-a9b4-ec6253260dcf', '').
narrative_ontology:cs_kernel_id(state_commitment_installation_mechanism__hybrid_cascade_reading, state_commitment_installation_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_commitment_installation_mechanism__hybrid_cascade_reading, consular_administrative_apex).
narrative_ontology:constraint_beneficiary(state_commitment_installation_mechanism__hybrid_cascade_reading, local_notables).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__hybrid_cascade_reading, parish_clergy_oath_bound).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__hybrid_cascade_reading, conscripted_peasantry).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__hybrid_cascade_reading, women_under_civil_code).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__hybrid_cascade_reading, annexed_department_subjects).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__hybrid_cascade_reading, local_notables).
narrative_ontology:constraint_vindicates(state_commitment_installation_mechanism__hybrid_cascade_reading, state_legal_uniformity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the terms: drafts the codes, appoints prefects, fixes the budget, negotiates the Concordat, and claims the mandate to end the revolution by consolidating its gains. The authority that fringe validation returns to the center accumulates here, and this seat can rewrite the rules when the periphery resists. Its position depends on appearing to govern from above while quietly relying on notables and clergy below to make the decrees hold.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, consular_administrative_apex, agenda_setter,
    institutional, generational, arbitrage, national).

% Career officials sent from Paris into departments they did not grow up in, charged with conscription quotas, direct taxes, the civil registry and public order. They negotiate constantly with local notables and clergy, report resistance upward, and are judged on whether the quotas are met. They can be recalled or disgraced, and their standing in the locality depends on how well they convert central demands into terms the village will accept.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, prefectural_administrators, agenda_setter,
    organized, biographical, constrained, regional).

% Landowners and lawyers who staff the councils, courts and electoral colleges the new order created. They secure title to revolutionary-era property transfers and a near-monopoly on local office, and in exchange they perform the legitimation work: serving as mayors, jurors and tax collectors, and interpreting Paris's decrees into something a village will actually obey. Their exit is constrained because their local standing depends on continuing to perform that work.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, local_notables, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(state_commitment_installation_mechanism__hybrid_cascade_reading, local_notables, payer).

% Required first to swear loyalty to a state that had nationalized church property and redrawn dioceses, then asked to bless the regime that did it. Refusal meant deprivation, imprisonment or exile; compliance meant schism with Rome and the contempt of the devout. The Concordat reorganized them again, requiring a new oath and accepting the sale of the lands they had condemned.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, parish_clergy_oath_bound, payer,
    organized, generational, identity_locked, regional).

% Young men drawn by lot, and their families, who furnish soldiers for wars they did not choose while also paying direct taxes and requisitions. Resistance takes the form of desertion, draft-dodging and flight. The same civil registry that gives them a legal identity is the registry that identifies them for conscription, so the administrative good and the extraction cannot be separated from where they stand.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, conscripted_peasantry, payer,
    powerless, biographical, trapped, regional).

% Held by the Civil Code as perpetual minors: barred from civil acts without a husband's or father's authorization, excluded from the civic status the settlement calls universal. The commitments are installed over their heads, and their identity as wives and daughters is fused with the legal structure that binds them, so exit is not a matter of choosing a different institution but of ceasing to be who the law says they are.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, women_under_civil_code, payer,
    powerless, generational, identity_locked, national).

% Populations of annexed and satellite territories who receive the Code, the tax rolls and conscription at the point of a bayonet. They must validate the new commitments in practice or flee into insurgency. Their exit is trapped by language, armies and local reprisal, and their validation is exactly what the center needs in order to call the settlement universal.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, annexed_department_subjects, payer,
    powerless, biographical, trapped, continental).

% Jacobins, surviving sans-culottes and early socialist critics who argue the settlement betrayed the republic's civic promise by crowning a consul and inventing a new nobility. Their presses are closed, their assemblies barred, their activists deported. Their objection is precisely the one the validation phase is supposed to answer, and they are not admitted to the room where it is answered.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__hybrid_cascade_reading, urban_radical_republicans, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_commitment_installation_mechanism__hybrid_cascade_reading, consular_administrative_apex).
narrative_ontology:fixing_cost_class(state_commitment_installation_mechanism__hybrid_cascade_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Builds a single predictable legal-administrative order over a fragmenting territory: uniform property records, civil-status registration, a professional judiciary, tax assessment without tax farming, and a conscription system capable of raising mass armies. These answer real collective-action problems left by the collapse of the corporate legal order and by revolutionary fragmentation.
% TRANSFER_FUNCTION: Moves jurisdictional authority and revenue upward from seigneurial courts, tax farmers and clerical corporations into the central bureaucracy and the notables who staff it; moves military service, direct taxes and requisitions downward onto the rural population and annexed territories; moves property title from the church and the emigres to purchasers and the state.
% ABSENT_VOICES: Women made perpetual minors by the Code, the enslaved of the colonies whose emancipation was reversed in 1802, and radical republicans without press or assembly would object. They are absent because the settlement's own rules bar them from the institutions where objection would count. Colonial subjects and many annexed populations appear in the record only as administrative objects.
% DISAPPEARANCE_RATIONALE: The prefectural administration, the Civil Code, the civil registry and the fiscal machine did not disappear with Napoleon: the Restoration kept them, and states across Europe and beyond adopted them. If they vanished overnight, property titling, civil status, taxation and adjudication would have to be rebuilt or would fall back into the disorder of 1793 that the settlement was built to end.
% FOUNDING_PROBLEM: After 1789 the corporate legal order that had mediated property, taxation and personal status was destroyed, leaving overlapping jurisdictions, contested titles, unreliable revenue and armed counter-revolution; a state had to be rebuilt on commitments that could hold without the church and nobility as corporate intermediaries.
% FOUNDING_PROBLEM_CORROBORATION: The Restoration monarchy corroborates from outside the original beneficiary set that the problem was real: it repudiated Napoleon while keeping the Code, the prefects, the Concordat and the fiscal administration. Foreign states that adopted the Code (Baden, Naples, the Kingdom of Poland, the Netherlands) attest the same. Critics attest the contrary status: that the legal problem was largely solved by 1804 and what persisted afterwards was the war machine and dynastic ambition, so the founding problem is dead while the arrangement lives. No single seat settles the disagreement.
narrative_ontology:disappearance_verdict(state_commitment_installation_mechanism__hybrid_cascade_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_commitment_installation_mechanism__hybrid_cascade_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_commitment_installation_mechanism__hybrid_cascade_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_commitment_installation_mechanism__hybrid_cascade_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_commitment_installation_mechanism__hybrid_cascade_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_commitment_installation_mechanism__hybrid_cascade_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_commitment_installation_mechanism__hybrid_cascade_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_commitment_installation_mechanism__hybrid_cascade_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently: the claimed type is tangled_rope because the settlement has a real coordination function (civil registry, property titling, professional adjudication) and an asymmetric extraction (conscription, direct taxation, jurisdictional transfers) held in place by active enforcement; the metrics score how heavily each component actually weighed. Extractiveness is substantial (0.62 at the interval's end) but not total: the administrative goods were real and consumed by payers as well as beneficiaries. Suppression (0.74) exceeds extraction because persistence depended less on consent than on censorship, police surveillance, deportation of radicals, oath enforcement and military repression in annexed territories. Theater (0.34) is moderate: plebiscites, the imperial cult and Concordat ceremonies are performative, but the prefectural and judicial machinery was largely functional. Accessibility collapse (0.52) and resistance (0.66) are mid-range because alternatives (the Bourbon restoration, local customary law, republican government, flight into insurgency) never fully disappeared and people used them. The temporal series runs on one shared five-year grid (interval units are years from 1799), so every metric is authored at every examined point; extraction rises with the war, peaks in the imperial crisis, dips in the early Restoration when some exactions were lifted, then climbs again with the post-1820 reaction, and suppression tracks the same arc more sharply.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural, not a disagreement of values. At the apex seat the arrangement computes as coordination: the center set the terms, the periphery returned authority, and the center's exit options are wide because it can rewrite the rules it administers. At the notables' seat it computes as a mixed position: they collect office and secure title, but they must perform the interpretive labor that converts Paris's decrees into something a village will accept, and their exit is constrained because local standing depends on continuing to perform it. At the peasant seat the same structure computes as extraction under a trap: the registry that gives legal identity is the registry that identifies them for conscription, and desertion is the only exit. For the clergy it computes as an identity-locked target position: their vocation is the relationship they cannot leave, and the state required them to bless the settlement that had despoiled them. The engine computes each seat from the declared structural data; nothing here adjudicates which seat's view is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   Directionality is declared through the beneficiary/victim arrays plus exit options rather than computed by hand. The apex and the notables are beneficiaries: what flows to them is authority, revenue and office. Their low directionality is amplified for the apex by arbitrage exit (it can change the rules) and damped for the notables by constrained exit (their benefit is tied to local performance). The peasantry, clergy, women and annexed subjects are victims: conscription, taxes, jurisdictional loss and legal incapacity flow from them. Trapped exit (peasantry, annexed subjects) and identity-locked exit (clergy, women) push them toward the full-target end, because the cost of exit is identity-destroying rather than merely high. Radical republicans are excluded rather than declared: they bear costs without appearing in the beneficiary/victim arrays, and their structural position is that of a suppressed alternative rather than a coordinated party.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two opposite mislabels. Calling the settlement pure extraction would ignore that it solved a real coordination problem and that its administrative goods were consumed by the many, not only the few; the rope component is not a cover story, it is the reason the machine survived its founder. Calling it pure coordination would ignore that the validation phase is uncompensated labor extracted from the periphery and that the gains of that labor return to the center: notables legitimate locally while authority consolidates centrally. The tangled-rope reading holds both, and the omega on whether fringe interpretation genuinely changes outcomes or only relabels them is the hinge: if it only relabels, the rope component is thinner than claimed and the constraint moves toward snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_hybrid_cascade,
    'This constraint instantiates hybrid_cascade_reading of kernel state_commitment_installation_mechanism: does the fringe''s work in stabilizing apex-installed commitments constitute legitimation (the periphery authors durability) or ratification (the periphery only registers a durability the center already produced), and what would endogenous_climb_reading or exogenous_imposition_reading change structurally if adopted?',
    'Comparative cases where the same commitment was installed with strong versus weak fringe participation; if durability tracks fringe participation, legitimation; if it tracks center capacity alone, ratification.',
    'If ratificatory, this reading collapses toward exogenous_imposition_reading and the measured extraction is center-imposed with little periphery authorship; if legitimating, the periphery is an uncompensated author of the order, raising its target-side classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_hybrid_cascade, conceptual, 'Kernel-reading under-determination: legitimation versus ratification in the hybrid cascade.').

omega_variable(
    fringe_interpretation_absorption_depth,
    'When local actors interpret a centrally installed commitment to fit local practice, do they actually change what the commitment requires, or do they change only its vocabulary while enforcement remains central?',
    'Compare local court, diocesan and municipal records against central directives: do local rulings diverge in outcomes, or only in language?',
    'Deep absorption supports the tangled_rope claim (genuine coordination plus asymmetric extraction); shallow relabelling supports snare (the validation phase is theater) and raises the significance of the theater_ratio.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fringe_interpretation_absorption_depth, empirical, 'Whether fringe validation is substantive interpretation or administrative relabelling.').

omega_variable(
    extraction_coordination_separability,
    'Are the administrative coordination functions (civil registry, property titling, adjudication) separable from the fiscal-military extraction (conscription, war taxes) installed alongside them?',
    'Natural experiment in the post-1815 settlements: states that kept the civil order but demilitarized versus states that kept both.',
    'If separable, the extraction is not the price of coordination and the military-fiscal component moves toward snare; if inseparable, part of the measured extraction is coordination cost and the tangled_rope reading is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_coordination_separability, conceptual, 'Whether coordination and extraction are structurally separable or one package.').

omega_variable(
    two_phase_boundary_dating,
    'When does phase one (apex imposition) end and phase two (fringe legitimation) begin, and is the boundary set by the actors'' own accounts or by retrospective durability?',
    'Compare contemporaries'' statements about when the settlement felt stable with historians'' dating from institutional survival.',
    'Alternative datings shift the measurement series (extractiveness and theater) and so change which seats compute as beneficiaries versus targets at each time point.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(two_phase_boundary_dating, empirical, 'Dating the transition between the two adoption phases.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_commitment_installation_mechanism__hybrid_cascade_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(stat_tr_t5, state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 5, 0.26).
narrative_ontology:measurement(stat_tr_t10, state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 10, 0.31).
narrative_ontology:measurement(stat_tr_t15, state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 15, 0.4).
narrative_ontology:measurement(stat_tr_t20, state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(stat_tr_t25, state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 25, 0.3).
narrative_ontology:measurement(stat_tr_t30, state_commitment_installation_mechanism__hybrid_cascade_reading, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_commitment_installation_mechanism__hybrid_cascade_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(stat_be_t5, state_commitment_installation_mechanism__hybrid_cascade_reading, base_extractiveness, 5, 0.5).
narrative_ontology:measurement(stat_be_t10, state_commitment_installation_mechanism__hybrid_cascade_reading, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(stat_be_t15, state_commitment_installation_mechanism__hybrid_cascade_reading, base_extractiveness, 15, 0.64).
narrative_ontology:measurement(stat_be_t20, state_commitment_installation_mechanism__hybrid_cascade_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(stat_be_t25, state_commitment_installation_mechanism__hybrid_cascade_reading, base_extractiveness, 25, 0.55).
narrative_ontology:measurement(stat_be_t30, state_commitment_installation_mechanism__hybrid_cascade_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 0, 0.56).
narrative_ontology:measurement(stat_su_t5, state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 5, 0.63).
narrative_ontology:measurement(stat_su_t10, state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 10, 0.7).
narrative_ontology:measurement(stat_su_t15, state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 15, 0.79).
narrative_ontology:measurement(stat_su_t20, state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(stat_su_t25, state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 25, 0.64).
narrative_ontology:measurement(stat_su_t30, state_commitment_installation_mechanism__hybrid_cascade_reading, suppression_requirement, 30, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_commitment_installation_mechanism__hybrid_cascade_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_commitment_installation_mechanism__hybrid_cascade_reading, endogenous_climb_reading).
narrative_ontology:affects_constraint(state_commitment_installation_mechanism__hybrid_cascade_reading, exogenous_imposition_reading).

% DUAL FORMULATION NOTE:
% Constraint family: state_commitment_installation_mechanism decomposes into hybrid_cascade_reading (this story), endogenous_climb_reading and exogenous_imposition_reading. Each reading authors the same kernel with a different authorizing locus, so their epsilon values are authored separately rather than averaged into one story. Links use the sibling reading ids as given in the kernel context.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
