% ============================================================================
% CONSTRAINT STORY: stone_land_use_rule__commemorative_husk
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_stone_land_use_rule__commemorative_husk, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: stone_land_use_rule__commemorative_husk
 *   human_readable: Tide-Line Warning Stone Administered as Memorial (Commemorative Husk)
 *   domain: disaster_anthropology/institutional_memory/land_use_governance
 *
 * SUMMARY:
 *   A tide-line warning stone stands above a harbor settlement. It was raised
 *   after an inundation killed people who had built below a certain
 *   elevation, and for a generation it worked as a rule: houses were sited
 *   above it and daily spatial practice enforced it. It is now a protected
 *   heritage object. The municipality conserves it, holds an annual ceremony
 *   at it, and interprets it on a plaque; the permitting office has no
 *   tide-line condition and approves construction below it. The waterfront
 *   has been built out toward the harbor, the stone has been fenced for
 *   conservation, and the ceremony's reception is sponsored by developers
 *   whose buildings stand within sight of the warning. This story is the
 *   commemorative_husk reading of the stone_land_use_rule kernel: the stone
 *   is a memorial artifact, the warning has decayed into a symbolic gesture
 *   without behavioral force, and land-use decisions are independent of the
 *   stone's location. Metrics are authored for the standing arrangement under
 *   this reading, not for the reading's endorsed alternative.
 *
 * KEY AGENTS:
 *   - municipal_government: agenda setter (institutional/constrained) - administers the memorial and the permit regime in separate departments
 *   - waterfront_property_owners: beneficiary (powerful/arbitrage) - hold buildable title below the line
 *   - waterfront_developers: beneficiary (powerful/mobile) - capitalize the below-line buildout, sponsor the ceremony
 *   - heritage_tourism_operators: beneficiary (organized/constrained) - sell the memorial's meaning
 *   - tide_zone_residents: payer (powerless/constrained) - carry the residual risk
 *   - descendants_of_flood_victims: payer (moderate/identity_locked) - carry the memorial's obligation and its trivialization
 *   - future_tide_zone_occupants: excluded (powerless/trapped) - will be below the line at the next event, not yet a party
 *   - national_disaster_agency: observer (institutional/analytical) - models the hazard, holds no land-use competence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(stone_land_use_rule__commemorative_husk, 0.62).
domain_priors:suppression_score(stone_land_use_rule__commemorative_husk, 0.44).
domain_priors:theater_ratio(stone_land_use_rule__commemorative_husk, 0.72).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(stone_land_use_rule__commemorative_husk, extractiveness, 0.62).
narrative_ontology:constraint_metric(stone_land_use_rule__commemorative_husk, suppression_requirement, 0.44).
narrative_ontology:constraint_metric(stone_land_use_rule__commemorative_husk, theater_ratio, 0.72).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(stone_land_use_rule__commemorative_husk, accessibility_collapse, 0.32).
narrative_ontology:constraint_metric(stone_land_use_rule__commemorative_husk, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(stone_land_use_rule__commemorative_husk, piton).
narrative_ontology:human_readable(stone_land_use_rule__commemorative_husk, "Tide-Line Warning Stone Administered as Memorial (Commemorative Husk)").
narrative_ontology:topic_domain(stone_land_use_rule__commemorative_husk, "disaster_anthropology/institutional_memory/land_use_governance").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(stone_land_use_rule__commemorative_husk, 'a4767d8d-9ce2-4019-a54d-1a814ed374e4').
narrative_ontology:cs_kernel_codification('a4767d8d-9ce2-4019-a54d-1a814ed374e4', fixed_text).
narrative_ontology:cs_authority_grounding('a4767d8d-9ce2-4019-a54d-1a814ed374e4', lineage).
narrative_ontology:cs_interpretation_layer_present('a4767d8d-9ce2-4019-a54d-1a814ed374e4').
narrative_ontology:cs_reading_relation('a4767d8d-9ce2-4019-a54d-1a814ed374e4', stone_land_use_rule__behavioral_competence, influences).
narrative_ontology:cs_axiom('a4767d8d-9ce2-4019-a54d-1a814ed374e4', foundational, memorial_office_supersedes_regulatory_office).
narrative_ontology:cs_axiom_status(memorial_office_supersedes_regulatory_office, holdable).
narrative_ontology:cs_axiom_grounding('a4767d8d-9ce2-4019-a54d-1a814ed374e4', memorial_office_supersedes_regulatory_office, conventional).
narrative_ontology:cs_axiom('a4767d8d-9ce2-4019-a54d-1a814ed374e4', foundational, engineering_standards_govern_siting_not_stone_markers).
narrative_ontology:cs_axiom_status(engineering_standards_govern_siting_not_stone_markers, holdable).
narrative_ontology:cs_axiom_grounding('a4767d8d-9ce2-4019-a54d-1a814ed374e4', engineering_standards_govern_siting_not_stone_markers, instrumental).
narrative_ontology:cs_reference_frame('a4767d8d-9ce2-4019-a54d-1a814ed374e4', memorial_continuity).
narrative_ontology:cs_drift_state('a4767d8d-9ce2-4019-a54d-1a814ed374e4', contemporary_heritage_tourism, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a4767d8d-9ce2-4019-a54d-1a814ed374e4', '').
narrative_ontology:cs_kernel_id(stone_land_use_rule__commemorative_husk, stone_land_use_rule).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(stone_land_use_rule__commemorative_husk, waterfront_property_owners).
narrative_ontology:constraint_beneficiary(stone_land_use_rule__commemorative_husk, waterfront_developers).
narrative_ontology:constraint_beneficiary(stone_land_use_rule__commemorative_husk, heritage_tourism_operators).
narrative_ontology:constraint_victim(stone_land_use_rule__commemorative_husk, tide_zone_residents).
narrative_ontology:constraint_victim(stone_land_use_rule__commemorative_husk, descendants_of_flood_victims).
narrative_ontology:constraint_vindicates(stone_land_use_rule__commemorative_husk, commemoration_as_sufficient_mitigation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the stone through its heritage department (conservation, annual ceremony, interpretive plaque) and administers the ground below the line through its permitting department (variances, harbor infrastructure, waterfront promotion). The two departments share no rule: the heritage file describes a protected monument, the permit file contains no tide-line condition. It collects the fiscal benefit of waterfront development and would bear the political cost of re-imposing a line, which is why it administers the memorial instead.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, municipal_government, agenda_setter,
    institutional, generational, constrained, local).

% Hold titled parcels below the stone line whose value rests on continued buildability and on the harbor view. They organize at council hearings whenever a hazard-line condition is proposed, and their holdings are the collateral behind the town's tax base. Their exit is easy: they can sell at a price the permissive regime supports.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, waterfront_property_owners, beneficiary,
    powerful, biographical, arbitrage, local).

% Build and sell below the line on the assumption that the stone is not a permit condition. They fund the promenade and sponsor the reception after the ceremony. Their capital is mobile: if a line were imposed they would build elsewhere in the region, and the town would lose the investment, which is the bargaining fact they rely on.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, waterfront_developers, beneficiary,
    powerful, biographical, mobile, regional).

% Run the guided walks, the museum display, and the ceremony logistics; the stone's commemorative identity is their product. They are invested in the stone meaning a memorial rather than a rule, since a live prohibition would make the site a regulatory object instead of a visitor attraction.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, heritage_tourism_operators, beneficiary,
    organized, biographical, constrained, regional).

% Live below the line in older stock, many as renters, some as fishers and harbor service workers. They carry the inundation risk the stone once warned about, have no seat at the ceremony, and cannot move upslope because the upslope market is priced to the waterfront view. Nothing legally keeps them there; housing cost does.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, tide_zone_residents, payer,
    powerless, biographical, constrained, local).

% Carry the family memory of the inundation and the obligation to keep the stone meaningful: the memorial is where their dead are addressed, and walking away would be abandoning them. A minority argues at every ceremony that the inscription should be read again as a rule, and is thanked and not answered.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, descendants_of_flood_victims, payer,
    moderate, generational, identity_locked, local).

% Will be living in the same footprint at the next inundation. They have no standing at today's hearings because they do not yet exist as parties, and their interest is represented, if at all, by advisory hazard maps the permit office is not obliged to apply. If they could be seated they would object to the husk loudly and to no one's surprise.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, future_tide_zone_occupants, excluded,
    powerless, generational, trapped, local).

% Produces inundation modeling and post-event reviews. It treats the stone as cultural property and the tide line as a modeled surface, not as a stone. It can recommend, but land use is a local competence, so its reviews document exactly the risk the husk leaves unaddressed.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__commemorative_husk, national_disaster_agency, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(stone_land_use_rule__commemorative_husk, diffuse).
narrative_ontology:fixing_cost_class(stone_land_use_rule__commemorative_husk, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits a shared memory of the inundation: it gives mourning a public object, gives the town a continuity narrative, and keeps a hazard datum physically legible at the place where the water reached. It also coordinates the ceremony, the school visits, and the tourism that depends on them.
% TRANSFER_FUNCTION: Moves the authority of the warning into ceremonial legitimacy. Public money and attention flow to commemoration; buildable land below the line flows to private owners and to the municipal tax base; inundation risk flows to the people who live below the line. Gratitude and identity flow back to the town from the ceremony.
% ABSENT_VOICES: The people who will occupy the tide zone at the next event have no seat: they do not yet exist as parties, and their interest is carried only by advisory hazard maps. The renters who are there now are weakly organized and rarely speak at hearings. The stone's own warning is absent from the permit file. A minority of descendants objects at each ceremony and is thanked and not answered.
% DISAPPEARANCE_RATIONALE: The land-use pattern would not change at all: the stone is already not a permit condition, and construction below the line would continue. What would rearrange is the commemorative world: the ceremony would lose its object, the tourism product its centerpiece, and the descendants the one public surface on which their dead are addressed and the warning is legible. That asymmetry is the husk: the memorial carries the entire dependence, and the rule carries none.
% FOUNDING_PROBLEM: The settlement was inundated and people died below a certain elevation. The community needed a durable, transmissible rule that would keep building above the line across generations without depending on anyone remembering why.
% FOUNDING_PROBLEM_CORROBORATION: The historical event is attested outside the beneficiary set by the disaster record, the memorial names, and the sediment deposits, and the hazard itself by the national disaster agency's inundation modeling. That the problem is still live is corroborated by the descendants and the tide-zone residents; the waterfront owners and tourism operators attest that it is solved by the seawall. The municipality attests both, in different documents filed by different departments.
narrative_ontology:disappearance_verdict(stone_land_use_rule__commemorative_husk, world_rearranges).
narrative_ontology:founding_problem_status(stone_land_use_rule__commemorative_husk, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(stone_land_use_rule__commemorative_husk, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(stone_land_use_rule__commemorative_husk, 'none', 1).
narrative_ontology:epsilon_provenance(stone_land_use_rule__commemorative_husk, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(stone_land_use_rule__commemorative_husk_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(stone_land_use_rule__commemorative_husk, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(stone_land_use_rule__commemorative_husk_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62: the arrangement moves real value (buildable land, legitimacy, public money) while concentrating inundation risk on the people least able to leave. Suppression is 0.44 rather than higher because nothing legally keeps anyone below the line - the pressure is housing cost and the social cost of objecting to a memorial, not coercion. Theater is 0.72: ceremony, conservation, and interpretation are elaborate relative to any behavioral effect the stone still has. Accessibility collapse is low (0.32) because higher ground is physically available and the rule could be re-imposed administratively - the husk is a choice, not a necessity. Resistance is 0.38: a minority of descendants and some residents argue at each ceremony for reading the stone as a rule again. The claim is piton (the function has atrophied, the institution persists by inertia and ritual); the metrics are authored independently, and if the engine reads the substantial extraction as tangled_rope or snare, that divergence is the measurement. No suppression_requirement series is authored: the two suppression mechanisms - legal-normative enforcement of the old rule, which fell, and economic lock-in of the tide zone, which rose - move in opposite directions, and a single series would be dishonest; the scalar 0.44 names the end state.
 *
 * PERSPECTIVAL GAP:
 *   From the heritage department's seat the stone is a protected monument and the ceremony is care: nothing is being taken from anyone. From the tide-zone residents' seat the same object is a permission: the town remembers publicly and builds privately, and the risk stays where it was. From the descendants' seat the ceremony is fidelity or desecration depending on whether the inscription is read as a rule or as a memory. From the developers' seat the stone is a benign civic amenity that raises the value of the harbor frontage. The engine computes these seats from the structural data; this story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for the seats that collect from the arrangement: property owners (land value protected by the absence of a permit condition), developers (mobile capital that would go elsewhere if a line were imposed), and tourism operators (the memorial is their product). Victims are declared for the seats that bear its costs: tide-zone residents (physical risk, constrained by housing cost) and descendants (the obligation to keep the memorial meaningful, which they cannot exit). Because the descendants are identity_locked, the derivation should place them nearer the full-target end than their moderate power alone would suggest. The municipality is an agenda setter that is neither declared beneficiary nor victim: it collects fiscal benefit and bears political cost, and it is the one seat that could change the arrangement. No directionality override is authored - the beneficiary/victim declarations carry the structural information, and an institutional-power override would smear across the disaster agency, which is a genuine analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to keep building above the line. What remains is the memorial. The classification question is whether that residue is coordination (a community's memory is a real public good) or extraction wearing coordination's clothes (the memorial licenses what the rule forbade). The piton reading says the function has atrophied, no one profits enough to maintain it except by inertia, and no one is hurt enough to fix it. The omega on gain capture is where that reading could fail: if hedonic comparison shows below-line owners capture most of the transfer, the honest type is snare or tangled_rope, not piton. The genealogy is not a zombie case - the founding problem is still live (the hazard remains), so this is an institution whose mandate is live and whose enforcement is gone, which is mandatrophy in the strict sense rather than a dead mandate propped up theatrically.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commemorative_husk,
    'Is the stone a live land-use prohibition whose daily spatial practice enforces compliance, or a memorial whose warning has decayed into a symbolic gesture?',
    'Reconstruct siting decisions below the stone line over the last century from permit records and building footprints, compare them with the stone''s elevation, and interview residents and builders about whether the stone enters a siting decision at all.',
    'If the stone still shapes siting, this constraint instantiates the behavioral_competence reading with low extraction and high suppression; if siting is independent of the stone, the commemorative_husk reading applies with high extraction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commemorative_husk, conceptual, 'Which reading of the stone_land_use_rule kernel is instantiated by this arrangement.').

omega_variable(
    decay_mechanism_forgetting_vs_reinterpretation,
    'Did the warning decay through generational forgetting, or through deliberate reinterpretation of the stone as a heritage object administered by preservation institutions?',
    'Archival review of designation records and municipal minutes showing when the stone passed from the building department''s jurisdiction to the heritage department''s, plus oral histories from both departments and from descendants.',
    'Reinterpretation would mean the husk is an administratively produced outcome (an agenda setter''s choice) rather than an inevitable drift, which raises the political component of the fixing cost and supports a snare-flavored rather than piton-flavored read.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(decay_mechanism_forgetting_vs_reinterpretation, empirical, 'Whether the husk resulted from forgetting or from administrative reframing.').

omega_variable(
    hazard_line_recoverability,
    'Could the behavioral rule be re-imposed today without displacing the people it would protect?',
    'Model a re-imposed line against current occupancy and tenure: how many residents would be forced out, how many would gain protection, and what compensation would cost relative to avoided loss.',
    'If re-imposition would displace the poor before it protects them, part of the husk''s extraction is unavoidable transition cost rather than capture; if not, the husk is a choice and the extraction is capture.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hazard_line_recoverability, empirical, 'Whether restoring the rule would protect or displace the people below the line.').

omega_variable(
    suppression_source_economic_or_normative,
    'Is the pressure that keeps people in the tide zone primarily economic (housing cost, livelihoods) or normative (commemoration making dissent look like disrespect for the dead)?',
    'Compare exit behavior across tenure groups after housing-cost shocks, and interview dissenters about the social cost of objecting to the memorial.',
    'If normative, the suppression persists after the economic constraint is removed and the measured suppression understates effective suppression; if economic, relocation policy addresses it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_source_economic_or_normative, empirical, 'Economic versus normative source of the pressure holding the arrangement in place.').

omega_variable(
    gain_capture_diffuse_or_concentrated,
    'Do the material gains of the husk accrue to one identifiable seat, or diffuse across owners, developers, tourism, and the municipal tax base?',
    'Hedonic comparison of below-line and above-line parcels, tourism revenue accounting, and municipal tax records.',
    'If a single seat captures most of the gain, the receipt surface should name it and the constraint reads as a snare rather than a piton; if the gains are split, the piton reading with a prohibitive fixing cost holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_capture_diffuse_or_concentrated, empirical, 'Whether the extraction is captured by one seat or diffuse.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(stone_land_use_rule__commemorative_husk, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ston_tr_t0, stone_land_use_rule__commemorative_husk, theater_ratio, 0, 0.08).
narrative_ontology:measurement(ston_tr_t20, stone_land_use_rule__commemorative_husk, theater_ratio, 20, 0.12).
narrative_ontology:measurement(ston_tr_t40, stone_land_use_rule__commemorative_husk, theater_ratio, 40, 0.26).
narrative_ontology:measurement(ston_tr_t60, stone_land_use_rule__commemorative_husk, theater_ratio, 60, 0.42).
narrative_ontology:measurement(ston_tr_t80, stone_land_use_rule__commemorative_husk, theater_ratio, 80, 0.58).
narrative_ontology:measurement(ston_tr_t100, stone_land_use_rule__commemorative_husk, theater_ratio, 100, 0.67).
narrative_ontology:measurement(ston_tr_t120, stone_land_use_rule__commemorative_husk, theater_ratio, 120, 0.72).

% Extraction over time
narrative_ontology:measurement(ston_be_t0, stone_land_use_rule__commemorative_husk, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(ston_be_t20, stone_land_use_rule__commemorative_husk, base_extractiveness, 20, 0.18).
narrative_ontology:measurement(ston_be_t40, stone_land_use_rule__commemorative_husk, base_extractiveness, 40, 0.3).
narrative_ontology:measurement(ston_be_t60, stone_land_use_rule__commemorative_husk, base_extractiveness, 60, 0.44).
narrative_ontology:measurement(ston_be_t80, stone_land_use_rule__commemorative_husk, base_extractiveness, 80, 0.54).
narrative_ontology:measurement(ston_be_t100, stone_land_use_rule__commemorative_husk, base_extractiveness, 100, 0.59).
narrative_ontology:measurement(ston_be_t120, stone_land_use_rule__commemorative_husk, base_extractiveness, 120, 0.62).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(stone_land_use_rule__commemorative_husk, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(stone_land_use_rule__commemorative_husk, identity_coordination).
narrative_ontology:affects_constraint(stone_land_use_rule__commemorative_husk, stone_land_use_rule__behavioral_competence).

% DUAL FORMULATION NOTE:
% Constraint family for the kernel stone_land_use_rule. This story is the commemorative_husk reading (stone as memorial, no land-use force, high extraction from risk transfer). The sibling stone_land_use_rule__behavioral_competence is the reading in which the stone is a live prohibition enforced by daily spatial practice. They are separate constraints because their epsilons differ widely under the same referent; linking them lets contamination analysis trace how heritage designation of the stone affects the viability of the behavioral reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
