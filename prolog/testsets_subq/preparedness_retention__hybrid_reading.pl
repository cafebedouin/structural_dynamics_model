% ============================================================================
% CONSTRAINT STORY: preparedness_retention__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_retention__hybrid_reading, []).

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
 *   constraint_id: preparedness_retention__hybrid_reading
 *   human_readable: Stratified Dutch Delta Preparedness Regime
 *   domain: governance/disaster_preparedness
 *
 * SUMMARY:
 *   The Dutch delta is defended by a layered regime that is simultaneously a
 *   real engineering achievement and a social hierarchy of competence.
 *   Rijkswaterstaat and the regional water boards retain genuine hydraulic,
 *   geotechnical, and operational knowledge; the wider society participates
 *   through campaigns, drills, and volunteer structures that increasingly
 *   reassure rather than equip. This story instantiates the hybrid reading of
 *   the preparedness_retention kernel: preparedness is stratified, with
 *   technical competence concentrated in specialized institutions and broader
 *   societal memory becoming ceremonial. The reading predicts that different
 *   seats compute different types for the same arrangement: a functioning
 *   coordination core and a hollowed periphery.
 *
 * KEY AGENTS:
 *   - rijkswaterstaat: Primary agenda setter (institutional/arbitrage) â administers national defenses and holds the technical corps; receives institutional continuity.
 *   - regional_water_boards: Regional administrator and beneficiary (institutional/constrained) â maintains polder defenses and collects taxes, bounded by national standards.
 *   - residents_low_lying_polders: Primary payer and protected population (moderate/constrained) â bears the transfer and the residual risk.
 *   - local_volunteer_preparedness_networks: Payer (powerless/constrained) â would staff the response but holds thin water-specific capacity.
 *   - municipal_crisis_coordinators: Excluded seat (organized/constrained) â would carry breach consequences but sits outside water decisions.
 *   - delta_research_institutes: Analytical observer (organized/analytical) â produces the models; does not administer the system.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_retention__hybrid_reading, 0.64).
domain_priors:suppression_score(preparedness_retention__hybrid_reading, 0.5).
domain_priors:theater_ratio(preparedness_retention__hybrid_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_retention__hybrid_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(preparedness_retention__hybrid_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(preparedness_retention__hybrid_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_retention__hybrid_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(preparedness_retention__hybrid_reading, resistance, 0.28).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_retention__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_retention__hybrid_reading, "Stratified Dutch Delta Preparedness Regime").
narrative_ontology:topic_domain(preparedness_retention__hybrid_reading, "governance/disaster_preparedness").

domain_priors:requires_active_enforcement(preparedness_retention__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_retention__hybrid_reading, '927b37d1-3280-4c13-a61d-1cd4cef7233d').
narrative_ontology:cs_kernel_codification('927b37d1-3280-4c13-a61d-1cd4cef7233d', formalized).
narrative_ontology:cs_authority_grounding('927b37d1-3280-4c13-a61d-1cd4cef7233d', expertise).
narrative_ontology:cs_interpretation_layer_present('927b37d1-3280-4c13-a61d-1cd4cef7233d').
narrative_ontology:cs_reading_relation('927b37d1-3280-4c13-a61d-1cd4cef7233d', preparedness_retention__competence_reading, influences).
narrative_ontology:cs_reading_relation('927b37d1-3280-4c13-a61d-1cd4cef7233d', preparedness_retention__husk_reading, coexists_with).
narrative_ontology:cs_axiom('927b37d1-3280-4c13-a61d-1cd4cef7233d', foundational, competence_retention_is_stratified).
narrative_ontology:cs_axiom_status(competence_retention_is_stratified, holdable).
narrative_ontology:cs_axiom_grounding('927b37d1-3280-4c13-a61d-1cd4cef7233d', competence_retention_is_stratified, empirically_contingent).
narrative_ontology:cs_axiom('927b37d1-3280-4c13-a61d-1cd4cef7233d', secondary, ceremony_sustains_public_consent).
narrative_ontology:cs_axiom_status(ceremony_sustains_public_consent, holdable).
narrative_ontology:cs_axiom_grounding('927b37d1-3280-4c13-a61d-1cd4cef7233d', ceremony_sustains_public_consent, instrumental).
narrative_ontology:cs_reference_frame('927b37d1-3280-4c13-a61d-1cd4cef7233d', stratified_preparedness_norm).
narrative_ontology:cs_drift_state('927b37d1-3280-4c13-a61d-1cd4cef7233d', contemporary_climate_adaptation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('927b37d1-3280-4c13-a61d-1cd4cef7233d', '').
narrative_ontology:cs_kernel_id(preparedness_retention__hybrid_reading, preparedness_retention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_retention__hybrid_reading, rijkswaterstaat).
narrative_ontology:constraint_beneficiary(preparedness_retention__hybrid_reading, regional_water_boards).
narrative_ontology:constraint_victim(preparedness_retention__hybrid_reading, residents_low_lying_polders).
narrative_ontology:constraint_victim(preparedness_retention__hybrid_reading, local_volunteer_preparedness_networks).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(preparedness_retention__hybrid_reading, residents_low_lying_polders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the national water-defense system: sets design and safety standards, commissions and maintains the primary barriers, and staffs the technical corps that carries hydraulic, geotechnical, and crisis-engineering knowledge across generations. It receives the national budget line, the legal mandate, and the international standing that come with being the competent authority. It can reallocate resources and strategy; it cannot exit the water-management function without dissolving itself.
narrative_ontology:constraint_stakeholder(preparedness_retention__hybrid_reading, rijkswaterstaat, agenda_setter,
    institutional, generational, arbitrage, national).

% Regional water authorities with their own tax power and elections, maintaining polder dikes, pumps, and local water levels. They hold real operational and engineering staff, but their standards, funding frameworks, and emergency protocols are set nationally. Election turnout is low and boards have historically been weighted toward landowners and industry. They collect substantial revenue and enjoy secure institutional legitimacy; their autonomy is bounded.
narrative_ontology:constraint_stakeholder(preparedness_retention__hybrid_reading, regional_water_boards, beneficiary,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_retention__hybrid_reading, regional_water_boards, agenda_setter).

% People who live and work behind the defenses, paying water board taxes and receiving protection in return. They are invited to public drills, campaigns, and consultations, but most hold little operative knowledge of what a breach would actually require of them. Moving is constrained by housing, work, and family ties in one of the most densely populated deltas in the world; the protected area is essentially the whole country.
narrative_ontology:constraint_stakeholder(preparedness_retention__hybrid_reading, residents_low_lying_polders, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_retention__hybrid_reading, residents_low_lying_polders, beneficiary).

% Volunteer crisis teams, local fire brigades, and aid organizations that would staff shelters, door-to-door warnings, and evacuation support in an actual flood. Their water-specific competence is thin, their exercises are generic, and their role is increasingly ceremonial support to professionally managed incident response. They can leave at any time; the capacity they represent cannot be rebuilt at will.
narrative_ontology:constraint_stakeholder(preparedness_retention__hybrid_reading, local_volunteer_preparedness_networks, payer,
    powerless, biographical, constrained, local).

% Regional safety organizations responsible for evacuation, crisis communication, and sheltering if a defense fails. They would carry the operational consequences of a breach, but they sit outside the water-defense decision structure, lack deep technical water knowledge, and learn of capacity gaps mainly through exercises. They have argued for stronger distributed preparedness; the standards that matter are set in water institutions they do not control.
narrative_ontology:constraint_stakeholder(preparedness_retention__hybrid_reading, municipal_crisis_coordinators, excluded,
    organized, immediate, constrained, regional).

% Knowledge institutions that build the hydraulic models, climate scenarios, and failure-probability assessments the technical corps relies on. They can see the stratification clearly from their analytical position, but they do not administer the system, and their funding depends partly on the same institutional complex they would study.
narrative_ontology:constraint_stakeholder(preparedness_retention__hybrid_reading, delta_research_institutes, observer,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_retention__hybrid_reading, rijkswaterstaat).
narrative_ontology:fixing_cost_class(preparedness_retention__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a coherent flood-defense regime across a densely populated delta: shared safety standards, tax-financed maintenance of dikes and pumps, a professional corps able to design and repair defenses over generations, and public consent for the land-use restrictions and spending the defenses require.
% TRANSFER_FUNCTION: Moves tax revenue, attention, and epistemic authority from residents and peripheral volunteers toward the specialized water institutions, which convert them into physical defenses and technical knowledge. What flows back to the periphery is reassurance and ceremonial participation rather than operative capability.
% ABSENT_VOICES: Municipal crisis coordinators and local volunteer networks would argue that distributed competence is being hollowed out while they would bear the operational burden of a breach; they sit outside the water-defense decision structure. Future residents, who inherit the single point of failure, have no seat at all.
% DISAPPEARANCE_RATIONALE: The dikes, pumps, standards, and tax-financed maintenance are real arrangements; without them, large parts of the country would be uninhabitable or radically reorganized within a generation. The ceremonial layer is the exception: if it vanished overnight, physical safety would barely change, which is precisely the hybrid reading's claim about stratification.
% FOUNDING_PROBLEM: A low-lying delta society exposed to storm surges and river floods needed coordinated defense: uniform standards, maintained works, and a corps able to act when something fails. The 1953 North Sea flood made the problem undeniable and launched the modern centralized regime.
% FOUNDING_PROBLEM_CORROBORATION: The flood risk is attested independently of the water institutions by KNMI climate scenarios, IPCC assessments, and reinsurance analysis; the 1953 disaster is the historical corroboration of the founding problem. Whether the stratified form is adequate is disputed by external resilience researchers and by the safety regions, not only by the institutions' own beneficiaries.
narrative_ontology:disappearance_verdict(preparedness_retention__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_retention__hybrid_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_retention__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_retention__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_retention__hybrid_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_retention__hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(preparedness_retention__hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(preparedness_retention__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Authored as the hybrid reading of the preparedness_retention kernel. Extractiveness (0.64) reflects a real coordination product with real asymmetric transfer: the delta is protected, and authority, budget, and epistemic standing flow to the specialized institutions while the periphery's operative capacity thins. Suppression (0.50) is structural rather than repressive: there is no practical alternative to the water regime for people living below sea level, and local self-provision has been crowded out. Theater (0.55) is deliberately high for a functioning system: the core is genuinely competent, but the public-facing layer is increasingly reassurance. Accessibility collapse and resistance are moderate: alternatives exist on paper (decentralization, retreat, local retention) but are hard to sustain. The claimed type is tangled_rope because the coordination function and the asymmetric transfer are both real; the metrics are authored independently of the claim, so a seat-level computation returning a husk-like or piton-like profile at the periphery is expected data, not error. All temporal series share one grid (1953, 1968, 1986, 1997, 2010, 2026) so no metric is sampled on a different clock.
 *
 * PERSPECTIVAL GAP:
 *   From the institutional seats the arrangement reads as coordination: standards, works, and a competent corps that actually prevents floods. From the peripheral seats the same arrangement reads as ritual plus dependency: drills that do not build operative skill, taxes that buy protection over which they have little say, and residual risk concentrated on people who cannot easily move. The hybrid reading is precisely this divergence: it predicts that the core seat and the periphery seat compute different types for the same arrangement.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: Rijkswaterstaat and the water boards receive mandate, budget, and institutional continuity, so their directionality sits near the beneficiary end. Victims: residents and volunteer networks bear the transfer and the hollowed capacity, so they sit toward the target end. Delta research institutes occupy the analytical seat with no structural directionality. Municipal crisis coordinators are excluded rather than targeted: they would object but are not in the decision structure that allocates competence. The victim declaration is not a claim that residents are unprotected; it is a claim that the resilience they would need if the core failed is being transferred away from them.
 *
 * MANDATROPHY ANALYSIS:
 *   The kernel question is whether preparedness's mandate has outlived its function. The hybrid reading answers: not at the core (the founding problem is live and climate change raises it), but yes at the periphery (the ceremonial layer persists by institutional habit and reassurance value). Classifying the whole arrangement as husk would erase real retained competence; classifying it as rope would erase the asymmetric transfer and the single point of failure. Tangled rope keeps both. Seat-level computation is expected to return a piton-like profile for the volunteer seat and a rope-like profile for the core: that divergence is the hybrid reading's signature, not noise.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the hybrid reading of kernel preparedness_retention: is competence retention genuinely stratified between a competent core and a ceremonial periphery, or does one sibling reading describe the whole system?',
    'Layer-resolved competence audits: certification, simulation, and failure-investigation records for core technical staff, compared against evaluated outcomes of public drills, volunteer exercises, and municipal crisis exercises.',
    'If the core is also ceremonial, the kernel resolves toward the husk reading; if the periphery retains operative capacity, it resolves toward the competence reading. The hybrid reading holds only if retention is genuinely stratified.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Layer location of competence retention across the preparedness system.').

omega_variable(
    single_point_of_failure_tradeoff,
    'How much distributed resilience is lost by concentrating competence in a small set of specialized institutions, and does that concentration increase catastrophic tail risk?',
    'Stress tests that assume partial failure of central institutions, international comparison of centralized and distributed preparedness regimes, and compound-event scenario analysis under sea-level rise.',
    'If tail risk rises materially, the transfer from distributed resilience is severe and the arrangement leans extraction-dominant; if central expertise is the only feasible way to manage compound delta floods, the coordination function dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(single_point_of_failure_tradeoff, empirical, 'Resilience cost of centralized expertise.').

omega_variable(
    ceremony_legitimacy_function,
    'Is the ceremonial layer empty theater, or does it perform real legitimacy work such as sustaining tax compliance, consent for dike reinforcement, and evacuation intentions?',
    'Correlate participation in drills and public communication with tax compliance, consent for reinforcement projects, and stated evacuation compliance.',
    'If legitimacy work is real, the theater_ratio overstates dysfunction and the coordination side of the arrangement is stronger; if not, the ceremonial layer is closer to a pure husk.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ceremony_legitimacy_function, empirical, 'Whether ceremonial participation has a real function.').

omega_variable(
    water_board_democratic_capture,
    'Do the water boards genuinely represent residents, or are they captured by technical, agricultural, and industrial interests?',
    'Analysis of water board election turnout, seat composition, tax incidence, and spending priorities compared with residents'' stated preferences.',
    'If captured, the beneficiary seats'' claim to democratic legitimacy weakens and the residents'' target position strengthens; if representative, the beneficiary structure is more genuinely coordinated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(water_board_democratic_capture, empirical, 'Democratic quality of the water board seat.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_retention__hybrid_reading, 1953, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t1953, preparedness_retention__hybrid_reading, theater_ratio, 1953, 0.1).
narrative_ontology:measurement(prep_tr_t1968, preparedness_retention__hybrid_reading, theater_ratio, 1968, 0.16).
narrative_ontology:measurement(prep_tr_t1986, preparedness_retention__hybrid_reading, theater_ratio, 1986, 0.25).
narrative_ontology:measurement(prep_tr_t1997, preparedness_retention__hybrid_reading, theater_ratio, 1997, 0.34).
narrative_ontology:measurement(prep_tr_t2010, preparedness_retention__hybrid_reading, theater_ratio, 2010, 0.46).
narrative_ontology:measurement(prep_tr_t2026, preparedness_retention__hybrid_reading, theater_ratio, 2026, 0.55).

% Extraction over time
narrative_ontology:measurement(prep_be_t1953, preparedness_retention__hybrid_reading, base_extractiveness, 1953, 0.38).
narrative_ontology:measurement(prep_be_t1968, preparedness_retention__hybrid_reading, base_extractiveness, 1968, 0.46).
narrative_ontology:measurement(prep_be_t1986, preparedness_retention__hybrid_reading, base_extractiveness, 1986, 0.53).
narrative_ontology:measurement(prep_be_t1997, preparedness_retention__hybrid_reading, base_extractiveness, 1997, 0.58).
narrative_ontology:measurement(prep_be_t2010, preparedness_retention__hybrid_reading, base_extractiveness, 2010, 0.61).
narrative_ontology:measurement(prep_be_t2026, preparedness_retention__hybrid_reading, base_extractiveness, 2026, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t1953, preparedness_retention__hybrid_reading, suppression_requirement, 1953, 0.15).
narrative_ontology:measurement(prep_su_t1968, preparedness_retention__hybrid_reading, suppression_requirement, 1968, 0.24).
narrative_ontology:measurement(prep_su_t1986, preparedness_retention__hybrid_reading, suppression_requirement, 1986, 0.32).
narrative_ontology:measurement(prep_su_t1997, preparedness_retention__hybrid_reading, suppression_requirement, 1997, 0.39).
narrative_ontology:measurement(prep_su_t2010, preparedness_retention__hybrid_reading, suppression_requirement, 2010, 0.45).
narrative_ontology:measurement(prep_su_t2026, preparedness_retention__hybrid_reading, suppression_requirement, 2026, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_retention__hybrid_reading, identity_coordination).
narrative_ontology:affects_constraint(preparedness_retention__hybrid_reading, preparedness_retention__husk_reading).
narrative_ontology:affects_constraint(preparedness_retention__hybrid_reading, preparedness_retention__competence_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel preparedness_retention: the competence reading (drills preserve operational capacity), the husk reading (drills are memorial performance), and this hybrid reading (retention is stratified: competent core, ceremonial periphery). The readings share a referent but differ in where they locate retention, so they carry different extractiveness and different victim sets; they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
