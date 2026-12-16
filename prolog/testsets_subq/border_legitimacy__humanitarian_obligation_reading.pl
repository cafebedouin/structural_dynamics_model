% ============================================================================
% CONSTRAINT STORY: border_legitimacy__humanitarian_obligation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_legitimacy__humanitarian_obligation_reading, []).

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
 *   constraint_id: border_legitimacy__humanitarian_obligation_reading
 *   human_readable: Humanitarian Admission Obligation Bounded by the Refugee/Economic-Migrant Distinction
 *   domain: international_law/migration/political_philosophy
 *
 * SUMMARY:
 *   The arrangement this story measures is the international
 *   refugee-protection regime as it operates: the 1951 Convention and 1967
 *   Protocol, non-refoulement, domestic asylum procedures, hosting and
 *   encampment in front-line states, resettlement and externalization, and
 *   the enforcement machinery that keeps people outside the persecution
 *   definition from entering the protection channel. The
 *   humanitarian-obligation reading of the border_legitimacy kernel holds
 *   that states owe admission to those fleeing persecution or disaster but
 *   not to general economic migrants. It is ONE reading of that kernel: the
 *   sovereignty reading grounds border authority in territorial right and
 *   treats the admission duty as a self-imposed exception, while the
 *   freedom-of-movement reading rejects the refugee/economic distinction as
 *   an arbitrary ranking among movers. Per the Îµ-invariance principle the
 *   referent of Îµ is the standing arrangement under contest as this reading
 *   sees it, not the arrangement this reading would prefer. The claimed type
 *   is tangled_rope: the protection function is genuine (non-refoulement
 *   really does keep people from being returned to their persecutors) and the
 *   same structure runs a classification that extracts from the excluded and
 *   from the protected. Metrics are authored descriptively and are not tuned
 *   to the claim.
 *
 * KEY AGENTS:
 *   - asylum_destination_states: Primary beneficiary (institutional/arbitrage) â write the definition and procedure, capture the selectivity gains, and can shift among admission, externalization, and interpretive withdrawal.
 *   - refugee_host_states: Payer (institutional/constrained) â host the large majority of refugees with restricted rights and limited financing, and cannot exit the geography.
 *   - international_protection_agencies: Agenda-setter and secondary beneficiary (institutional/mobile) â administer determination, camps, and resettlement, and depend on the regime's continuation for mandate and funding.
 *   - recognized_refugees: Beneficiary and secondary payer (powerless/constrained) â protected from return, often confined to protracted dependency.
 *   - excluded_economic_migrants: Payer (powerless/trapped) â outside the definition, facing detention, deportation, or exploitable irregular status.
 *   - climate_displaced_persons: Excluded (powerless/trapped) â displaced by disaster rather than persecution and legally unclassifiable under the arrangement.
 *   - destination_resident_publics: Beneficiary and secondary payer (organized/constrained) â receive labor, culture, and moral standing while bearing fiscal and adjustment costs that states manage by deterring.
 *   - migration_rights_scholars_and_litigants: Analytical observer (analytical/analytical) â document and litigate the distinction's arbitrariness without the power to reclassify.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_legitimacy__humanitarian_obligation_reading, 0.55).
domain_priors:suppression_score(border_legitimacy__humanitarian_obligation_reading, 0.72).
domain_priors:theater_ratio(border_legitimacy__humanitarian_obligation_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_legitimacy__humanitarian_obligation_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(border_legitimacy__humanitarian_obligation_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(border_legitimacy__humanitarian_obligation_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_legitimacy__humanitarian_obligation_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(border_legitimacy__humanitarian_obligation_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_legitimacy__humanitarian_obligation_reading, tangled_rope).
narrative_ontology:human_readable(border_legitimacy__humanitarian_obligation_reading, "Humanitarian Admission Obligation Bounded by the Refugee/Economic-Migrant Distinction").
narrative_ontology:topic_domain(border_legitimacy__humanitarian_obligation_reading, "international_law/migration/political_philosophy").

domain_priors:requires_active_enforcement(border_legitimacy__humanitarian_obligation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_legitimacy__humanitarian_obligation_reading, '72ef1d4d-fae2-4ba8-8f85-6110e3b80e20').
narrative_ontology:cs_kernel_codification('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', fixed_text).
narrative_ontology:cs_authority_grounding('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', lineage).
narrative_ontology:cs_interpretation_layer_present('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20').
narrative_ontology:cs_reading_relation('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', border_legitimacy__sovereignty_reading, influences).
narrative_ontology:cs_reading_relation('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', border_legitimacy__freedom_of_movement_reading, coexists_with).
narrative_ontology:cs_axiom('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', foundational, persecution_based_admission_is_categorical_duty).
narrative_ontology:cs_axiom_status(persecution_based_admission_is_categorical_duty, holdable).
narrative_ontology:cs_axiom_grounding('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', persecution_based_admission_is_categorical_duty, deontological).
narrative_ontology:cs_axiom('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', foundational, economic_migrant_exclusion_within_state_discretion).
narrative_ontology:cs_axiom_status(economic_migrant_exclusion_within_state_discretion, holdable).
narrative_ontology:cs_axiom_grounding('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', economic_migrant_exclusion_within_state_discretion, conventional).
narrative_ontology:cs_reference_frame('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', categorical_protection_floor).
narrative_ontology:cs_drift_state('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', contemporary_externalization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('72ef1d4d-fae2-4ba8-8f85-6110e3b80e20', '').
narrative_ontology:cs_kernel_id(border_legitimacy__humanitarian_obligation_reading, border_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_legitimacy__humanitarian_obligation_reading, asylum_destination_states).
narrative_ontology:constraint_beneficiary(border_legitimacy__humanitarian_obligation_reading, international_protection_agencies).
narrative_ontology:constraint_beneficiary(border_legitimacy__humanitarian_obligation_reading, recognized_refugees).
narrative_ontology:constraint_beneficiary(border_legitimacy__humanitarian_obligation_reading, destination_resident_publics).
narrative_ontology:constraint_victim(border_legitimacy__humanitarian_obligation_reading, excluded_economic_migrants).
narrative_ontology:constraint_victim(border_legitimacy__humanitarian_obligation_reading, climate_displaced_persons).
narrative_ontology:constraint_victim(border_legitimacy__humanitarian_obligation_reading, recognized_refugees).
narrative_ontology:constraint_victim(border_legitimacy__humanitarian_obligation_reading, refugee_host_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(border_legitimacy__humanitarian_obligation_reading, destination_resident_publics).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the refugee definition, run status determination, and decide how much deterrence, detention, and externalized processing to deploy. They can honor the obligation by admitting a small quota, move processing to a third state, or narrow their own interpretation; the selectivity of the arrangement is theirs to set. They collect the humanitarian standing, the labor of those admitted, and the sovereign discretion the distinction preserves.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, asylum_destination_states, agenda_setter,
    institutional, generational, arbitrage, global).

% The states nearest to conflict are expected to keep borders open and host the large majority of refugees, most with restricted work rights and movement and many in long-term camps, while receiving a fraction of the financing. Closing the border breaches the obligation; keeping it open draws on their land, services, and political stability. They can negotiate and protest in international fora, but they cannot leave the geography.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, refugee_host_states, payer,
    institutional, generational, constrained, regional).

% UNHCR and implementing NGOs run registration, determination support, camps, resettlement referrals, and the interpretive guidance that stabilizes the definition. Their mandate, funding, and staff depend on the arrangement continuing, and they are the seat that documents the gap between needs and durable solutions. They can shift advocacy and operations between states but cannot abandon the mandate.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, international_protection_agencies, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__humanitarian_obligation_reading, international_protection_agencies, beneficiary).

% Receive legal protection against return, but often spend years or decades without work rights, citizenship, or freedom of movement, dependent on rations or a camp economy. A small share reach resettlement or local integration; most remain in protraction. Their status shields them from the persecutor and binds them to the protector.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, recognized_refugees, beneficiary,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__humanitarian_obligation_reading, recognized_refugees, payer).

% Move for work, debt, family, or a mixture of reasons that often overlaps with persecution but does not fit the definition. They meet visa refusals, detention, deportation, and, when they stay, an irregular status with little labor protection. Their exclusion is the other half of the arrangement; they carry its costs and have no legal forum in which to contest their classification.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, excluded_economic_migrants, payer,
    powerless, biographical, trapped, global).

% Flee drought, sea-level rise, or sudden disaster. They hold no recognized status under a definition requiring persecution on a Convention ground, and are routinely treated as economic migrants and returned. They would argue that the disaster half of the declared obligation exists in rhetoric but not in institutions, and they are absent from the treaty forum that fixes the categories.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, climate_displaced_persons, excluded,
    powerless, biographical, trapped, global).

% Receive the labor, cultural goods, and humanitarian self-image of managed intake, while bearing fiscal costs and the adjustment friction that politicians attribute to that intake. Their preferences arrive through elections, which makes them the seat whose perceptions destination states are managing when they deter.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, destination_resident_publics, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__humanitarian_obligation_reading, destination_resident_publics, payer).

% Study, litigate, and advocate over the scope of the admission duty, the treatment of the excluded class, and the gap for disaster displacement. They can move freely across cases and jurisdictions but cannot reclassify anyone alone; their work is the main place where the distinction's arbitrariness is documented.
narrative_ontology:constraint_stakeholder(border_legitimacy__humanitarian_obligation_reading, migration_rights_scholars_and_litigants, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_legitimacy__humanitarian_obligation_reading, asylum_destination_states).
narrative_ontology:fixing_cost_class(border_legitimacy__humanitarian_obligation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common legal floor against return and a division of responsibility so that people fleeing persecution have a designated protector rather than no state willing to protect them, and coordinates the financing, registration, and camp administration that keep people alive in the interval.
% TRANSFER_FUNCTION: Moves safety and legal status to the share of displaced people who fit the persecution definition; moves the costs of exclusion (detention, deportation, exploitable irregular status) onto those outside it; and moves the costs of hosting onto front-line states, while discretion over the classification stays with destination states.
% ABSENT_VOICES: Excluded economic migrants and climate-displaced persons have no seat where the definition is written; they would argue that the line does not track their reasons for moving and is drawn narrowly by the states that gain from drawing it narrowly. Source-state governments, smuggling networks, stateless persons, and future displaced whose claims the current categories cannot express are likewise outside the conversation.
% DISAPPEARANCE_RATIONALE: If non-refoulement and its machinery vanished overnight, millions of encamped refugees would face return, statelessness, or onward irregular movement; destination states would lose the sorting frame that lets them admit selectively; front-line hosts would be left with open-ended settlement or mass detention; and the protection agencies would have no mandate. Ad hoc bilateral bargains and far larger irregular flows would replace the admission duty, so arrangements would visibly reorganize.
% FOUNDING_PROBLEM: After the Second World War, displaced and stateless people had no state willing to protect them, and the 1930s had shown that consular visa control could shut out people fleeing persecution. The 1951 Convention was built to give them a legal floor against return and to divide responsibility among states.
% FOUNDING_PROBLEM_CORROBORATION: The original problem is attested by the treaty parties, UNHCR's mandate, and the historical record of the 1930s visa regime, all from outside any current beneficiary. Its persistence is attested by UNHCR operational data on Syria, Ukraine, Sudan, Myanmar, and Afghanistan and by the front-line host states that receive the caseload. The disputed part is the boundary: destination-state governments attest that the persecution definition is being stretched beyond its mandate, while migration-rights scholars and litigants outside the beneficiary set attest that the refugee/economic distinction tracks administrative convenience rather than moral difference. No single source attests both halves.
narrative_ontology:disappearance_verdict(border_legitimacy__humanitarian_obligation_reading, world_rearranges).
narrative_ontology:founding_problem_status(border_legitimacy__humanitarian_obligation_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_legitimacy__humanitarian_obligation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_legitimacy__humanitarian_obligation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(border_legitimacy__humanitarian_obligation_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_legitimacy__humanitarian_obligation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_legitimacy__humanitarian_obligation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_legitimacy__humanitarian_obligation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is moderate rather than extreme because the arrangement delivers real protection: a person classified as a refugee is not returned to the persecutor, and that good is authored as a genuine good. The extraction sits in the classification and its downstream effects: the excluded class bears the costs of a boundary it cannot contest, and the protected class trades safety for dependency, encampment, restricted work rights, and years without a durable solution. Suppression (0.72) is high because persistence runs through coercion rather than preference: visa control, carrier sanctions, detention, pushbacks, and externalized processing. Theater (0.44) is substantial but not dominant: the asylum apparatus functions, while burden-sharing, resettlement, temporary protection, and the disaster half of the declared obligation are largely declaratory. Accessibility collapse (0.6) reflects that lawful pathways are few and close first, while irregular movement persists through smuggling. Resistance (0.55) is real: litigation, advocacy, sanctuary practice, host-state complaints, and people who move anyway. The temporal series share one grid (0, 15, 30, 45, 60, 75) so no metric is sampled on a different clock; the drift is monotonic, with enforcement capacity and the gap between declared and delivered protection both growing.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. From the destination-state seat the arrangement looks like a working legal framework it built and funds, with the obligation binding on its own terms. From the excluded migrant's seat the same framework appears as a classification machine whose output is detention or illegality. From the host-state seat it appears as an unfunded mandate. From the encamped refugee's seat it appears as protection that preserves life while suspending it. The engine computes each seat's type from power, exit, and the beneficiary/victim declarations; the authored claim adjudicates none of them.
 *
 * DIRECTIONALITY LOGIC:
 *   Destination states are declared beneficiaries with arbitrage exit, so their directionality sits near the beneficiary end despite enforcement costs: they can change the rule, move processing offshore, or pay for deterrence elsewhere. Host states are declared victims with constrained exit, so their d sits above the midpoint: they cannot leave the geography and receive a fraction of the financing. Protection agencies are beneficiaries with mobile exit, so they sit low but not at zero: their mandate depends on the regime, yet they can shift advocacy and operations. Recognized refugees are declared both beneficiary and victim with constrained exit, so their d lands near symmetric: protection received against autonomy lost. Excluded economic migrants and climate-displaced persons are victims with trapped exit, so they sit nearest the full-target end. Resident publics are beneficiaries with constrained exit, landing on the beneficiary side with their indirect costs. Scholars are analytical and neither collect nor pay. No directionality overrides are authored: beneficiary/victim declarations plus exit modulation differentiate every seat, and the three institutional seats are separated by exit_options (arbitrage, constrained, mobile) rather than by power atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is not dead, so the analysis turns on keeping three mislabels apart. Calling this pure coordination (rope) would erase the extraction: the rules that protect also classify, exclude, and confine, and the excluded class has no forum. Calling it pure extraction (snare) would erase the protection: non-refoulement is not a cover story, it delivers outcomes its targets could not get elsewhere, and the beneficiary/victim overlap in the refugee seat is real rather than rhetorical. Calling it inertial (piton) would erase the live demand: new displacement keeps arriving, so the founding problem is live even though the durable-solutions machinery has thinned into theater (authored at 0.44, not near 1.0). The tangled_rope claim is that the coordination and the extraction are one structure held by active enforcement, not two structures that better intentions could separate.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the border_legitimacy readings located, and what would a sibling reading change structurally?',
    'Compare this story''s declarations against border_legitimacy__sovereignty_reading and border_legitimacy__freedom_of_movement_reading: the sovereignty reading would move the beneficiary set toward destination states and shrink the victim set to those the state has bound itself to admit; the freedom reading would collapse the refugee/economic distinction and treat all excluded movers as victims.',
    'If the disagreement is about the scope of the admission duty (categorical versus general), this reading is the middle position and the victim set is bifurcated by construction. If the disagreement is about whether borders are legitimate at all, this reading is a constrained variant of the freedom reading instead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading of kernel border_legitimacy; the disagreement is located at the scope of the admission duty.').

omega_variable(
    refugee_economic_distinction_moral_tracking,
    'Does the persecution/economic-migration distinction track a morally relevant difference, or does it track what receiving states find administrable and useful?',
    'Comparative study of mixed-flow cases (Venezuelans, Ukrainians relative to Syrians, climate-affected farmers) in which similar needs receive different treatment depending on nationality and framing.',
    'If the distinction is administrative rather than moral, extractiveness on the excluded class rises and the coordination function is largely a cover for selection; if it tracks, the bifurcated victim set is justified at the boundary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(refugee_economic_distinction_moral_tracking, conceptual, 'Whether the refugee/economic line is moral or administrative.').

omega_variable(
    climate_displacement_status,
    'Are persons displaced by disaster inside the obligation this reading declares, or outside every binding instrument?',
    'Compare state practice on disaster displacement (temporary protection, humanitarian visas, temporary status designations) with the negotiations over a binding climate-displacement instrument.',
    'If the operative obligation is persecution-only, the reading''s stated scope is wider than its institutions and the excluded set grows by tens of millions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(climate_displacement_status, empirical, 'Whether the disaster half of the declared obligation has any institutional reality.').

omega_variable(
    burden_sharing_allocation,
    'How much of the admission burden falls on front-line host states versus destination states, and does it match declared capacity?',
    'Measure the ratio of refugees hosted to population and to development indicators, against donor financing and resettlement places, across host and destination states.',
    'If the obligation is locality-indexed rather than shared, the extraction on front-line host states and on refugees share one mechanism, and the beneficiary structure is destination-state centered.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(burden_sharing_allocation, empirical, 'Whether the admission obligation is globally allocated or falls on the nearest state.').

omega_variable(
    protracted_limbo_versus_protection,
    'Does recognition actually improve a person''s life relative to the alternatives, or does it mainly prevent return while warehousing?',
    'Compare employment, education, health, and onward-movement outcomes for recognized refugees in camps, in cities without status, and for returned persons.',
    'If recognition mostly forestalls return without restoring a life, the theater ratio is understated and the refugee seat is more payer than beneficiary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(protracted_limbo_versus_protection, empirical, 'Whether the arrangement protects or warehouses the people it recognizes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_legitimacy__humanitarian_obligation_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t0, border_legitimacy__humanitarian_obligation_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(bord_tr_t15, border_legitimacy__humanitarian_obligation_reading, theater_ratio, 15, 0.21).
narrative_ontology:measurement(bord_tr_t30, border_legitimacy__humanitarian_obligation_reading, theater_ratio, 30, 0.27).
narrative_ontology:measurement(bord_tr_t45, border_legitimacy__humanitarian_obligation_reading, theater_ratio, 45, 0.33).
narrative_ontology:measurement(bord_tr_t60, border_legitimacy__humanitarian_obligation_reading, theater_ratio, 60, 0.39).
narrative_ontology:measurement(bord_tr_t75, border_legitimacy__humanitarian_obligation_reading, theater_ratio, 75, 0.44).

% Extraction over time
narrative_ontology:measurement(bord_be_t0, border_legitimacy__humanitarian_obligation_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(bord_be_t15, border_legitimacy__humanitarian_obligation_reading, base_extractiveness, 15, 0.43).
narrative_ontology:measurement(bord_be_t30, border_legitimacy__humanitarian_obligation_reading, base_extractiveness, 30, 0.47).
narrative_ontology:measurement(bord_be_t45, border_legitimacy__humanitarian_obligation_reading, base_extractiveness, 45, 0.51).
narrative_ontology:measurement(bord_be_t60, border_legitimacy__humanitarian_obligation_reading, base_extractiveness, 60, 0.53).
narrative_ontology:measurement(bord_be_t75, border_legitimacy__humanitarian_obligation_reading, base_extractiveness, 75, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t0, border_legitimacy__humanitarian_obligation_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(bord_su_t15, border_legitimacy__humanitarian_obligation_reading, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(bord_su_t30, border_legitimacy__humanitarian_obligation_reading, suppression_requirement, 30, 0.52).
narrative_ontology:measurement(bord_su_t45, border_legitimacy__humanitarian_obligation_reading, suppression_requirement, 45, 0.61).
narrative_ontology:measurement(bord_su_t60, border_legitimacy__humanitarian_obligation_reading, suppression_requirement, 60, 0.68).
narrative_ontology:measurement(bord_su_t75, border_legitimacy__humanitarian_obligation_reading, suppression_requirement, 75, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_legitimacy__humanitarian_obligation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(border_legitimacy__humanitarian_obligation_reading, border_legitimacy__sovereignty_reading).
narrative_ontology:affects_constraint(border_legitimacy__humanitarian_obligation_reading, border_legitimacy__freedom_of_movement_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the border_legitimacy kernel: the three readings share a referent (the border regime) but differ in the admission duty they author, so their Îµ values and victim sets differ and they are modeled as separate constraints linked here rather than as one story with a scope parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
