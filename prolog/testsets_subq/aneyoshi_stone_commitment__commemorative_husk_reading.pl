% ============================================================================
% CONSTRAINT STORY: aneyoshi_stone_commitment__commemorative_husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_aneyoshi_stone_commitment__commemorative_husk_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: aneyoshi_stone_commitment__commemorative_husk_reading
 *   human_readable: Aneyoshi Tsunami Stone as Commemorative Husk
 *   domain: disaster_anthropology/commitment_systems
 *
 * SUMMARY:
 *   The Aneyoshi tsunami stone stands on a slope above a small inlet in
 *   Miyako, Iwate Prefecture. It was carved after the 1933 Showa Sanriku
 *   tsunami, which killed villagers who lived near the water, and its
 *   inscription tells descendants not to build houses below the line. This
 *   reading treats the stone as a memorial artifact: over the following eight
 *   decades, household siting in the settlement tracked harbor access, roads,
 *   inheritance, plot availability, and statutory planning far more than the
 *   carved directive, and the village's survival in 2011 is attributable to
 *   the elevation of the houses above the inundation line, local topography,
 *   and the particular run-up of that event rather than to compliance with
 *   the stone. Since 2011 the stone has become a media and heritage object,
 *   visited, photographed, and taught as a cautionary tale, while the
 *   resident households that remain are aging and few. Assumption stated
 *   explicitly: this reading does not deny that residents reverence the
 *   stone; it denies that the reverence governed where houses were built. The
 *   constraint assessed here is the standing memorial arrangement, whose
 *   claimed type is a degraded, inertial one: an atrophied directive kept in
 *   place by commemorative maintenance rather than by behavioral force.
 *
 * KEY AGENTS:
 *   - aneyoshi_residents: remaining households above the stone line (powerless / constrained exit) - bear custodial expectations, steep and limited land, and demographic decline
 *   - municipal_heritage_authority: city and prefectural heritage offices (institutional / mobile) - administer signage, access, and promotion and set the public meaning
 *   - memorial_custodian_elders: long-term residents and preservation-society members (moderate / identity_locked) - transmit the narrative and gain standing from it
 *   - regional_tourism_economy: tour operators, media, and heritage businesses (organized / mobile) - collect attention and modest revenue without maintaining the site
 *   - tsunami_science_community: seismologists, coastal engineers, disaster anthropologists (analytical / analytical) - produce the inundation and counterfactual evidence the readings cite
 *   - departed_descendants: former residents and descendants in cities (moderate / mobile) - hold property and grave ties but are absent from the memorial's administration
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(aneyoshi_stone_commitment__commemorative_husk_reading, 0.7).
domain_priors:suppression_score(aneyoshi_stone_commitment__commemorative_husk_reading, 0.35).
domain_priors:theater_ratio(aneyoshi_stone_commitment__commemorative_husk_reading, 0.75).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__commemorative_husk_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__commemorative_husk_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 0.75).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__commemorative_husk_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__commemorative_husk_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(aneyoshi_stone_commitment__commemorative_husk_reading, piton).
narrative_ontology:human_readable(aneyoshi_stone_commitment__commemorative_husk_reading, "Aneyoshi Tsunami Stone as Commemorative Husk").
narrative_ontology:topic_domain(aneyoshi_stone_commitment__commemorative_husk_reading, "disaster_anthropology/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(aneyoshi_stone_commitment__commemorative_husk_reading, 'aac56220-8dd8-4c92-a8a1-b53a1803535c').
narrative_ontology:cs_kernel_codification('aac56220-8dd8-4c92-a8a1-b53a1803535c', fixed_text).
narrative_ontology:cs_authority_grounding('aac56220-8dd8-4c92-a8a1-b53a1803535c', lineage).
narrative_ontology:cs_interpretation_layer_present('aac56220-8dd8-4c92-a8a1-b53a1803535c').
narrative_ontology:cs_reading_relation('aac56220-8dd8-4c92-a8a1-b53a1803535c', aneyoshi_stone_commitment__behavioral_competence_reading, coexists_with).
narrative_ontology:cs_axiom('aac56220-8dd8-4c92-a8a1-b53a1803535c', foundational, siting_decisions_independent_of_directive).
narrative_ontology:cs_axiom_status(siting_decisions_independent_of_directive, holdable).
narrative_ontology:cs_axiom_grounding('aac56220-8dd8-4c92-a8a1-b53a1803535c', siting_decisions_independent_of_directive, empirically_contingent).
narrative_ontology:cs_axiom('aac56220-8dd8-4c92-a8a1-b53a1803535c', secondary, memorial_meaning_survives_loss_of_binding_force).
narrative_ontology:cs_axiom_status(memorial_meaning_survives_loss_of_binding_force, holdable).
narrative_ontology:cs_axiom_grounding('aac56220-8dd8-4c92-a8a1-b53a1803535c', memorial_meaning_survives_loss_of_binding_force, conventional).
narrative_ontology:cs_reference_frame('aac56220-8dd8-4c92-a8a1-b53a1803535c', commemorative_observance_without_land_use_binding).
narrative_ontology:cs_drift_state('aac56220-8dd8-4c92-a8a1-b53a1803535c', post_2011_re_sacralization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('aac56220-8dd8-4c92-a8a1-b53a1803535c', '').
narrative_ontology:cs_kernel_id(aneyoshi_stone_commitment__commemorative_husk_reading, aneyoshi_stone_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(aneyoshi_stone_commitment__commemorative_husk_reading, regional_tourism_economy).
narrative_ontology:constraint_beneficiary(aneyoshi_stone_commitment__commemorative_husk_reading, memorial_custodian_elders).
narrative_ontology:constraint_victim(aneyoshi_stone_commitment__commemorative_husk_reading, aneyoshi_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(aneyoshi_stone_commitment__commemorative_husk_reading, aneyoshi_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The households still living on the slope above the stone line in a remote, aging inlet settlement. They keep the site, live with steep and limited building land, and are told their village survived because of the stone. What flows to them is community identity, some visitor attention, and a share of heritage spending; what flows from them is custodial labor, constrained development options, and the demographic cost of staying. Exit means leaving family graves and property behind, and most descendants have already taken it.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__commemorative_husk_reading, aneyoshi_residents, payer,
    powerless, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(aneyoshi_stone_commitment__commemorative_husk_reading, aneyoshi_residents, beneficiary).

% The city and prefectural cultural-property offices that hold the public meaning of the stone: they place signage, maintain the access path, publish the story, and decide how it is presented to schools and visitors. They treat the memorial as one heritage asset among many and can move attention and budget elsewhere at low cost. They do not live with the stone's constraints.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__commemorative_husk_reading, municipal_heritage_authority, agenda_setter,
    institutional, generational, mobile, regional).

% Long-term residents and preservation-society members who narrate the stone to children, visitors, and journalists. Their standing in the community is constituted by carrying the story; leaving the role would mean abandoning something they understand as inherited. They gain meaning and status from the observance, and they are the ones who would be most harmed socially if the stone were reinterpreted as a mere relic.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__commemorative_husk_reading, memorial_custodian_elders, agenda_setter,
    moderate, generational, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(aneyoshi_stone_commitment__commemorative_husk_reading, memorial_custodian_elders, beneficiary).

% Tour operators, media producers, and heritage businesses that package the stone and the 2011 survival story for visitors. They collect attention and modest revenue without maintaining the site or bearing its costs, and they can shift to other disaster-heritage sites at low cost.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__commemorative_husk_reading, regional_tourism_economy, beneficiary,
    organized, biographical, mobile, regional).

% Seismologists, coastal engineers, and disaster anthropologists who reconstruct the 2011 inundation, compare house elevations with the stone line, and argue over whether the directive influenced siting. They produce the evidence the readings cite and bear neither the costs nor the benefits of the memorial.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__commemorative_husk_reading, tsunami_science_community, observer,
    analytical, generational, analytical, national).

% Former residents and descendants who moved to cities and retain property, graves, and family ties in Aneyoshi. They have claims about land use, memorial spending, and the care of remaining relatives, but they are not in the room where the stone's meaning and budget are administered. They would question both the custodial burden on those who stayed and the promotion of the memorial as a life-saving object.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__commemorative_husk_reading, departed_descendants, excluded,
    moderate, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(aneyoshi_stone_commitment__commemorative_husk_reading, diffuse).
narrative_ontology:fixing_cost_class(aneyoshi_stone_commitment__commemorative_husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the transmission of an elevation caution and the commemoration of the village's tsunami dead: the stone gives a fixed reference for what to remember and how to speak of it to children and visitors. Under this reading its coordination of siting behavior is not established; what it coordinates is memory, identity, and heritage practice.
% TRANSFER_FUNCTION: Moves custodial labor and constrained land from the remaining households into the memorial, and moves the story outward as attention: visitors, media, and heritage institutions take the narrative, while residents give time, land restraint, and the burden of being its living custodians. Symbolic standing flows to the custodians and the municipality; modest revenue flows to the tourism economy.
% ABSENT_VOICES: Departed descendants and former residents are absent from the administration of the memorial, as are households that would have preferred to build below the line for harbor access. They would ask why the memorial is promoted while the remaining residents carry its costs, and whether protective works or relocation support would serve the living better than a museum piece.
% DISAPPEARANCE_RATIONALE: Under this reading no siting decision would change if the stone vanished: households locate by road, harbor, property, and statutory hazard designations. What would rearrange is the commemorative apparatus: the custodians' inherited role, the municipality's signage and promotion, the tourism attention, and the community's public identity would have to be rebuilt around another object. The 2011 survival would still be explained by elevation above the inundation line and local topography.
% FOUNDING_PROBLEM: After the 1933 Showa Sanriku tsunami killed villagers living near the water, survivors needed to keep descendants above the inundation line, and they codified the line in stone because oral warnings had not held.
% FOUNDING_PROBLEM_CORROBORATION: The stone's own inscription and the village's memorial records attest the founding intent, and historians of the Sanriku tsunamis document the 1933 inundation independently of the benefiting apparatus. Whether the problem is still live is contested from outside the custodial set: coastal engineers note that statutory hazard maps, seawalls, and evacuation systems now carry the safety function, while the custodian elders attest that the transmitted caution remains the living safeguard.
narrative_ontology:disappearance_verdict(aneyoshi_stone_commitment__commemorative_husk_reading, world_rearranges).
narrative_ontology:founding_problem_status(aneyoshi_stone_commitment__commemorative_husk_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(aneyoshi_stone_commitment__commemorative_husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(aneyoshi_stone_commitment__commemorative_husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(aneyoshi_stone_commitment__commemorative_husk_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(aneyoshi_stone_commitment__commemorative_husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(aneyoshi_stone_commitment__commemorative_husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(aneyoshi_stone_commitment__commemorative_husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.70 at the interval end) because the arrangement's costs are real and concentrated on a small aging community while its claimed protective benefit is not established: custodial labor, steep and limited building land, the burden of being a living exhibit, and the reputational dependency of a village whose survival is narrated as a miracle. Suppression is moderate-low (0.35): nothing coerces compliance; persistence runs through property, kinship, aging, and institutional inertia. Theater is high (0.75): ceremonies, signage, school visits, media, and museum display dominate the stone's actual operation, while any operative siting rule is unmeasured. Accessibility collapse is low (0.30) because alternatives are abundant and widely used: statutory hazard maps, seawalls, evacuation systems, relocation, and simple disregard. Resistance is moderate (0.45) from scholars who dispute the causal story, descendants who want development or support, and residents who bear costs without relief. The claimed type (piton) is authored from structural belief; the metrics are authored descriptively and independently, and the engine is free to compute a different seat-level result. Measurements share one time grid (0, 13, 30, 47, 60, 78, 85, 93 mapped to 1933-2026) so every tracked metric is present at every examined point; both series rise monotonically, with a steepening after 2011 as heritage promotion intensified.
 *
 * PERSPECTIVAL GAP:
 *   From the custodian elders' seat the stone is an inherited covenant and their standing depends on it; from the residents' seat it is a custodial obligation that constrains land and labor while delivering little; from the tourism seat it is an attraction with no maintenance cost; from the municipal seat it is a heritage asset and a modest budget line; from the scientific seat it is an unproven causal claim embedded in a memorial. The engine computes these seats from the authored power and exit data; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Residents are the declared victim group and sit near the target end (payer, constrained exit, powerless): costs flow to them. The tourism economy and the custodian elders are declared beneficiaries and sit near the beneficiary end: they collect attention, revenue, and standing without bearing the arrangement's costs, and the elders' identity-locked exit keeps them from leaving even if the balance turned negative. The municipal authority sets the agenda and is mobile across heritage sites, so its position is middling. The science community is analytical: it observes without collecting or paying. Departed descendants are outside the arrangement's administration and are carried as excluded.
 *
 * MANDATROPHY ANALYSIS:
 *   The husk reading locates the arrangement as a piton, not a snare and not a rope. It is not a rope: no demonstrated coordination benefit in siting survives the reading, and the beneficiaries are modest and diffuse. It is not a snare: there is no coercion, no suppressed exit enforced by the memorial, and no concentrated capturer of rents; the receipt surface is authored as diffuse because the gains split among symbolic capital, custodial standing, and small tourist revenue, and none of the seats receives the residents' costs as a transfer. What remains is inertia plus performance: the administrator could change the arrangement, but the social cost of decommissioning a celebrated object exceeds any benefit it would capture, and the residents are either not hurt enough or too constrained to force the change. If the directive were shown to have governed siting, the same structure would read as a coordination arrangement with lower extractiveness; the omegas record that fork.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_husk_vs_competence,
    'Does the stone''s persistence as heritage indicate commemoration without behavioral constraint, or the residue of a rule that still shaped siting?',
    'Household-level building records, oral histories of siting decisions, and comparison with coastal settlements that ignored their stones.',
    'If the sibling behavioral_competence_reading holds, extractiveness drops and the arrangement moves toward coordination; if the husk reading holds, the high extractiveness and piton classification stand.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_husk_vs_competence, empirical, 'This constraint is one reading (commemorative_husk_reading) of kernel aneyoshi_stone_commitment; the sibling behavioral_competence_reading would change the structural claim at the directive-to-siting causal link and lower epsilon.').

omega_variable(
    survival_attribution_2011,
    'Was the village''s 2011 survival caused by compliance with the stone directive, by elevation and local topography, or by luck in the event''s run-up?',
    'Hydrodynamic reconstruction of the 2011 run-up in the inlet compared with the elevation of each house and of the stone line, plus counterfactual siting analysis.',
    'Causal attribution to the directive would support the competence reading and lower extractiveness; attribution to elevation and topography leaves the stone as a memorial and keeps extractiveness high.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(survival_attribution_2011, empirical, 'Attribution of the 2011 survival among directive, topography, and luck.').

omega_variable(
    household_heterogeneity_in_compliance,
    'Did households follow the directive to different degrees over eight decades, so that the settlement is partly a rule-following case and partly a drift case?',
    'Per-household construction dates and elevations from cadastral and family records, plus interviews with descendants.',
    'Partial compliance would split the classification: the rule may have governed some seats while the commemorative husk describes others, changing the seat-level directionality of residents.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(household_heterogeneity_in_compliance, empirical, 'Whether compliance was uniform enough to treat the settlement as a single case.').

omega_variable(
    custodial_extraction_direction,
    'Does the memorial arrangement extract from the remaining residents, or sustain them through identity, solidarity, and attention?',
    'Accounting for custodial labor, land values, tourism revenue distribution, and residents'' stated reasons for staying.',
    'Determines whether residents'' directionality sits near the target end and whether the arrangement is an inertial burden or a modestly beneficial coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(custodial_extraction_direction, conceptual, 'Direction of the commemorative arrangement''s costs and benefits for residents.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(aneyoshi_stone_commitment__commemorative_husk_reading, 0, 93).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(aney_tr_t0, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(aney_tr_t13, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 13, 0.18).
narrative_ontology:measurement(aney_tr_t30, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 30, 0.28).
narrative_ontology:measurement(aney_tr_t47, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 47, 0.38).
narrative_ontology:measurement(aney_tr_t60, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 60, 0.46).
narrative_ontology:measurement(aney_tr_t78, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 78, 0.55).
narrative_ontology:measurement(aney_tr_t85, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 85, 0.68).
narrative_ontology:measurement(aney_tr_t93, aneyoshi_stone_commitment__commemorative_husk_reading, theater_ratio, 93, 0.75).

% Extraction over time
narrative_ontology:measurement(aney_be_t0, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(aney_be_t13, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 13, 0.38).
narrative_ontology:measurement(aney_be_t30, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 30, 0.45).
narrative_ontology:measurement(aney_be_t47, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 47, 0.52).
narrative_ontology:measurement(aney_be_t60, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 60, 0.58).
narrative_ontology:measurement(aney_be_t78, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 78, 0.62).
narrative_ontology:measurement(aney_be_t85, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 85, 0.67).
narrative_ontology:measurement(aney_be_t93, aneyoshi_stone_commitment__commemorative_husk_reading, base_extractiveness, 93, 0.7).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(aneyoshi_stone_commitment__commemorative_husk_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(aneyoshi_stone_commitment__commemorative_husk_reading, identity_coordination).
narrative_ontology:affects_constraint(aneyoshi_stone_commitment__commemorative_husk_reading, aneyoshi_stone_commitment__behavioral_competence_reading).

% DUAL FORMULATION NOTE:
% Kernel family: aneyoshi_stone_commitment. This story is the commemorative_husk_reading; its sibling is aneyoshi_stone_commitment__behavioral_competence_reading. The two readings share a referent (the stone's standing as a land-use commitment) but assign different epsilon: the husk reading authors high extractiveness because the commitment's behavioral force is absent while its costs persist; the competence reading would author lower extractiveness because the directive is credited with coordinating siting. They are linked so contamination analysis can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
