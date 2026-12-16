% ============================================================================
% CONSTRAINT STORY: aneyoshi_land_use_prohibition__commemorative_husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-23
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_aneyoshi_land_use_prohibition__commemorative_husk_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: aneyoshi_land_use_prohibition__commemorative_husk_reading
 *   human_readable: Aneyoshi Tsunami Stone Land-Use Prohibition (Commemorative-Husk Reading)
 *   domain: disaster_anthropology/commitment_systems
 *
 * SUMMARY:
 *   Aneyoshi sits at the head of a narrow inlet on the Iwate coast. Above the
 *   village a stone carries an inscription warning households not to build
 *   below the line the sea reached. In this reading the stone has long been a
 *   memorial rather than a land-use rule: where people build is decided by
 *   zoning, seawalls, reconstruction subsidies, land prices, port work, and
 *   family plots, while the stone is cleaned, recited to schoolchildren, and
 *   photographed by visitors. The reading does not require anyone to be
 *   deceived. Custodians keep a genuine memory; the municipality keeps a
 *   civic asset; developers and tourism operators collect what the memorial's
 *   authority makes available; households on low ground receive neither
 *   warning nor protection from the institution that remembers the wave. The
 *   constraint is modeled as tangled rope: a real commemorative coordination
 *   function and an asymmetric risk transfer run through the same structure,
 *   and the structure must be actively maintained for either to continue.
 *
 * KEY AGENTS:
 *   - municipal_land_use_authority: Administrator (institutional/constrained) â maintains the memorial while permitting below-line development; partly captured
 *   - stone_keeping_community: Custodial agenda setter and cultural beneficiary (moderate/constrained)
 *   - coastal_development_interests: Primary beneficiary (powerful/mobile) â captures land value, sheds tail risk
 *   - heritage_tourism_operators: Secondary beneficiary (organized/mobile) â monetizes the memorial
 *   - low_ground_households: Target (powerless/constrained) â bears present exposure
 *   - future_low_ground_residents: Non-present target (powerless/trapped) â bears the catastrophic tail
 *   - tsunami_risk_researchers: Excluded analyst (organized/mobile) â heard as consultant, not party
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(aneyoshi_land_use_prohibition__commemorative_husk_reading, 0.72).
domain_priors:suppression_score(aneyoshi_land_use_prohibition__commemorative_husk_reading, 0.38).
domain_priors:theater_ratio(aneyoshi_land_use_prohibition__commemorative_husk_reading, 0.72).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__commemorative_husk_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__commemorative_husk_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__commemorative_husk_reading, theater_ratio, 0.72).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__commemorative_husk_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__commemorative_husk_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(aneyoshi_land_use_prohibition__commemorative_husk_reading, tangled_rope).
narrative_ontology:human_readable(aneyoshi_land_use_prohibition__commemorative_husk_reading, "Aneyoshi Tsunami Stone Land-Use Prohibition (Commemorative-Husk Reading)").
narrative_ontology:topic_domain(aneyoshi_land_use_prohibition__commemorative_husk_reading, "disaster_anthropology/commitment_systems").

domain_priors:requires_active_enforcement(aneyoshi_land_use_prohibition__commemorative_husk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(aneyoshi_land_use_prohibition__commemorative_husk_reading, 'd2765955-bdc3-450c-86a3-a57d5f85f5d4').
narrative_ontology:cs_kernel_codification('d2765955-bdc3-450c-86a3-a57d5f85f5d4', fixed_text).
narrative_ontology:cs_authority_grounding('d2765955-bdc3-450c-86a3-a57d5f85f5d4', practice).
narrative_ontology:cs_interpretation_layer_present('d2765955-bdc3-450c-86a3-a57d5f85f5d4').
narrative_ontology:cs_reading_relation('d2765955-bdc3-450c-86a3-a57d5f85f5d4', aneyoshi_land_use_prohibition__behavioral_competence_reading, influences).
narrative_ontology:cs_axiom('d2765955-bdc3-450c-86a3-a57d5f85f5d4', foundational, inscription_functioned_as_commemoration_not_enforcement).
narrative_ontology:cs_axiom_status(inscription_functioned_as_commemoration_not_enforcement, holdable).
narrative_ontology:cs_axiom_grounding('d2765955-bdc3-450c-86a3-a57d5f85f5d4', inscription_functioned_as_commemoration_not_enforcement, empirically_contingent).
narrative_ontology:cs_axiom('d2765955-bdc3-450c-86a3-a57d5f85f5d4', secondary, memorial_authority_shields_below_line_development).
narrative_ontology:cs_axiom_status(memorial_authority_shields_below_line_development, holdable).
narrative_ontology:cs_axiom_grounding('d2765955-bdc3-450c-86a3-a57d5f85f5d4', memorial_authority_shields_below_line_development, instrumental).
narrative_ontology:cs_reference_frame('d2765955-bdc3-450c-86a3-a57d5f85f5d4', commemorative_memorial_state).
narrative_ontology:cs_drift_state('d2765955-bdc3-450c-86a3-a57d5f85f5d4', contemporary_redevelopment_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d2765955-bdc3-450c-86a3-a57d5f85f5d4', '').
narrative_ontology:cs_kernel_id(aneyoshi_land_use_prohibition__commemorative_husk_reading, aneyoshi_land_use_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(aneyoshi_land_use_prohibition__commemorative_husk_reading, coastal_development_interests).
narrative_ontology:constraint_beneficiary(aneyoshi_land_use_prohibition__commemorative_husk_reading, heritage_tourism_operators).
narrative_ontology:constraint_victim(aneyoshi_land_use_prohibition__commemorative_husk_reading, low_ground_households).
narrative_ontology:constraint_victim(aneyoshi_land_use_prohibition__commemorative_husk_reading, future_low_ground_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(aneyoshi_land_use_prohibition__commemorative_husk_reading, stone_keeping_community).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the coastal land-use plan that controls what may be built below the stone. It funds the memorial's upkeep and ceremonies, cites it in civic materials, and approves below-line parcels on the strength of seawall and evacuation assumptions. Its tax base, reconstruction budgets, and service obligations depend on continued settlement, and no legal duty flows to it from the inscription.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__commemorative_husk_reading, municipal_land_use_authority, agenda_setter,
    institutional, generational, constrained, regional).

% Descendants of the households the stone was meant to protect. They clean it, lead its ceremonies, recite the inscription to children, and act as its authoritative interpreters. Their standing in the town is bound up with custodianship, they have no power to stop below-line permits, and their own homes sit above the line, so the memorial's non-binding status costs them little directly.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__commemorative_husk_reading, stone_keeping_community, agenda_setter,
    moderate, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(aneyoshi_land_use_prohibition__commemorative_husk_reading, stone_keeping_community, beneficiary).

% Acquire and build on low-lying parcels. The memorial's non-binding status is useful to them: development can be presented as continuous with community tradition rather than as violating an ancestral rule. They capture land value now, while the tail risk is carried by whoever occupies the buildings later. Their capital can move to another site or sector if this coast is restricted.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__commemorative_husk_reading, coastal_development_interests, beneficiary,
    powerful, biographical, mobile, regional).

% Sell the stone's story to visitors, school groups, and documentary crews. A memorial is a gentler product than a live prohibition: it invites contemplation rather than restricting access or commerce. Their income grows with the memorial's fame and is unharmed by construction below the line.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__commemorative_husk_reading, heritage_tourism_operators, beneficiary,
    organized, biographical, mobile, regional).

% Live and work on parcels below the stone, drawn by cheaper land and proximity to the port and services. No binding rule tells them they are unsafe; the memorial is explained to them as history. They bear the exposure now, and moving uphill is limited by price and by the thin supply of comparable housing.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__commemorative_husk_reading, low_ground_households, payer,
    powerless, biographical, constrained, local).

% Do not exist yet and cannot appear at any hearing. They will inherit the streets, schools, and services built on low ground, and their capacity to relocate will be set by investments made now. They bear the catastrophic tail of a recurrence without having been party to any decision.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__commemorative_husk_reading, future_low_ground_residents, payer,
    powerless, generational, trapped, local).

% Model recurrence and inundation and would argue that a memorial is not a defense. They are consulted as technical experts on seawall design but are not parties to the land-use decision, and their warnings enter the record as probabilities that the permitting process can discount.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__commemorative_husk_reading, tsunami_risk_researchers, excluded,
    organized, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(aneyoshi_land_use_prohibition__commemorative_husk_reading, coastal_development_interests).
narrative_ontology:fixing_cost_class(aneyoshi_land_use_prohibition__commemorative_husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The stone and its ceremonial maintenance give the community a shared, transmissible answer to a real problem: where in this coastal strip it is safe to build, and how to carry the memory of those who died learning the answer. Even as a memorial it coordinates the ritual calendar, the town's self-description, and the education of newcomers.
% TRANSFER_FUNCTION: Under this reading the arrangement moves risk and moral credit rather than restraint: catastrophic exposure is transferred from the parties who capture coastal land value to the people who will occupy low ground, while custodial institutions collect the memorial's moral standing and heritage operators collect its revenue.
% ABSENT_VOICES: Future residents of low ground cannot speak at any hearing; tsunami researchers are heard as technical consultants rather than as parties; the dead whose warning the inscription records are represented only by living interpreters who read it as history. The households most exposed have the least procedural standing.
% DISAPPEARANCE_RATIONALE: The memorial organizes ceremonies, school curricula, tourism, and the town's self-description; its removal would rearrange those practices immediately. Land-use behavior would barely move, which is the reading's point: what depends on the stone is commemorative, not protective.
% FOUNDING_PROBLEM: After the 1896 and 1933 tsunamis, the village needed a durable rule for where households could rebuild: above the line the waves had reached, or on lower ground with better access and cheaper land.
% FOUNDING_PROBLEM_CORROBORATION: Tsunami science and the 2011 inundation record attest from outside the benefiting parties that the physical problem remains live. The custodial community attests it morally. The permitting authority's own approvals attest that the arrangement now treats the problem as solved or discounted. No party inside the development-beneficiary set attests that the prohibition still governs.
narrative_ontology:disappearance_verdict(aneyoshi_land_use_prohibition__commemorative_husk_reading, world_rearranges).
narrative_ontology:founding_problem_status(aneyoshi_land_use_prohibition__commemorative_husk_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(aneyoshi_land_use_prohibition__commemorative_husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(aneyoshi_land_use_prohibition__commemorative_husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(aneyoshi_land_use_prohibition__commemorative_husk_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(aneyoshi_land_use_prohibition__commemorative_husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(aneyoshi_land_use_prohibition__commemorative_husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(aneyoshi_land_use_prohibition__commemorative_husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement as this reading sees it, independently of the claimed type. Extractiveness is 0.72 because the arrangement's persistence does not restrain below-line construction while it supplies ancestral legitimacy to it: the tail cost lands on people who are not parties and the gains land on seats that are. It is not higher because the exposure is probabilistic and the memorial delivers a real cultural good. Suppression is 0.38: no one is coerced into low ground, but economic pressure, thin uphill housing supply, and a reverential norm that makes objection feel like disrespect do the work; there is no legal penalty for building below the line. Theater ratio is 0.72 because the memorial's activity is largely ceremony, signage, curation, and civic self-description with little behavioral consequence; under this reading the theater is the function, not a corruption of it. Accessibility collapse is 0.4: uphill housing and stricter zoning remain legally and physically conceivable, so the constraint closes few alternatives. Resistance is 0.45: risk researchers, some households, and heritage defenders who want the warning treated as a warning push back, while development pressure pushes the other way. The claimed type is tangled rope because the same structure genuinely coordinates memory and identity and asymmetrically transfers risk; requires_active_enforcement is true because both the memorial and the permissive zoning are actively maintained. Temporal series share one grid (0, 18, 36, 54, 72, 90) and record extraction rising as enforcement capacity decays; the final points equal the story-level scalars.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge by structural position. From the municipal and custodial seats the stone is heritage: a maintained object, a ceremony, a story told to children, a civic asset that costs little and asks nothing. From the development seat it is a permissive silence: an ancestral authority already interpreted as non-binding, so building below the line requires arguing around the ancestors rather than against them. From the low-ground household seat it is an absent warning: the one institution carrying the memory of the sea's reach owes them no duty, and no permit they receive cites it. From the future-resident seat there is no perspective at all, which is the point: the seat bearing the largest cost has no voice in any other seat's deliberations.
 *
 * DIRECTIONALITY LOGIC:
 *   Development interests and tourism operators are beneficiaries: they collect land value and revenue and bear none of the tail risk, and their exits are mobile, putting them nearest the beneficiary end. Low-ground households are targets: they bear exposure with constrained exit (price and housing, not law), so they sit well toward the target end but not at it. Future residents are full targets: trapped exit, powerless, absent. Stone custodians sit near symmetric: they invest labor and receive identity and standing. Tsunami researchers sit outside the relation: they neither collect nor pay, and their exit is analytical mobility. The municipal authority is the seat where structural derivation would be wrong: it appears as a neutral administrator, but its budget, reconstruction program, and tax base depend on continued settlement below the line. The explicit override at d=0.35 records that partial capture instead of letting it compute as neutral.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate the inscription carries has outlived the institutional function that produced it: no party is obligated by it, yet it remains maintained as a mandate. Reading the arrangement as tangled rope rather than pure rope keeps the risk transfer visible; reading it as pure snare would erase the genuine coordination the memorial performs and would misread theater as deception rather than as the actual function. The genealogy interview is recorded conservatively: the founding problem is contested (the hazard is live; the arrangement treats it as settled), the disappearance verdict is world_rearranges because commemorative practice depends on the stone, and the corroboration names tsunami science and the inundation record from outside the beneficiary set. That combination does not itself fire the capture flag; the receipt surface records capture separately, with gain_flow naming the development seat and fixing_cost prohibitive because the concentrated costs of restoring the rule fall on the municipality while its benefits are diffuse and deferred.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the Aneyoshi inscription is structurally correct: a live land-use rule operationally enforced across decades, or a commemorative husk with no behavioral force?',
    'Archival permitting and reconstruction records for below-line parcels, oral histories of household decisions after 1933 and 1960, and comparison with other tsunami stones whose communities did or did not rebuild above the line.',
    'If the behavioral reading is correct, the constraint coordinates settlement safety and is rope-like with low extraction, and this story''s extraction estimate is too high. If the husk reading is correct, the memorial''s authority is legitimating risk transfer and the tangled-rope classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, empirical, 'Committer-axis under-determination: this story instantiates the commemorative-husk reading of kernel aneyoshi_land_use_prohibition; the sibling behavioral_competence_reading reads the same kernel as an enforced rule. The readings differ on the behavioral force of the inscription.').

omega_variable(
    seawall_substitution,
    'Do modern seawalls and evacuation systems substitute for the prohibition, making its decay costless for expected events?',
    'Compare modeled inundation for design events against the 1896, 1933, and 2011 extents, and audit evacuation feasibility for below-line residents on current time budgets.',
    'If defenses cover expected events, the victim claim holds only for the tail and extractiveness falls. If defenses are exceeded by the same events that prompted the stone, the risk transfer is large and this reading''s extraction estimate is conservative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(seawall_substitution, empirical, 'Whether engineering made the prohibition moot.').

omega_variable(
    risk_internalization_by_markets,
    'Do land and insurance markets price tsunami exposure into below-line parcels, converting risk transfer into a paid discount rather than an extraction?',
    'Hedonic price analysis of below-line parcels and review of insurance penetration and public catastrophe guarantees in the region.',
    'If risk is fully priced and insured, households buy exposure knowingly at a discount and extraction is reduced. If markets underprice it through public guarantees or information asymmetry, the transfer is extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(risk_internalization_by_markets, empirical, 'Whether the hazard is priced or externalized.').

omega_variable(
    future_residents_standing,
    'Can future residents count as victims of a constraint when they are not parties and cannot be present at any decision?',
    'Normative analysis of intergenerational standing plus comparison with how the framework treats other non-present classes.',
    'If excluded, the victim set shrinks to current low-ground households and extraction is lower. If included, the generational tail dominates the estimate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(future_residents_standing, conceptual, 'Whether the unborn belong in the victim set.').

omega_variable(
    memorial_value_weighting,
    'How much of the community''s cultural continuity should be credited as genuine benefit against the extraction?',
    'Stated-preference and participatory valuation by the community itself, compared with the costs of alternative identity anchors.',
    'High memorial value lowers net extraction and could push seats toward symmetric; low memorial value leaves the tangled-rope account firmly extractive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(memorial_value_weighting, preference, 'Value weighting of commemoration against risk transfer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(aneyoshi_land_use_prohibition__commemorative_husk_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(aney_tr_t0, aneyoshi_land_use_prohibition__commemorative_husk_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(aney_tr_t18, aneyoshi_land_use_prohibition__commemorative_husk_reading, theater_ratio, 18, 0.25).
narrative_ontology:measurement(aney_tr_t36, aneyoshi_land_use_prohibition__commemorative_husk_reading, theater_ratio, 36, 0.38).
narrative_ontology:measurement(aney_tr_t54, aneyoshi_land_use_prohibition__commemorative_husk_reading, theater_ratio, 54, 0.5).
narrative_ontology:measurement(aney_tr_t72, aneyoshi_land_use_prohibition__commemorative_husk_reading, theater_ratio, 72, 0.62).
narrative_ontology:measurement(aney_tr_t90, aneyoshi_land_use_prohibition__commemorative_husk_reading, theater_ratio, 90, 0.72).

% Extraction over time
narrative_ontology:measurement(aney_be_t0, aneyoshi_land_use_prohibition__commemorative_husk_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(aney_be_t18, aneyoshi_land_use_prohibition__commemorative_husk_reading, base_extractiveness, 18, 0.43).
narrative_ontology:measurement(aney_be_t36, aneyoshi_land_use_prohibition__commemorative_husk_reading, base_extractiveness, 36, 0.51).
narrative_ontology:measurement(aney_be_t54, aneyoshi_land_use_prohibition__commemorative_husk_reading, base_extractiveness, 54, 0.59).
narrative_ontology:measurement(aney_be_t72, aneyoshi_land_use_prohibition__commemorative_husk_reading, base_extractiveness, 72, 0.66).
narrative_ontology:measurement(aney_be_t90, aneyoshi_land_use_prohibition__commemorative_husk_reading, base_extractiveness, 90, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(aney_su_t0, aneyoshi_land_use_prohibition__commemorative_husk_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(aney_su_t18, aneyoshi_land_use_prohibition__commemorative_husk_reading, suppression_requirement, 18, 0.52).
narrative_ontology:measurement(aney_su_t36, aneyoshi_land_use_prohibition__commemorative_husk_reading, suppression_requirement, 36, 0.47).
narrative_ontology:measurement(aney_su_t54, aneyoshi_land_use_prohibition__commemorative_husk_reading, suppression_requirement, 54, 0.43).
narrative_ontology:measurement(aney_su_t72, aneyoshi_land_use_prohibition__commemorative_husk_reading, suppression_requirement, 72, 0.4).
narrative_ontology:measurement(aney_su_t90, aneyoshi_land_use_prohibition__commemorative_husk_reading, suppression_requirement, 90, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(aneyoshi_land_use_prohibition__commemorative_husk_reading, identity_coordination).
narrative_ontology:affects_constraint(aneyoshi_land_use_prohibition__commemorative_husk_reading, aneyoshi_land_use_prohibition__behavioral_competence_reading).

% DUAL FORMULATION NOTE:
% The Aneyoshi stone supports two constraints with different epsilon: this husk reading (memorial with risk transfer, substantially extractive) and the behavioral competence reading (live enforced rule, largely coordinating). They share the kernel and the physical object but not the structural referent, because the readings disagree about the behavioral force of the inscription. They are linked rather than merged because a single epsilon cannot be stable across both accounts.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(aneyoshi_land_use_prohibition__commemorative_husk_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
