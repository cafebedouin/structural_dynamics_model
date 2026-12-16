% ============================================================================
% CONSTRAINT STORY: jewish_sovereignty_palestine__religious_zionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_sovereignty_palestine__religious_zionist_reading, []).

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
 *   constraint_id: jewish_sovereignty_palestine__religious_zionist_reading
 *   human_readable: Covenantal Title to Eretz Yisrael as Ground of Sovereignty
 *   domain: political/religious/national
 *
 * SUMMARY:
 *   This story models the religious-Zionist reading of the sovereignty
 *   kernel: the claim that Eretz Yisrael was given to the Jewish people by
 *   divine covenant, that the land is therefore not alienable by negotiation,
 *   and that statehood and settlement are the beginning of redemption. It is
 *   ONE reading of the kernel jewish_sovereignty_palestine (siblings:
 *   liberal_nationalist, cultural_zionist, post_zionist, settler_colonial),
 *   so the contest is not described inside the constraint; it is carried in
 *   the omegas and in cs_structure. The reading supplies a genuine
 *   coordination function (a covenant community's identity, liturgy, and
 *   continuity across generations) and an asymmetric extraction (Palestinian
 *   residents lose land, movement, and political voice under an
 *   administration they cannot influence). The claimed type is tangled_rope
 *   for that hybrid, and the metrics are authored independently of the claim.
 *
 * KEY AGENTS:
 *   - religious_zionist_movement: agenda setter (organized/generational) â carries the covenant claim into settlement and coalition politics
 *   - israeli_state_authorities: agenda setter and administrator (institutional/generational) â converts the claim into land, permits, and budgets
 *   - jewish_covenant_community: beneficiary (organized/generational) â the addressee of the covenant in the reading's own accounting
 *   - palestinian_residents_under_administration: primary target (powerless/trapped) â bear administrative control and settlement expansion
 *   - palestinian_citizens_of_israel: secondary target (moderate/constrained) â hold citizenship under a covenantal self-definition
 *   - haredi_anti_zionist_communities: excluded voice inside the tradition (moderate/identity_locked)
 *   - international_legal_institutions: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_sovereignty_palestine__religious_zionist_reading, 0.85).
domain_priors:suppression_score(jewish_sovereignty_palestine__religious_zionist_reading, 0.78).
domain_priors:theater_ratio(jewish_sovereignty_palestine__religious_zionist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__religious_zionist_reading, extractiveness, 0.85).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__religious_zionist_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__religious_zionist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__religious_zionist_reading, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__religious_zionist_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_sovereignty_palestine__religious_zionist_reading, tangled_rope).
narrative_ontology:human_readable(jewish_sovereignty_palestine__religious_zionist_reading, "Covenantal Title to Eretz Yisrael as Ground of Sovereignty").
narrative_ontology:topic_domain(jewish_sovereignty_palestine__religious_zionist_reading, "political/religious/national").

domain_priors:requires_active_enforcement(jewish_sovereignty_palestine__religious_zionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_sovereignty_palestine__religious_zionist_reading, '9f9c637d-862c-4073-9892-f3d75be8edd5').
narrative_ontology:cs_kernel_codification('9f9c637d-862c-4073-9892-f3d75be8edd5', fixed_text).
narrative_ontology:cs_authority_grounding('9f9c637d-862c-4073-9892-f3d75be8edd5', lineage).
narrative_ontology:cs_interpretation_layer_present('9f9c637d-862c-4073-9892-f3d75be8edd5').
narrative_ontology:cs_reading_relation('9f9c637d-862c-4073-9892-f3d75be8edd5', jewish_sovereignty_palestine__liberal_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('9f9c637d-862c-4073-9892-f3d75be8edd5', jewish_sovereignty_palestine__cultural_zionist_reading, influences).
narrative_ontology:cs_reading_relation('9f9c637d-862c-4073-9892-f3d75be8edd5', jewish_sovereignty_palestine__post_zionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('9f9c637d-862c-4073-9892-f3d75be8edd5', jewish_sovereignty_palestine__settler_colonial_reading, coexists_with).
narrative_ontology:cs_axiom('9f9c637d-862c-4073-9892-f3d75be8edd5', foundational, covenantal_title_to_eretz_yisrael).
narrative_ontology:cs_axiom_status(covenantal_title_to_eretz_yisrael, holdable).
narrative_ontology:cs_axiom_grounding('9f9c637d-862c-4073-9892-f3d75be8edd5', covenantal_title_to_eretz_yisrael, theological).
narrative_ontology:cs_axiom('9f9c637d-862c-4073-9892-f3d75be8edd5', foundational, state_sovereignty_as_incipient_redemption).
narrative_ontology:cs_axiom_status(state_sovereignty_as_incipient_redemption, holdable).
narrative_ontology:cs_axiom_grounding('9f9c637d-862c-4073-9892-f3d75be8edd5', state_sovereignty_as_incipient_redemption, theological).
narrative_ontology:cs_axiom('9f9c637d-862c-4073-9892-f3d75be8edd5', secondary, non_negotiability_of_covenant_land).
narrative_ontology:cs_axiom_status(non_negotiability_of_covenant_land, holdable).
narrative_ontology:cs_axiom_grounding('9f9c637d-862c-4073-9892-f3d75be8edd5', non_negotiability_of_covenant_land, deontological).
narrative_ontology:cs_reference_frame('9f9c637d-862c-4073-9892-f3d75be8edd5', covenantal_sovereignty_framework).
narrative_ontology:cs_drift_state('9f9c637d-862c-4073-9892-f3d75be8edd5', post_statehood_secular_sovereignty, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('9f9c637d-862c-4073-9892-f3d75be8edd5', '').
narrative_ontology:cs_kernel_id(jewish_sovereignty_palestine__religious_zionist_reading, jewish_sovereignty_palestine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__religious_zionist_reading, jewish_covenant_community).
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__religious_zionist_reading, religious_zionist_movement).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__religious_zionist_reading, palestinian_residents_under_administration).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__religious_zionist_reading, palestinian_citizens_of_israel).
narrative_ontology:constraint_vindicates(jewish_sovereignty_palestine__religious_zionist_reading, covenantal_title_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Rabbinical leadership, yeshiva networks, settler councils, and political parties that read the state as the beginning of redemption and the settlement of the land as a commandment. It mobilizes voters, places students in settlements, and supplies the language that makes territorial withdrawal unthinkable for its constituency. It cannot leave the project without dissolving its own messianic premise, and its horizon is the redemption of the whole people rather than its own advantage.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__religious_zionist_reading, religious_zionist_movement, agenda_setter,
    organized, generational, constrained, national).

% Governments, ministries, the military administration in the West Bank, planning councils, and courts that allocate land, permits, budgets, and citizenship. They depend on religious-Zionist parties for coalitions, so the claim enters zoning, security, and fiscal decisions, while measures are announced in security language and the maximalist boundary supplies the non-negotiable limit. Abandoning the claim would require re-founding the state's self-definition.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__religious_zionist_reading, israeli_state_authorities, agenda_setter,
    institutional, generational, constrained, national).

% The Jewish people as the covenant addresses them: in this reading's own accounting, the beneficiary. It receives a framework of liturgy, law, and collective continuity anchored to the land, plus the material shelter of a state. Its members disagree widely about the maximalist reading, but the reading treats that dissent as a failure of faith rather than as a boundary of the community.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__religious_zionist_reading, jewish_covenant_community, beneficiary,
    organized, generational, constrained, global).

% Live under military administration, checkpoints, permits, settlement expansion, and demolition orders. Their land is the object the claim is about, and their presence is cast in the reading's frame as either a test of faithfulness or a demographic threat. They have no voice in the authority that governs them and cannot leave without forfeiting property and claim.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__religious_zionist_reading, palestinian_residents_under_administration, payer,
    powerless, generational, trapped, regional).

% Hold citizenship in a state whose self-definition as Jewish is the claim's institutional form. They face land allocation, budget, and national-service asymmetries, and their loyalty is periodically questioned. They can vote, litigate, and organize, but those channels do not reach the state's covenantal self-definition.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__religious_zionist_reading, palestinian_citizens_of_israel, payer,
    moderate, biographical, constrained, national).

% Read the same covenant texts and conclude that a sovereign state before the messiah is a heresy and that redemption cannot be seized by human action. Some cooperate passively, some refuse military service, a few ally openly with the state's opponents. They are the excluded voice inside the tradition: they would object to the claim that statehood is fulfillment, but the objection is treated as illegitimate rather than debated. Their identity is bound to the tradition, so neither the dispute nor the tradition is easy to leave.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__religious_zionist_reading, haredi_anti_zionist_communities, excluded,
    moderate, generational, identity_locked, national).

% Assess the territorial claim against the law of occupation, the Fourth Geneva Convention, and the advisory opinions on settlements. They hold no enforcement capacity against the administering power and are treated by the movement as illegitimate external interference. They record the extraction in documents, referrals, and resolutions.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__religious_zionist_reading, international_legal_institutions, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_sovereignty_palestine__religious_zionist_reading, religious_zionist_movement).
narrative_ontology:fixing_cost_class(jewish_sovereignty_palestine__religious_zionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a covenant community's identity across generations and diasporas: a shared calendar, law, land-oriented liturgy, mutual obligation, and a framework for collective continuity, plus the practical coordination of a national refuge and a common language and institutions for a population that arrived from many places.
% TRANSFER_FUNCTION: Moves land, water, sovereignty, and political power toward the covenant community and its institutions, away from Palestinian holders of the land and from a population administered without citizenship, while also drawing military service and fiscal resources from the wider citizenry.
% ABSENT_VOICES: Palestinian residents, who are the object of the claim but not parties to its moral calculus; haredi anti-Zionists, who dissent from within the same covenant tradition and are excluded as illegitimate; secular and liberal Jews, who pay for a maximalism many reject; and diaspora communities outside the state's decision structure.
% DISAPPEARANCE_RATIONALE: If the claim vanished overnight, the state's self-definition, coalition arithmetic, settlement planning, liturgy, land registry, and the regional conflict would all reorganize: a covenant-centered segment of the population would face a crisis of meaning, land allocation would be reopened, and the security rationale the state currently layers above the claim would be exposed as separable from it.
% FOUNDING_PROBLEM: Diaspora powerlessness, persecution, and the absence of a territorial center for Jewish religious life, joined to the unfulfilled covenant promise of return.
% FOUNDING_PROBLEM_CORROBORATION: Historians of Zionism and the record of refugee absorption attest that the refuge problem was substantially addressed by statehood, while the movement attests that redemption remains incomplete and antisemitism persists. No source outside the benefiting parties corroborates the territorial title itself: international legal institutions, Palestinian accounts, and haredi anti-Zionist theologians all dispute either the title or its conclusion, and the haredi reading disputes it on the tradition's own terms.
narrative_ontology:disappearance_verdict(jewish_sovereignty_palestine__religious_zionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_sovereignty_palestine__religious_zionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_sovereignty_palestine__religious_zionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_sovereignty_palestine__religious_zionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_sovereignty_palestine__religious_zionist_reading, 0.85, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_sovereignty_palestine__religious_zionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_sovereignty_palestine__religious_zionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_sovereignty_palestine__religious_zionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.85 because the claim excludes negotiation over the land itself: no price, compensation, or treaty converts the title, so the transfer away from Palestinian holders operates without a reciprocal constraint. Suppression at 0.78 reflects the coercive infrastructure needed to hold that position: military administration, permit and checkpoint regimes, settlement planning, and the policing of protest and boycott. Suppression is a raw structural property and is not scaled by scope; only extractiveness is scaled in the engine's computation. Theater at 0.42: the liturgical and legal activity is real, but a growing share of messianic language accompanies settlement budgets rather than directing them, and the interval series shows that share rising from 0.18 to 0.42. Accessibility collapse at 0.68: partition, a binational state, and a secular state remain thinkable and are actively discussed, but within the reading they are ruled out categorically rather than weighed. Resistance at 0.70: Palestinian opposition, international legal process, and dissent inside the Jewish community, including the haredi objection made from the same texts. All three tracked metrics share one time grid (1948, 1967, 1977, 1995, 2009, 2024) so no metric is backfilled with an end-state value at an earlier time.
 *
 * PERSPECTIVAL GAP:
 *   From the movement's seat the arrangement is a return, a commandment, and a coordination of a people across generations: nothing is extracted, something is restored. From a Palestinian resident's seat under administration, the same structure is a permit regime with no exit and no voice, and the theological language is precisely the part that makes it non-negotiable. From the haredi seat it is a religious error: the same covenant affirmed, the state denied. From the state's seat it is a coalition price plus a security rationale that cannot be cleanly separated from the claim. The engine computes these divergences from power and exit options; the reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The reading's own accounting places the Jewish people as covenant beneficiary, so the covenant community is declared beneficiary and computes toward d = 0. The movement holds agenda power and a constrained exit (it cannot leave the project without dissolving its messianic premise), which keeps it near the beneficiary end while it carries real costs in military service and political risk. Palestinians under administration are declared victims: powerless, trapped, generational horizon, regional scope, which places them nearest d = 1. Palestinian citizens have voice and mobility inside the state (moderate power, constrained exit), so they sit lower than the trapped residents but well above the midpoint. Haredi dissenters are identity-locked rather than mobile but are excluded from the moral calculus, so their position is not a beneficiary one either. No directionality overrides are used: the beneficiary/victim declarations plus exit options already separate the seats, and an override keyed to a power atom would apply to every agent holding that atom and blur the distinction it was meant to sharpen.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint's mandate is return and refuge. Read one way it is satisfied: a state exists, absorbs refugees, and sustains religious life. Read another way it has been displaced by a territorial mission whose success criterion is maximal land control, which the founding problem never required. Classifying the constraint as rope would let the genuine coordination absorb the extraction; classifying it as snare would erase the real identity coordination the covenant performs even for members who reject the maximalist reading. Tangled rope names the hybrid. The piton question is answered negatively: there is concentrated capture in settlement institutions, budgets, and coalition power, so this is not an inert vestige nobody profits from. The founding-problem status is authored contested rather than dead, and the disappearance verdict is world_rearranges, so the mismatch signature (dead plus world_rearranges) does not fire here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_axis,
    'This constraint is the religious_zionist_reading of the kernel jewish_sovereignty_palestine; where exactly do the sibling readings diverge structurally from it?',
    'Compare this reading''s normative ground (divine covenant title), beneficiary calculus (covenant community), and land-negotiability (non-negotiable) against the sibling declarations: liberal_nationalist (self-determination right, partition legitimate), cultural_zionist (spiritual center, sovereignty optional), post_zionist (civic equality after statehood), settler_colonial (displacement regime regardless of intent).',
    'The divergence is located at the title''s normative ground and at the victim/beneficiary calculus. A reading that admits Palestinian national claims or grounds title in secular self-determination would compute materially lower extractiveness and a different seat classification for the same kernel, without any change in the underlying historical facts.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_axis, conceptual, 'Committer axis: where the sibling readings of the same kernel diverge from this one.').

omega_variable(
    covenant_title_or_security_rationale,
    'Is the land''s non-negotiability actually driven by covenantal conviction, or does theology supply post-hoc legitimation for security and demographic logic?',
    'Compare territorial positions across periods when security conditions change; examine settlement motivation surveys and coalition voting records; test whether religious parties accept withdrawals when security arguments favor them.',
    'If theology is post-hoc, the constraint''s coordination function is identity maintenance rather than covenant obligation, and the coordination half of the tangled_rope classification weakens considerably, moving the structure toward the snare end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(covenant_title_or_security_rationale, empirical, 'Whether covenant conviction drives territorial policy or legitimates it after the fact.').

omega_variable(
    partition_legitimacy_trajectory,
    'Is the rejection of partition ascendant or marginal within the Israeli Jewish polity over the interval?',
    'Survey series on support for a Palestinian state and for territorial compromise; coalition composition over time; the fate of withdrawal proposals, including Gaza in 2005 and later initiatives.',
    'Ascendance would push the extractiveness series upward and support treating the maximalist claim as the operative constraint; marginality would mean the measured extraction is carried by the state''s general security logic rather than by the religious reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(partition_legitimacy_trajectory, empirical, 'Whether the no-partition position is ascendant or marginal.').

omega_variable(
    covenant_community_boundary,
    'Who counts inside the covenant community for the beneficiary calculus: matrilineal descent, converts, secular Jews, or only the observant?',
    'Examine the reading''s halakhic boundary criteria and how state institutions apply them, including the Law of Return, conversion disputes, and marriage registration.',
    'A narrow boundary concentrates the benefit and raises effective extraction for excluded members of the same population; a broad boundary spreads it. The boundary also decides whether secular Jews are beneficiaries or payers of this constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(covenant_community_boundary, conceptual, 'Scope of the beneficiary community in the reading''s own accounting.').

omega_variable(
    palestinian_presence_in_moral_calculus,
    'Are Palestinian residents counted as moral subjects in the reading''s frame, as a test of faithfulness, or as a demographic threat?',
    'Read rabbinic responsa and political doctrine on non-Jewish residents, and compare the doctrine against administrative practice on land, movement, and legal status.',
    'If they are cast as a test of faithfulness, the extraction is a byproduct of a duty; if purely as demographic threat, the extractive structure sits closer to the snare end and the coordination story is weaker cover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(palestinian_presence_in_moral_calculus, conceptual, 'Status of Palestinians in the reading''s moral calculus.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_sovereignty_palestine__religious_zionist_reading, 1948, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t1948, jewish_sovereignty_palestine__religious_zionist_reading, theater_ratio, 1948, 0.18).
narrative_ontology:measurement(jewi_tr_t1967, jewish_sovereignty_palestine__religious_zionist_reading, theater_ratio, 1967, 0.26).
narrative_ontology:measurement(jewi_tr_t1977, jewish_sovereignty_palestine__religious_zionist_reading, theater_ratio, 1977, 0.32).
narrative_ontology:measurement(jewi_tr_t1995, jewish_sovereignty_palestine__religious_zionist_reading, theater_ratio, 1995, 0.36).
narrative_ontology:measurement(jewi_tr_t2009, jewish_sovereignty_palestine__religious_zionist_reading, theater_ratio, 2009, 0.39).
narrative_ontology:measurement(jewi_tr_t2024, jewish_sovereignty_palestine__religious_zionist_reading, theater_ratio, 2024, 0.42).

% Extraction over time
narrative_ontology:measurement(jewi_be_t1948, jewish_sovereignty_palestine__religious_zionist_reading, base_extractiveness, 1948, 0.6).
narrative_ontology:measurement(jewi_be_t1967, jewish_sovereignty_palestine__religious_zionist_reading, base_extractiveness, 1967, 0.7).
narrative_ontology:measurement(jewi_be_t1977, jewish_sovereignty_palestine__religious_zionist_reading, base_extractiveness, 1977, 0.74).
narrative_ontology:measurement(jewi_be_t1995, jewish_sovereignty_palestine__religious_zionist_reading, base_extractiveness, 1995, 0.78).
narrative_ontology:measurement(jewi_be_t2009, jewish_sovereignty_palestine__religious_zionist_reading, base_extractiveness, 2009, 0.81).
narrative_ontology:measurement(jewi_be_t2024, jewish_sovereignty_palestine__religious_zionist_reading, base_extractiveness, 2024, 0.85).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t1948, jewish_sovereignty_palestine__religious_zionist_reading, suppression_requirement, 1948, 0.5).
narrative_ontology:measurement(jewi_su_t1967, jewish_sovereignty_palestine__religious_zionist_reading, suppression_requirement, 1967, 0.6).
narrative_ontology:measurement(jewi_su_t1977, jewish_sovereignty_palestine__religious_zionist_reading, suppression_requirement, 1977, 0.65).
narrative_ontology:measurement(jewi_su_t1995, jewish_sovereignty_palestine__religious_zionist_reading, suppression_requirement, 1995, 0.71).
narrative_ontology:measurement(jewi_su_t2009, jewish_sovereignty_palestine__religious_zionist_reading, suppression_requirement, 2009, 0.75).
narrative_ontology:measurement(jewi_su_t2024, jewish_sovereignty_palestine__religious_zionist_reading, suppression_requirement, 2024, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_sovereignty_palestine__religious_zionist_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__religious_zionist_reading, jewish_sovereignty_palestine__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__religious_zionist_reading, jewish_sovereignty_palestine__cultural_zionist_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the jewish_sovereignty_palestine family: the same kernel read five ways. The religious reading is linked to the liberal-nationalist and cultural-zionist readings because it structurally pressures their legitimacy space (it removes partition and the non-sovereign cultural center as acceptable outcomes), while it coexists with the post-Zionist and settler-colonial readings as competing accounts held by different parties. Each sibling carries its own epsilon; family links do not average them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
