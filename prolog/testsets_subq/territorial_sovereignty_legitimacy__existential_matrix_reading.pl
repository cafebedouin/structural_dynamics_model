% ============================================================================
% CONSTRAINT STORY: territorial_sovereignty_legitimacy__existential_matrix_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_sovereignty_legitimacy__existential_matrix_reading, []).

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
 *   constraint_id: territorial_sovereignty_legitimacy__existential_matrix_reading
 *   human_readable: Territorial Sovereignty Legitimacy (Existential Matrix Reading)
 *   domain: political/international-relations
 *
 * SUMMARY:
 *   The constraint is the territorial-sovereignty legitimacy arrangement over
 *   the land between the Jordan and the Mediterranean, read here
 *   existentially: what makes a sovereignty claim effective is not its
 *   juridical warrant but whether it secures a people's collective survival
 *   and identity expression. Under this reading, legal title, historical
 *   argument, and recognition are narration layered over the operative
 *   driver, which is each collective's fear that loss of territorial control
 *   means loss of the conditions of its existence. Because each side
 *   experiences the other's control as an existential threat, the structure
 *   is zero-sum by construction, and any compromise asks each party to accept
 *   exactly the vulnerability it exists to prevent. One sovereignty apparatus
 *   administers the whole territory; the population under it lives without
 *   citizenship in that state; security and war costs distribute across both
 *   societies; and external patrons capture strategic leverage from
 *   continuation.
 *
 * KEY AGENTS:
 *   - israeli_state_sovereignty_apparatus: administers the whole territory and sets the rules (institutional/constrained)
 *   - palestinian_national_movement: rival sovereignty claimant that also administers fragments (organized/constrained)
 *   - palestinian_civilian_population: administered population and primary cost bearer (powerless/trapped)
 *   - israeli_civil_society: security recipient and war cost bearer (organized/constrained)
 *   - israeli_settler_population: consumes contested land under state protection (organized/mobile)
 *   - external_patron_states: supply arms, funding, and cover in exchange for leverage (powerful/arbitrage)
 *   - two_state_compromise_constituency: advocates a vulnerability it cannot make safe (moderate/constrained)
 *   - international_legal_institutions: render judgment without enforcement capacity (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_sovereignty_legitimacy__existential_matrix_reading, 0.78).
domain_priors:suppression_score(territorial_sovereignty_legitimacy__existential_matrix_reading, 0.82).
domain_priors:theater_ratio(territorial_sovereignty_legitimacy__existential_matrix_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__existential_matrix_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__existential_matrix_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__existential_matrix_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__existential_matrix_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__existential_matrix_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_sovereignty_legitimacy__existential_matrix_reading, tangled_rope).
narrative_ontology:human_readable(territorial_sovereignty_legitimacy__existential_matrix_reading, "Territorial Sovereignty Legitimacy (Existential Matrix Reading)").
narrative_ontology:topic_domain(territorial_sovereignty_legitimacy__existential_matrix_reading, "political/international-relations").

domain_priors:requires_active_enforcement(territorial_sovereignty_legitimacy__existential_matrix_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_sovereignty_legitimacy__existential_matrix_reading, '79f8a2f2-e55b-4338-acf0-61adc41663c3').
narrative_ontology:cs_kernel_codification('79f8a2f2-e55b-4338-acf0-61adc41663c3', formalized).
narrative_ontology:cs_authority_grounding('79f8a2f2-e55b-4338-acf0-61adc41663c3', extraction).
narrative_ontology:cs_interpretation_layer_present('79f8a2f2-e55b-4338-acf0-61adc41663c3').
narrative_ontology:cs_reading_relation('79f8a2f2-e55b-4338-acf0-61adc41663c3', territorial_sovereignty_legitimacy__covenant_continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('79f8a2f2-e55b-4338-acf0-61adc41663c3', territorial_sovereignty_legitimacy__self_determination_reading, influences).
narrative_ontology:cs_axiom('79f8a2f2-e55b-4338-acf0-61adc41663c3', foundational, territorial_control_preconditions_collective_existence).
narrative_ontology:cs_axiom_status(territorial_control_preconditions_collective_existence, holdable).
narrative_ontology:cs_axiom_grounding('79f8a2f2-e55b-4338-acf0-61adc41663c3', territorial_control_preconditions_collective_existence, empirically_contingent).
narrative_ontology:cs_axiom('79f8a2f2-e55b-4338-acf0-61adc41663c3', foundational, juridical_legitimation_is_epiphenomenal).
narrative_ontology:cs_axiom_status(juridical_legitimation_is_epiphenomenal, holdable).
narrative_ontology:cs_axiom_grounding('79f8a2f2-e55b-4338-acf0-61adc41663c3', juridical_legitimation_is_epiphenomenal, empirically_contingent).
narrative_ontology:cs_axiom('79f8a2f2-e55b-4338-acf0-61adc41663c3', secondary, territorial_compromise_produces_intolerable_vulnerability).
narrative_ontology:cs_axiom_status(territorial_compromise_produces_intolerable_vulnerability, holdable).
narrative_ontology:cs_axiom_grounding('79f8a2f2-e55b-4338-acf0-61adc41663c3', territorial_compromise_produces_intolerable_vulnerability, instrumental).
narrative_ontology:cs_reference_frame('79f8a2f2-e55b-4338-acf0-61adc41663c3', existential_territorial_security).
narrative_ontology:cs_drift_state('79f8a2f2-e55b-4338-acf0-61adc41663c3', post_oslo_contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('79f8a2f2-e55b-4338-acf0-61adc41663c3', '').
narrative_ontology:cs_kernel_id(territorial_sovereignty_legitimacy__existential_matrix_reading, territorial_sovereignty_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_state_sovereignty_apparatus).
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_civil_society).
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_settler_population).
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__existential_matrix_reading, external_patron_states).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__existential_matrix_reading, palestinian_civilian_population).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__existential_matrix_reading, palestinian_national_movement).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_civil_society).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the territory between the Jordan and the sea: borders, permits, military government, settlement planning, policing, and the legal machinery that ratifies the arrangement. Justifies itself through security necessity and historical right. It can change the arrangement's form but cannot relinquish the existential stakes it has claimed without appearing to gamble the collective's survival; internal politics punish any concession framed as exposure. It collects sovereignty, land control, and revenue, and bears war costs and international legal exposure.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_state_sovereignty_apparatus, agenda_setter,
    institutional, generational, constrained, regional).

% Claims sovereignty over the same territory and administers fragmented enclaves with limited powers. Bears land loss, movement restrictions, and military rule while retaining the capacity to reject or accept frameworks. Its factions split between armed resistance and negotiated statehood, and both framings treat territorial control as the condition of survival. It has accepted partition in principle while experiencing every framework as further reduction.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, palestinian_national_movement, payer,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(territorial_sovereignty_legitimacy__existential_matrix_reading, palestinian_national_movement, agenda_setter).

% Lives under military administration without citizenship in the administering state. Bears closures, land expropriation, demolition, detention, and war. Exit is practically unavailable: neighboring states do not absorb mass transfer, and emigration reads as abandoning the collective claim. Its survival is the existential stake the arrangement names, and its vulnerability is where the arrangement's costs concentrate.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, palestinian_civilian_population, payer,
    powerless, generational, trapped, local).

% Receives security, national identity, and economic stability from the arrangement, and pays conscription, attacks, war casualties, and international delegitimation. Emigration is available, though most experience it as abandonment. The society oscillates between vulnerability anxiety and confidence, and its security is genuinely served and genuinely eroded by the same structure.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_civil_society, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_civil_society, payer).

% Occupies contested land under state protection: subsidized housing, water, roads, and dedicated security. Its presence shifts the territorial facts any compromise would have to reverse. Exit is materially available, since many hold second passports, but is ideologically closed; the settlement project converts existential discourse into physical acquisition.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_settler_population, beneficiary,
    organized, generational, mobile, regional).

% Supply arms, funding, and diplomatic cover, and collect strategic leverage, domestic political alignment, and defense-industrial returns from the conflict's continuation. They bear little of the cost and can shift position at relatively low cost to themselves. Their interest in continuation is a structural support the reading identifies beneath the existential frame.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, external_patron_states, beneficiary,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(territorial_sovereignty_legitimacy__existential_matrix_reading, external_patron_states, agenda_setter).

% Negotiators, peace organizations, and third-party mediators who would accept the vulnerability the reading says neither driving seat can accept. They are outside the effective conversation: they can propose frameworks but cannot supply the security guarantees that would make vulnerability survivable. Their proposals recur and their influence on the arrangement's operation is marginal.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, two_state_compromise_constituency, excluded,
    moderate, biographical, constrained, global).

% Courts, treaty bodies, and the UN system that rule on occupation, settlements, and self-determination. Their judgments are real speech but not drivers: they alter legitimacy language and legal exposure while leaving territorial control unchanged. They hold the record against which the arrangement's own legal claims can be measured.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__existential_matrix_reading, international_legal_institutions, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_sovereignty_legitimacy__existential_matrix_reading, israeli_state_sovereignty_apparatus).
narrative_ontology:fixing_cost_class(territorial_sovereignty_legitimacy__existential_matrix_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides each national collective a territorial frame in which physical security, self-governance, and collective identity can be maintained: sovereignty over territory is the mechanism by which a people can persist as a people and express who it is.
% TRANSFER_FUNCTION: Transfers control over land, water, movement, and population from the administered Palestinian population to the administering state and its settlement and security structures, while distributing security burdens and war costs across both civil societies and strategic leverage to external patrons.
% ABSENT_VOICES: Palestinian refugees and the diaspora, whose return claims are existential for both sides and who sit at no negotiating table; civilians on both sides who bear the war and are represented by leaders who cannot accept vulnerability; and the compromise constituency, which would accept vulnerability but cannot supply the guarantees that would make it safe. They are outside the room because the seats that set the agenda are structurally unable to accept the risk.
% DISAPPEARANCE_RATIONALE: If the sovereignty contest vanished overnight, borders, citizenship, military deployment, settlement, refugee status, and the regional alliance structure would reorganize within a generation; the populations are partly constituted by the arrangement. What might persist is the underlying security dilemma between two national communities, which is why the verdict concerns the arrangement rather than the disposition.
% FOUNDING_PROBLEM: How to secure the collective survival and self-determination of two national peoples whose claims cover the same territory, when each experiences the other's control as a threat to its existence.
% FOUNDING_PROBLEM_CORROBORATION: The administering state attests that the problem is live and unresolved, citing security threats. The Palestinian national movement attests that the original problem has been inverted: the population it was meant to protect is now the one bearing occupation. Outside the benefiting parties, international legal institutions (UN bodies, the International Court of Justice's 2024 advisory opinion, human rights organizations), historians of both national traditions, and third-party mediators corroborate that neither people's security has been satisfied and that the contested framing is itself part of the arrangement. No party outside the beneficiary set attests that the founding problem is solved.
narrative_ontology:disappearance_verdict(territorial_sovereignty_legitimacy__existential_matrix_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_sovereignty_legitimacy__existential_matrix_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_sovereignty_legitimacy__existential_matrix_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_sovereignty_legitimacy__existential_matrix_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_sovereignty_legitimacy__existential_matrix_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_sovereignty_legitimacy__existential_matrix_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_sovereignty_legitimacy__existential_matrix_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_sovereignty_legitimacy__existential_matrix_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for how the arrangement operates, not for the legitimacy story it tells. Extractiveness is high (0.78) because control over land, water, movement, labor, and population flows one way toward the administering power; suppression is higher (0.82) because persistence rests on military administration, closures, detention, and denied exit rather than consent. Theater is moderate-high (0.55): negotiation rounds, legal opinions, and recognition rituals are elaborated far beyond their demonstrated effect on operation, though security administration is real work. Accessibility collapse (0.60) is moderate because alternatives (shared state, partition, confederation) remain thinkable, but each requires the vulnerability the reading says neither side can accept. Resistance (0.72) is high from the administered population and from international actors. The interval indexes 0 as the establishment of unified administration over the whole territory and 30 as the contemporary war period, in roughly decade-scale units; all three series share one grid so every tracked metric is authored at every time point. Claimed type is tangled_rope: the arrangement genuinely coordinates security, governance, and identity for each collective while transferring land and control asymmetrically. The high-end metrics would compute a more extractive profile from the administered seat; that divergence between the claimed type and the seat-level computation is the measurement the story exists to take. Receipt: the extraction accrues to the sovereignty apparatus (sovereignty, land control, revenue), with settlers and patrons as secondary beneficiaries; fixing is prohibitive because any settlement must supply the security guarantees the existential structure says cannot be supplied.
 *
 * PERSPECTIVAL GAP:
 *   From the administering seat the arrangement computes as coordination it provides, with beneficiary directionality: security, governance, continuity. From the administered population's seat the same arrangement computes as extraction without coordination benefit and without exit. From the settler seat it is subsidy. From the patron seat it is leverage at low cost. From the legal-institution seat it is observation without consequence. The engine derives these from the declared structure; the authored legitimacy claims do not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries derive low directionality: the sovereignty apparatus collects control and revenue; the settler population collects land and security subsidies; civil society collects security and national identity; patron states collect leverage and defense-industrial returns. Victims derive high directionality: the administered civilian population carries concentrated costs with no exit, and the national movement carries the collective denial of sovereignty. The administering seat also bears war costs and legal exposure, but its structural position toward this constraint remains beneficiary-side; no override is authored because the beneficiary and victim declarations already carry the differentiation the derivation needs.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding mandate is collective security for two peoples, and the reading's claim is that the mandate has not died: both securities remain unresolved, so this is not a zombie structure with a theatrical remainder. What has drifted is implementation: administration serves territorial expansion while each crisis renews the security justification, which is why theater is moderate rather than low. The hybrid classification keeps the coordination component visible, preventing a mislabel of the whole as pure extraction from the dominant side's seat, while the high suppression and one-way transfer keep the extraction visible, preventing a mislabel as pure coordination from the same seat. If the founding problem were ever dead while the arrangement persisted, the genealogy mismatch check should flag capture; this reading contests that it is dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dependence,
    'Is this arrangement''s classification invariant across the kernel''s readings, or does it depend on which reading of territorial sovereignty legitimacy is adopted?',
    'Compile the sibling readings as separate constraints over the same referent and compare their authored epsilon, beneficiary sets, and stakeholder directionalities; material divergence establishes reading-dependence.',
    'If epsilon diverges across readings, this story measures only the existential reading''s constraint, and cross-reading comparisons must not be read as the range of a single constraint.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_dependence, conceptual, 'This constraint is one reading (existential_matrix_reading) of the territorial_sovereignty_legitimacy kernel; sibling readings locate legitimacy elsewhere and instantiate different constraints over the same referent.').

omega_variable(
    legitimacy_epiphenomenality,
    'Are juridical legitimacy claims epiphenomenal relative to existential drivers, or do legal recognition, court rulings, and third-party sanctions independently shape the arrangement''s operation?',
    'Compare material conduct (land control, mobility, settlement, military administration) before and after legal events with measurable international effects: advisory opinions, arrest warrants, arms-transfer suspensions, recognition decisions.',
    'If juridical events produce durable material change, the zero-sum premise weakens and the suppression and extraction estimates should be revised downward; if they produce only language change, the reading is corroborated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_epiphenomenality, empirical, 'Whether legal legitimacy has independent causal force or is narration over existential drivers.').

omega_variable(
    extraction_symmetry,
    'Is the extraction concentrated on one national population by an administering power, or borne symmetrically by two locked populations?',
    'Structured comparison across the two populations of mobility restrictions, land control, casualties, citizenship rights, detention, and economic access.',
    'Concentration supports target directionality for the administered population and beneficiary directionality for the administering seats; symmetry would flatten the directionality spread and move the claimed type toward mutual coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_symmetry, empirical, 'Whether the arrangement''s costs are asymmetric or mutual.').

omega_variable(
    existential_need_construction,
    'Is territorial control a genuine precondition of collective survival and identity expression, or a nationalist construction that produces the need it claims to satisfy?',
    'Comparative cases of national communities that maintained identity without sovereign territorial control (diaspora, federated minorities) against those that did not, plus longitudinal identity measures before and after territorial loss.',
    'If the need is substantially constructed, the coordination component is weaker and the arrangement sits closer to pure extraction sustained by ideology; if it is robust, the hybrid reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(existential_need_construction, conceptual, 'Whether the existential premise is a structural fact or an ideological production.').

omega_variable(
    compromise_stability,
    'Are territorial compromise frameworks structurally unstable because neither side can accept vulnerability, or do they fail for contingent reasons such as leadership, spoilers, settlements, and external patrons?',
    'Compare the record of negotiated frameworks (Camp David, Oslo, Taba, Annapolis, the Abraham Accords) and the reasons each failed or held, including a counterfactual analysis of whether credible security guarantees were available and declined.',
    'Structural instability supports the reading''s core claim and a prohibitive fixing cost; contingency supports a lower fixing cost and a more transitional classification of the compromise attempts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compromise_stability, empirical, 'Whether compromise fails structurally or contingently.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_sovereignty_legitimacy__existential_matrix_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tsl_existential_matrix_tr_t0, territorial_sovereignty_legitimacy__existential_matrix_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(tsl_existential_matrix_tr_t6, territorial_sovereignty_legitimacy__existential_matrix_reading, theater_ratio, 6, 0.35).
narrative_ontology:measurement(tsl_existential_matrix_tr_t12, territorial_sovereignty_legitimacy__existential_matrix_reading, theater_ratio, 12, 0.4).
narrative_ontology:measurement(tsl_existential_matrix_tr_t18, territorial_sovereignty_legitimacy__existential_matrix_reading, theater_ratio, 18, 0.45).
narrative_ontology:measurement(tsl_existential_matrix_tr_t24, territorial_sovereignty_legitimacy__existential_matrix_reading, theater_ratio, 24, 0.5).
narrative_ontology:measurement(tsl_existential_matrix_tr_t30, territorial_sovereignty_legitimacy__existential_matrix_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(tsl_existential_matrix_be_t0, territorial_sovereignty_legitimacy__existential_matrix_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(tsl_existential_matrix_be_t6, territorial_sovereignty_legitimacy__existential_matrix_reading, base_extractiveness, 6, 0.57).
narrative_ontology:measurement(tsl_existential_matrix_be_t12, territorial_sovereignty_legitimacy__existential_matrix_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement(tsl_existential_matrix_be_t18, territorial_sovereignty_legitimacy__existential_matrix_reading, base_extractiveness, 18, 0.67).
narrative_ontology:measurement(tsl_existential_matrix_be_t24, territorial_sovereignty_legitimacy__existential_matrix_reading, base_extractiveness, 24, 0.72).
narrative_ontology:measurement(tsl_existential_matrix_be_t30, territorial_sovereignty_legitimacy__existential_matrix_reading, base_extractiveness, 30, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(tsl_existential_matrix_su_t0, territorial_sovereignty_legitimacy__existential_matrix_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(tsl_existential_matrix_su_t6, territorial_sovereignty_legitimacy__existential_matrix_reading, suppression_requirement, 6, 0.56).
narrative_ontology:measurement(tsl_existential_matrix_su_t12, territorial_sovereignty_legitimacy__existential_matrix_reading, suppression_requirement, 12, 0.64).
narrative_ontology:measurement(tsl_existential_matrix_su_t18, territorial_sovereignty_legitimacy__existential_matrix_reading, suppression_requirement, 18, 0.7).
narrative_ontology:measurement(tsl_existential_matrix_su_t24, territorial_sovereignty_legitimacy__existential_matrix_reading, suppression_requirement, 24, 0.75).
narrative_ontology:measurement(tsl_existential_matrix_su_t30, territorial_sovereignty_legitimacy__existential_matrix_reading, suppression_requirement, 30, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_sovereignty_legitimacy__existential_matrix_reading, identity_coordination).
narrative_ontology:affects_constraint(territorial_sovereignty_legitimacy__existential_matrix_reading, covenant_continuity_reading).
narrative_ontology:affects_constraint(territorial_sovereignty_legitimacy__existential_matrix_reading, self_determination_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the territorial_sovereignty_legitimacy constraint family. The kernel decomposes into separate readings, each with its own epsilon, beneficiaries, and stakeholders, because each locates legitimacy at a different referent and their epsilon values may differ materially under the epsilon-invariance principle. Family members are linked rather than merged into a single story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
