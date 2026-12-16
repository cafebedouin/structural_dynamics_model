% ============================================================================
% CONSTRAINT STORY: jewish_self_determination__diasporist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_self_determination__diasporist_reading, []).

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
 *   constraint_id: jewish_self_determination__diasporist_reading
 *   human_readable: State-Centered Organization of Jewish Self-Determination (Diasporist Reading)
 *   domain: political_philosophy/nationalism_studies
 *
 * SUMMARY:
 *   This constraint is one reading of the contested kernel
 *   jewish_self_determination: the diasporist reading, which holds that
 *   Jewish collective survival and flourishing are best secured through
 *   diaspora pluralism and minority rights rather than territorial
 *   sovereignty, and that Zionism is a dangerous deviation tying Jewish fate
 *   to a militarized state. The constraint it reads is the standing
 *   arrangement: the institutional configuration through which Jewish
 *   collective self-determination is actually exercised today, centered on
 *   the state of Israel and administered in the diaspora by communal
 *   federations and their partner organizations. The reading does not deny
 *   that the arrangement coordinates real Jewish life; it holds that the same
 *   structure draws loyalty, money, and people from diaspora communities,
 *   disciplines those who refuse the state-centered frame, and concentrates
 *   Jewish fate in a single militarized territory. The claim (tangled_rope)
 *   and the metrics are authored independently: the type records what I
 *   believe is structurally true, the numbers record what I believe is
 *   descriptively true, and the engine is free to disagree with the claim.
 *
 * KEY AGENTS:
 *   - israeli_state_institutions: Primary recipient (institutional/mobile) â receives diaspora resources, legitimacy, and people
 *   - communal_federation_leadership: Administrator (institutional/mobile) â runs the diaspora apparatus and sets the boundary of legitimate speech
 *   - diaspora_pluralist_communities: Bearer with incidental benefit (moderate/constrained) â sustain non-state-centered Jewish life on residual resources
 *   - dissident_jews_critical_of_zionism: Bearer (powerless/identity_locked) â disciplined for refusing the state-centered frame
 *   - diaspora_jews_generally: Dual position (moderate/constrained) â receive communal goods and carry the costs
 *   - jews_in_israel: Bearer (organized/constrained) â carry the concentration of collective fate
 *   - host_state_governments: External setter (institutional/mobile) â define the minority-rights terms on which diaspora life depends
 *   - palestinians_under_state_rule: Not in the conversation (powerless/trapped) â governed by the apparatus this reading criticizes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_self_determination__diasporist_reading, 0.55).
domain_priors:suppression_score(jewish_self_determination__diasporist_reading, 0.63).
domain_priors:theater_ratio(jewish_self_determination__diasporist_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_self_determination__diasporist_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(jewish_self_determination__diasporist_reading, suppression_requirement, 0.63).
narrative_ontology:constraint_metric(jewish_self_determination__diasporist_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_self_determination__diasporist_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(jewish_self_determination__diasporist_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_self_determination__diasporist_reading, tangled_rope).
narrative_ontology:human_readable(jewish_self_determination__diasporist_reading, "State-Centered Organization of Jewish Self-Determination (Diasporist Reading)").
narrative_ontology:topic_domain(jewish_self_determination__diasporist_reading, "political_philosophy/nationalism_studies").

domain_priors:requires_active_enforcement(jewish_self_determination__diasporist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_self_determination__diasporist_reading, '26df37ba-dd2b-46c6-9703-1443403d70c2').
narrative_ontology:cs_kernel_codification('26df37ba-dd2b-46c6-9703-1443403d70c2', distributed).
narrative_ontology:cs_authority_grounding('26df37ba-dd2b-46c6-9703-1443403d70c2', practice).
narrative_ontology:cs_reading_relation('26df37ba-dd2b-46c6-9703-1443403d70c2', jewish_self_determination__liberal_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('26df37ba-dd2b-46c6-9703-1443403d70c2', jewish_self_determination__indigenous_return_reading, influences).
narrative_ontology:cs_reading_relation('26df37ba-dd2b-46c6-9703-1443403d70c2', jewish_self_determination__settler_colonial_reading, coexists_with).
narrative_ontology:cs_reading_relation('26df37ba-dd2b-46c6-9703-1443403d70c2', jewish_self_determination__religious_covenant_reading, coexists_with).
narrative_ontology:cs_axiom('26df37ba-dd2b-46c6-9703-1443403d70c2', foundational, self_determination_without_sovereignty).
narrative_ontology:cs_axiom_status(self_determination_without_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('26df37ba-dd2b-46c6-9703-1443403d70c2', self_determination_without_sovereignty, deontological).
narrative_ontology:cs_axiom('26df37ba-dd2b-46c6-9703-1443403d70c2', foundational, statehood_concentrates_and_militarizes_jewish_fate).
narrative_ontology:cs_axiom_status(statehood_concentrates_and_militarizes_jewish_fate, holdable).
narrative_ontology:cs_axiom_grounding('26df37ba-dd2b-46c6-9703-1443403d70c2', statehood_concentrates_and_militarizes_jewish_fate, empirically_contingent).
narrative_ontology:cs_reference_frame('26df37ba-dd2b-46c6-9703-1443403d70c2', diaspora_pluralist_peoplehood).
narrative_ontology:cs_drift_state('26df37ba-dd2b-46c6-9703-1443403d70c2', contemporary_state_centered_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('26df37ba-dd2b-46c6-9703-1443403d70c2', '').
narrative_ontology:cs_kernel_id(jewish_self_determination__diasporist_reading, jewish_self_determination).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_self_determination__diasporist_reading, israeli_state_institutions).
narrative_ontology:constraint_beneficiary(jewish_self_determination__diasporist_reading, communal_federation_leadership).
narrative_ontology:constraint_victim(jewish_self_determination__diasporist_reading, diaspora_pluralist_communities).
narrative_ontology:constraint_victim(jewish_self_determination__diasporist_reading, dissident_jews_critical_of_zionism).
narrative_ontology:constraint_victim(jewish_self_determination__diasporist_reading, jews_in_israel).
narrative_ontology:constraint_victim(jewish_self_determination__diasporist_reading, diaspora_jews_generally).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jewish_self_determination__diasporist_reading, diaspora_pluralist_communities).
narrative_ontology:constraint_beneficiary(jewish_self_determination__diasporist_reading, diaspora_jews_generally).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives diaspora philanthropy, political advocacy, and people, and supplies the vocabulary of 'Jewish interest' that communal bodies adopt. Can act unilaterally in ways that redefine the diaspora's situation overnight, while the diaspora can only respond.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, israeli_state_institutions, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__diasporist_reading, israeli_state_institutions, agenda_setter).

% Administers the diaspora communal apparatus: allocates budgets, convenes the relationship with the state, sets the boundary of legitimate communal speech, and employs the professional class that runs it. Could redirect resources at will, and bears little of the cost of the present configuration.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, communal_federation_leadership, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__diasporist_reading, communal_federation_leadership, beneficiary).

% Sustain non-state-centered Jewish life: language and cultural institutions, non-Zionist congregations, autonomist and Bundist-descended organizations. They draw on the same communal infrastructure that routes the bulk of resources elsewhere, sit at the margin of communal councils, and are genuinely transmitting Jewish life. Leaving the communal field means losing access to funding and facilities; staying means accepting a subordinate position.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, diaspora_pluralist_communities, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__diasporist_reading, diaspora_pluralist_communities, beneficiary).

% Excluded from communal platforms and funding, and routinely conflated with antisemitism for refusing the state-centered frame. They cannot leave Jewish identity to escape the communal field, and cannot leave the field without losing access to Jewish institutions. Their objection is registered but rarely admitted to the room where the terms of belonging are set.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, dissident_jews_critical_of_zionism, payer,
    powerless, biographical, identity_locked, national).

% Receive real goods from the apparatus: schools, welfare, community, ritual access, and a legible identity. Pay for them in donations, loyalty, and exposure to antisemitic reprisal that rises and falls with the conduct of a state they did not individually direct. Their identity options are bounded by what communal institutions offer.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, diaspora_jews_generally, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__diasporist_reading, diaspora_jews_generally, beneficiary).

% Bear conscription, war, and a personal-status regime administered by religious authorities, while the arrangement concentrates the fate of the whole collective in one territory. Emigration is legally available but read as betrayal; remaining means carrying the consequences of decisions made in their name.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, jews_in_israel, payer,
    organized, biographical, constrained, national).

% Set the legal terms of minority rights, citizenship, and anti-discrimination under which diaspora life proceeds, and can withdraw or extend protection independently of any Jewish institution. Their tolerance, not any internal Jewish arrangement, is the actual condition under which diaspora communities persist.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, host_state_governments, agenda_setter,
    institutional, generational, mobile, national).

% Live under a state structure built around another people's claim to self-determination. This reading's argument concerns Jewish survival and does not speak for them, though the military apparatus it criticizes is the same one that governs their lives. They are not in the conversation this reading describes.
narrative_ontology:constraint_stakeholder(jewish_self_determination__diasporist_reading, palestinians_under_state_rule, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_self_determination__diasporist_reading, israeli_state_institutions).
narrative_ontology:fixing_cost_class(jewish_self_determination__diasporist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains Jewish collective continuity across generations: a shared calendar, education, welfare, mutual aid, and a common identity that lets dispersed communities recognize obligations to one another without a shared territory or sovereign.
% TRANSFER_FUNCTION: Moves money, loyalty, and people from diaspora communities toward the state-centered apparatus (philanthropy, advocacy, emigration), and moves authority to define Jewish interest from the plurality of diaspora institutions to the state and its communal partners. Services, schooling, and welfare move back to diaspora Jews in return.
% ABSENT_VOICES: Palestinians living under the arrangement's jurisdiction are not part of the conversation in which 'Jewish interest' is defined. Jews who reject the state-centered frame are present but disciplined rather than heard. Unaffiliated Jews are treated as objects of outreach rather than as interlocutors.
% DISAPPEARANCE_RATIONALE: Federations, philanthropy, schools, advocacy organizations, and the state relationship would all reorganize within a generation, and diaspora Jewish identity would re-form around other institutions. Whether that reorganization would be a loss or a recovery is exactly what the readings dispute: this reading holds that Jewish life would re-form and might recover forms it has lost, while the state-centered view holds that the guarantor of collective survival would be gone.
% FOUNDING_PROBLEM: Diaspora Jewish existence under persistent antisemitism, legal exclusion, assimilation, and collective vulnerability after the destruction of European Jewry: how to secure the continuity, safety, and self-direction of a dispersed people without a sovereign center.
% FOUNDING_PROBLEM_CORROBORATION: The state-centered institutions attest that the problem is live and that sovereignty answers it, citing antisemitism and demographic decline; their attestation is internal to the beneficiary set. Outside it, host-state legal records and comparative minority-rights scholarship attest that diaspora security has tracked host-state legal protection more closely than any Jewish institutional arrangement, and the pluralist communities and dissident scholars attest that the state-centered answer has relocated the problem rather than solved it. No party outside the beneficiary set attests that the arrangement's present form is necessary to Jewish continuity.
narrative_ontology:disappearance_verdict(jewish_self_determination__diasporist_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_self_determination__diasporist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_self_determination__diasporist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_self_determination__diasporist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_self_determination__diasporist_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_self_determination__diasporist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_self_determination__diasporist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_self_determination__diasporist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.55) rather than extreme because the arrangement genuinely delivers continuity goods: schools, welfare, mutual aid, and a shared identity through which dispersed communities recognize obligations to one another. Suppression (0.63) is higher because persistence depends on boundary maintenance more than on participants' free preference: funding conditionality, platform exclusion, routine conflation of anti-Zionist dissent with antisemitism, and statutory constraints on boycott activity in some jurisdictions. Theater (0.48) is substantial: solidarity missions, commemoration programming, and dialogue formats consume a growing share of communal resources while routine transmission of language, text, and practice thins. Accessibility collapse (0.42) reflects that alternatives are not forbidden but are hard to reach: exit from the communal field is possible, exit from Jewish identity is not. Resistance (0.35) is real but marginal. All metrics share one time grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every examined point; the interval indexes the post-1948 development of the arrangement.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the state institutions and the federation leadership, the arrangement is a coordination achievement: a people sustained, a refuge maintained, a voluntary network that turns donations into schools, hospitals, and political capacity. From the dissident seat it is a loyalty regime that defines the terms of belonging and punishes refusal. From the Israeli seat it is simultaneously guarantor and burden: the same structure that secures the collective's future exposes it to war. From the pluralist communities' seat it is a funding architecture whose doors open mainly for state-aligned purposes. The reading does not adjudicate among these seats; it records that they diverge, and the divergence is itself part of the structure.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the state-centered institutions that receive diaspora philanthropy, political support, and people, and the communal leadership that administers the apparatus and holds professional authority over it. Payers are: diaspora pluralist communities, whose non-state-centered institutions live on the residual; dissident Jews, who bear disciplinary costs with identity-locked exit, since they cannot leave Jewishness to escape the communal field; Jews in Israel, on whom the arrangement concentrates fate under conscription and war; and ordinary diaspora Jews, who receive real goods and pay in donations, loyalty, and exposure to antisemitic reprisal correlated with the state's conduct. Host-state governments sit outside the beneficiary/payer split: they set the minority-rights terms on which diaspora life actually depends, which is why the reading treats their tolerance, not the state, as the real guarantor of diaspora survival.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the arrangement's founding mandate has outlived its function. I do not claim it is resolved: the founding problem (collective vulnerability of a dispersed people) is contested as to whether it is live, dead, or relocated. The serious alternative to my tangled_rope claim is the piton hypothesis: if the communal apparatus's coordination function has atrophied into commemoration and philanthropy transfer, then the arrangement persists by inertia and theater, no seat captures enough to maintain it, and no seat is hurt enough to fix it. I do not claim that, because money and loyalty demonstrably flow to specific seats, and a piton has no concentrated recipient while this arrangement has two. What the classification prevents is the opposite error: reading the arrangement as pure coordination ('this is just what community is') when the same structure does disciplinary work. If the pluralist institutions are right that the coordination function is being hollowed out, the honest classification migrates toward piton; the omega records the test.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dependence,
    'Which reading of the kernel jewish_self_determination is authoritative for classifying this arrangement? This constraint is the diasporist reading; sibling readings instantiate different constraints over the same kernel.',
    'Compare epsilon, beneficiary structure, and claimed type across the five readings as separate constraints rather than averaging them into one story with a measurement parameter.',
    'Under the indigenous_return, religious_covenant, or liberal_nationalist readings the arrangement would sit near rope or mountain, a people exercising a recognized right; under the settler_colonial reading the central victims would be Palestinians rather than Jews and the type would migrate toward snare. This story''s classification is valid only for the diasporist reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_dependence, conceptual, 'Reading-dependence of the kernel''s structural assessment').

omega_variable(
    coordination_function_atrophy,
    'Has the diaspora communal apparatus''s coordination function atrophied into commemoration and philanthropy transfer, or does it still reproduce Jewish life?',
    'Measure transmission outcomes independent of state-centered programming: language and text literacy, ritual practice rates, and participation in institutions not organized around the state.',
    'If atrophied, the arrangement is a piton with diffuse costs and no concentrated recipient; if functional, the extraction remains tangled with genuine coordination. This changes the type but not the reading''s assessment of the state-centered frame.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_function_atrophy, empirical, 'Whether the communal apparatus still coordinates Jewish continuity').

omega_variable(
    host_state_tolerance_primacy,
    'Is diaspora Jewish safety actually a function of host-state minority-rights regimes rather than of any internal Jewish institution?',
    'Comparative data on Jewish community security and vitality across host-state legal regimes, controlling for communal institution budgets.',
    'If host-state tolerance dominates, the diasporist reading''s core claim is confirmed and the state-centered arrangement contributes little to diaspora safety; if not, the state-centered reading gains force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(host_state_tolerance_primacy, empirical, 'Whether minority rights or communal institutions secure diaspora life').

omega_variable(
    capture_concentration,
    'Do the arrangement''s gains accrue concentratedly to state-centered institutions, or diffusely as identity goods to diaspora Jews?',
    'Budget-flow analysis of communal allocations, personnel, and legitimacy transfers, plus assessment of the professional class that administers them.',
    'Determines the gain_flow authoring and whether the arrangement is captured or merely inertial; a genuinely diffuse receipt would move the classification toward piton.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capture_concentration, empirical, 'Where the arrangement''s gains actually land').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_self_determination__diasporist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t0, jewish_self_determination__diasporist_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(jewi_tr_t6, jewish_self_determination__diasporist_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(jewi_tr_t12, jewish_self_determination__diasporist_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(jewi_tr_t18, jewish_self_determination__diasporist_reading, theater_ratio, 18, 0.42).
narrative_ontology:measurement(jewi_tr_t24, jewish_self_determination__diasporist_reading, theater_ratio, 24, 0.46).
narrative_ontology:measurement(jewi_tr_t30, jewish_self_determination__diasporist_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(jewi_be_t0, jewish_self_determination__diasporist_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(jewi_be_t6, jewish_self_determination__diasporist_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(jewi_be_t12, jewish_self_determination__diasporist_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(jewi_be_t18, jewish_self_determination__diasporist_reading, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(jewi_be_t24, jewish_self_determination__diasporist_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(jewi_be_t30, jewish_self_determination__diasporist_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t0, jewish_self_determination__diasporist_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(jewi_su_t6, jewish_self_determination__diasporist_reading, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(jewi_su_t12, jewish_self_determination__diasporist_reading, suppression_requirement, 12, 0.58).
narrative_ontology:measurement(jewi_su_t18, jewish_self_determination__diasporist_reading, suppression_requirement, 18, 0.61).
narrative_ontology:measurement(jewi_su_t24, jewish_self_determination__diasporist_reading, suppression_requirement, 24, 0.63).
narrative_ontology:measurement(jewi_su_t30, jewish_self_determination__diasporist_reading, suppression_requirement, 30, 0.63).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_self_determination__diasporist_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_self_determination__diasporist_reading, jewish_self_determination__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_self_determination__diasporist_reading, jewish_self_determination__indigenous_return_reading).
narrative_ontology:affects_constraint(jewish_self_determination__diasporist_reading, jewish_self_determination__settler_colonial_reading).
narrative_ontology:affects_constraint(jewish_self_determination__diasporist_reading, jewish_self_determination__religious_covenant_reading).

% DUAL FORMULATION NOTE:
% This is one of five readings of the kernel jewish_self_determination. The readings share the kernel but instantiate distinct constraints with distinct epsilon values and distinct beneficiary/victim structures; they are linked as a family rather than merged into one story. The diasporist reading is the only one that locates Jewish self-determination outside territory, which is why its victim set is intra-Jewish and its beneficiary set is state-centered.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
