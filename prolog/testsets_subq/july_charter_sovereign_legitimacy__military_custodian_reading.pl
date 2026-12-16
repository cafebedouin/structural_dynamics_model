% ============================================================================
% CONSTRAINT STORY: july_charter_sovereign_legitimacy__military_custodian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_july_charter_sovereign_legitimacy__military_custodian_reading, []).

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
 *   constraint_id: july_charter_sovereign_legitimacy__military_custodian_reading
 *   human_readable: July Charter Custodianship Clause (military-as-permanent-guardian reading)
 *   domain: political/legal/constitutional
 *
 * SUMMARY:
 *   The July Charter, adopted after the revolution, assigns the armed forces
 *   a permanent custodial role as the charter's final guarantor that
 *   legislation and elections remain within the revolutionary order. This
 *   story models the reading on which that clause is the charter's
 *   constitutive sovereignty provision rather than a transitional security
 *   arrangement: elected institutions are legitimate insofar as the custodian
 *   certifies them, political contestation is bounded by the security
 *   apparatus, and the military's institutional interests are constitutional
 *   rather than merely statutory. The constraint is claimed as tangled rope
 *   because the same clause that delivers a unified command also delivers a
 *   veto over political outcomes, and the two are not separable.
 *
 * KEY AGENTS:
 *   - military_custodian_council: agenda setter (institutional/arbitrage) - administers the custodial clauses and collects the decision rights they create
 *   - senior_officer_corps: beneficiary (organized/mobile) - collects budget share, prestige, and immunity
 *   - elected_legislature: payer (organized/constrained) - legislates under a veto it cannot reach
 *   - autonomous_political_parties: payer (moderate/constrained) - excluded from the certified ballot
 *   - student_movement: payer (powerless/constrained) - bears the coercive end of the arrangement
 *   - conscript_soldiers: payer (powerless/trapped) - supply the manpower the custodian's authority rests on without voice
 *   - exiled_opposition: excluded (moderate/trapped) - would contest the clause but cannot return
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(july_charter_sovereign_legitimacy__military_custodian_reading, 0.72).
domain_priors:suppression_score(july_charter_sovereign_legitimacy__military_custodian_reading, 0.81).
domain_priors:theater_ratio(july_charter_sovereign_legitimacy__military_custodian_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__military_custodian_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__military_custodian_reading, suppression_requirement, 0.81).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__military_custodian_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__military_custodian_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__military_custodian_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(july_charter_sovereign_legitimacy__military_custodian_reading, tangled_rope).
narrative_ontology:human_readable(july_charter_sovereign_legitimacy__military_custodian_reading, "July Charter Custodianship Clause (military-as-permanent-guardian reading)").
narrative_ontology:topic_domain(july_charter_sovereign_legitimacy__military_custodian_reading, "political/legal/constitutional").

domain_priors:requires_active_enforcement(july_charter_sovereign_legitimacy__military_custodian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(july_charter_sovereign_legitimacy__military_custodian_reading, '3fb0e585-de5f-4490-b5c1-56c61ac798fc').
narrative_ontology:cs_kernel_codification('3fb0e585-de5f-4490-b5c1-56c61ac798fc', fixed_text).
narrative_ontology:cs_authority_grounding('3fb0e585-de5f-4490-b5c1-56c61ac798fc', extraction).
narrative_ontology:cs_interpretation_layer_present('3fb0e585-de5f-4490-b5c1-56c61ac798fc').
narrative_ontology:cs_reading_relation('3fb0e585-de5f-4490-b5c1-56c61ac798fc', july_charter_sovereign_legitimacy__guided_nationalism_reading, coexists_with).
narrative_ontology:cs_reading_relation('3fb0e585-de5f-4490-b5c1-56c61ac798fc', july_charter_sovereign_legitimacy__secular_democratic_reading, forecloses).
narrative_ontology:cs_axiom('3fb0e585-de5f-4490-b5c1-56c61ac798fc', foundational, custodial_supremacy_over_elective_authority).
narrative_ontology:cs_axiom_status(custodial_supremacy_over_elective_authority, holdable).
narrative_ontology:cs_axiom_grounding('3fb0e585-de5f-4490-b5c1-56c61ac798fc', custodial_supremacy_over_elective_authority, instrumental).
narrative_ontology:cs_axiom('3fb0e585-de5f-4490-b5c1-56c61ac798fc', secondary, political_contestation_bounded_by_security_necessity).
narrative_ontology:cs_axiom_status(political_contestation_bounded_by_security_necessity, holdable).
narrative_ontology:cs_axiom_grounding('3fb0e585-de5f-4490-b5c1-56c61ac798fc', political_contestation_bounded_by_security_necessity, empirically_contingent).
narrative_ontology:cs_reference_frame('3fb0e585-de5f-4490-b5c1-56c61ac798fc', custodial_guardianship_framework).
narrative_ontology:cs_drift_state('3fb0e585-de5f-4490-b5c1-56c61ac798fc', contemporary_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3fb0e585-de5f-4490-b5c1-56c61ac798fc', '').
narrative_ontology:cs_kernel_id(july_charter_sovereign_legitimacy__military_custodian_reading, july_charter_sovereign_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__military_custodian_reading, military_custodian_council).
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__military_custodian_reading, senior_officer_corps).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__military_custodian_reading, elected_legislature).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__military_custodian_reading, autonomous_political_parties).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__military_custodian_reading, student_movement).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__military_custodian_reading, conscript_soldiers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the charter's custodial clauses: certifies that legislation conforms to the revolutionary order, screens candidates for elected office, and can suspend political activity in the name of stability. Bears no institutional cost for exercising the veto and can widen its own jurisdiction by interpretation. Collects the decision rights the arrangement produces.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, military_custodian_council, agenda_setter,
    institutional, generational, arbitrage, national).

% Holds command rank, budget lines, and commercial interests tied to the military's institutional share. Its members can retire, relocate, or move into civilian office, and they collect prestige and resources without carrying the political costs of the veto.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, senior_officer_corps, beneficiary,
    organized, biographical, mobile, national).

% Passes legislation that the custodian can annul or return, and its mandate is bounded in advance by what the custodian will certify. Bears the cost of appearing responsible for outcomes it does not control. Exit would mean abandoning office and constituency; the route to changing the arrangement runs through an amendment procedure the custodian supervises.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, elected_legislature, payer,
    organized, biographical, constrained, national).

% Organize outside the certified party list and are kept off ballots, denied permits, and watched. They bear the cost of bounded contestation: their programs cannot be tested at the polls. Exit into the certified system means dissolving their program; exit out of politics means abandoning their members.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, autonomous_political_parties, payer,
    moderate, biographical, constrained, national).

% University-based organizing that challenges the custodial order; meets campus security, disciplinary expulsion, arrest, and the closure of student associations. Has no formal channel to contest the custodial clause and absorbs the sharpest coercive end of the arrangement.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, student_movement, payer,
    powerless, biographical, constrained, national).

% Serve mandatory terms and supply the manpower that makes the custodian's authority credible, with no voice in how it is used. Leaving during service is criminalized, and the authority structure that assigns them is the one they would have to appeal to.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, conscript_soldiers, payer,
    powerless, biographical, trapped, national).

% Would contest the custodial clause in an open constitutional process but cannot return without arrest, so it argues from abroad. Its exclusion is what keeps the clause uncontested inside the domestic constitutional conversation.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, exiled_opposition, excluded,
    moderate, biographical, trapped, global).

% Study the charter as one of a family of post-revolutionary constitutions that entrench armed forces as custodians. They have no stake in the outcome and read the text at face value, documenting that the custodial clause is the structural feature separating this charter from civilian-supremacy constitutions.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__military_custodian_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(july_charter_sovereign_legitimacy__military_custodian_reading, military_custodian_council).
narrative_ontology:fixing_cost_class(july_charter_sovereign_legitimacy__military_custodian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a unified chain of command and a final arbiter in constitutional deadlock for a state that emerged from revolution with competing armed formations, no settled succession rule, and an external war threat. It answers the coordination question of who commands the armed forces and who decides when civilian institutions cannot.
% TRANSFER_FUNCTION: Moves political decision rights, budget share, and legal immunity from elected institutions and organized citizens to the military hierarchy, and moves legitimacy from electoral mandate to custodial duty.
% ABSENT_VOICES: Autonomous parties, the student movement, and the exiled opposition would contest the custodial clause in an open constitutional process; they are kept out by ballot screening, permit denial, arrest, and exile. Conscript soldiers would object to serving a custodian they cannot vote on, but have no channel inside the command structure.
% DISAPPEARANCE_RATIONALE: If the custodial clause vanished overnight, the veto over legislation and candidate screening would lapse, the certified party system would lose its gatekeeper, and the officer corps would lose its constitutional authority and budget claims. Competing centers of command would have to renegotiate authority, so the constitutional order would reorganize around whatever successor arbitration mechanism emerged.
% FOUNDING_PROBLEM: The post-revolutionary state had no settled command over competing armed formations and no accepted arbiter of constitutional disputes, while facing external war and internal factional rivalry.
% FOUNDING_PROBLEM_CORROBORATION: Senior officers attest that external and internal security threats keep the problem live. Outside the benefiting parties, comparative constitutional scholars and the exiled opposition attest that the command problem was resolved long ago and that the clause now protects the institution's political and economic position; the subordination of the elected legislature and the record of candidate screening corroborate the latter account.
narrative_ontology:disappearance_verdict(july_charter_sovereign_legitimacy__military_custodian_reading, world_rearranges).
narrative_ontology:founding_problem_status(july_charter_sovereign_legitimacy__military_custodian_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(july_charter_sovereign_legitimacy__military_custodian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(july_charter_sovereign_legitimacy__military_custodian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(july_charter_sovereign_legitimacy__military_custodian_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(july_charter_sovereign_legitimacy__military_custodian_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(july_charter_sovereign_legitimacy__military_custodian_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(july_charter_sovereign_legitimacy__military_custodian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the operation of the custodial arrangement, not from its stated purpose. Extractiveness (0.72 at interval end) is high because the custodian's decision rights remove political outcomes from electoral determination and because the officer corps' budget and commercial position is constitutionally shielded. Suppression (0.81) is higher still because persistence depends on candidate screening, permit denial, and coercive action against students rather than on the consent of the governed. Theater is moderate (0.35) rather than high: the command and defense-coordination functions are real, but the stability language increasingly describes a justification for political veto rather than an operational task. The claimed type and the metrics are authored independently of each other; the engine computes seat classifications from the structural data. The measurement series share one time grid so every tracked metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the custodian's position the charter is a coordination device protecting a fragile order from factional collapse. From the autonomous party or student position the same clauses are an enforced exclusion from the only arena where their claims could be tested. The elected legislature sits between: it is inside the arrangement, exercises real legislative power on matters the custodian leaves alone, and still cannot reach the question of the custodian's own authority.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the custodian council (collects the decision rights the arrangement creates) and the senior officer corps (collects budget share, prestige, immunity); both face low cost for using the arrangement, with the council in arbitrage and individual officers mobile. Victims are the elected legislature, autonomous parties, the student movement, and conscripts; each is declared in base_properties.victims and carries role payer in stakeholders[]. Their exit options differentiate them: the legislature and parties are constrained (exit means abandoning office or dissolving a program), students are constrained with the weakest protection, conscripts are trapped. Directionality follows from these declarations, with the trapped conscript nearest the full-target end and the beneficiary seats near the subsidy end. No explicit override is authored: an override is keyed to a power atom, and the `organized` atom covers both the officer corps and the legislature, so any override would misfit one of them. The coarseness is recorded here rather than patched.
 *
 * MANDATROPHY ANALYSIS:
 *   The custodial clause was founded on a command problem and a war emergency; the command problem is settled and the emergency has changed shape. Whether the clause has outlived its mandate is left contested rather than resolved by metric: founding_problem_status is contested and disappearance_verdict is world_rearranges, which does not produce the capture flag a dead status would. What prevents mislabeling is the separation of a real coordination component (defended by the custodian's own threat assessments and by the genuine deadlock-arbitration function) from a measurable extraction component (veto frequency plus the payers' exit options). Calling the arrangement pure extraction would discard the coordination; calling it pure coordination would discard the payers.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Is the custodial clause the charter''s constitutive sovereignty provision, or a security arrangement whose meaning changes when the charter''s sovereignty ground is read differently?',
    'Generate and compare the sibling readings of the same kernel against the same charter text; where two readings assign different beneficiary sets to the same clause, the clause''s structural meaning is reading-dependent.',
    'If sovereignty is read as popular rather than custodial, the military''s role shifts from guardian to subordinate agency, the beneficiary set moves from the officer corps to electoral coalitions, and the victim set narrows to those excluded by ordinary politics.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This story instantiates the military_custodian_reading of the July Charter kernel; sibling readings relocate the sovereignty ground and with it the beneficiary and victim sets.').

omega_variable(
    custodian_veto_frequency,
    'Does the custodian''s authority operate as a routine veto over legislative output and candidate access, or as a rarely exercised review that occasionally binds?',
    'Count annulments of legislation, candidate disqualifications, and suspensions of political activity across the interval, together with their published reasoning.',
    'Frequent and unexplained exercise would place the constraint nearer the extraction end for the payer seats; rare and reasoned exercise would support the coordination function and move the arrangement toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(custodian_veto_frequency, empirical, 'Whether custodial authority is a routine veto or an occasional review.').

omega_variable(
    security_justification_validity,
    'Is the stability and external-threat justification for permanent custody genuine, or does it persist after the threat has changed shape?',
    'Compare independent threat assessments against the custodian''s stated justification across the interval, and examine whether custodial interventions track security incidents or political challenges.',
    'If interventions track political challenge rather than security incidents, the coordination component is smaller than claimed and the theater ratio should be read at the upper end of its authored range.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(security_justification_validity, empirical, 'Whether custody answers a security problem or a political one.').

omega_variable(
    deference_versus_consent,
    'Do elected institutions defer to the custodian because they accept its legitimacy or because the cost of contesting it is prohibitive?',
    'Observe legislative behavior when the custodian''s position is ambiguous, or when a majority coalition holds both the votes and a legal route to contest.',
    'If deference is strategic, the suppression measure understates the constraint''s force on civilian seats; if it is consent, the extraction measure overstates the asymmetry of the custodial relationship.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deference_versus_consent, empirical, 'Whether civilian subordination is consent or constrained deference.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(july_charter_sovereign_legitimacy__military_custodian_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(july_tr_t0, july_charter_sovereign_legitimacy__military_custodian_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(july_tr_t6, july_charter_sovereign_legitimacy__military_custodian_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(july_tr_t12, july_charter_sovereign_legitimacy__military_custodian_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(july_tr_t18, july_charter_sovereign_legitimacy__military_custodian_reading, theater_ratio, 18, 0.28).
narrative_ontology:measurement(july_tr_t24, july_charter_sovereign_legitimacy__military_custodian_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(july_tr_t30, july_charter_sovereign_legitimacy__military_custodian_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(july_be_t0, july_charter_sovereign_legitimacy__military_custodian_reading, base_extractiveness, 0, 0.54).
narrative_ontology:measurement(july_be_t6, july_charter_sovereign_legitimacy__military_custodian_reading, base_extractiveness, 6, 0.59).
narrative_ontology:measurement(july_be_t12, july_charter_sovereign_legitimacy__military_custodian_reading, base_extractiveness, 12, 0.63).
narrative_ontology:measurement(july_be_t18, july_charter_sovereign_legitimacy__military_custodian_reading, base_extractiveness, 18, 0.67).
narrative_ontology:measurement(july_be_t24, july_charter_sovereign_legitimacy__military_custodian_reading, base_extractiveness, 24, 0.7).
narrative_ontology:measurement(july_be_t30, july_charter_sovereign_legitimacy__military_custodian_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(july_su_t0, july_charter_sovereign_legitimacy__military_custodian_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(july_su_t6, july_charter_sovereign_legitimacy__military_custodian_reading, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(july_su_t12, july_charter_sovereign_legitimacy__military_custodian_reading, suppression_requirement, 12, 0.71).
narrative_ontology:measurement(july_su_t18, july_charter_sovereign_legitimacy__military_custodian_reading, suppression_requirement, 18, 0.75).
narrative_ontology:measurement(july_su_t24, july_charter_sovereign_legitimacy__military_custodian_reading, suppression_requirement, 24, 0.78).
narrative_ontology:measurement(july_su_t30, july_charter_sovereign_legitimacy__military_custodian_reading, suppression_requirement, 30, 0.81).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(july_charter_sovereign_legitimacy__military_custodian_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(july_charter_sovereign_legitimacy__military_custodian_reading, july_charter_sovereign_legitimacy__guided_nationalism_reading).
narrative_ontology:affects_constraint(july_charter_sovereign_legitimacy__military_custodian_reading, july_charter_sovereign_legitimacy__secular_democratic_reading).

% DUAL FORMULATION NOTE:
% The July Charter is one founding text that different parties read as grounding different sovereignties. This story is the military-custodian reading. The guided-nationalism reading locates sovereignty in religious-national identity; the secular-democratic reading locates it in popular election with the military subordinate to civilian authority. Each reading carries a different extractiveness, a different beneficiary set, and a different victim set, so they are modeled as separate linked constraints rather than as one constraint with an observer parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
