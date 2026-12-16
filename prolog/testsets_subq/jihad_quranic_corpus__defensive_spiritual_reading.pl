% ============================================================================
% CONSTRAINT STORY: jihad_quranic_corpus__defensive_spiritual_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jihad_quranic_corpus__defensive_spiritual_reading, []).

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
 *   constraint_id: jihad_quranic_corpus__defensive_spiritual_reading
 *   human_readable: Defensive-Spiritual Reading of Jihad: Constrained Armed Response and the Greater Struggle
 *   domain: religious_law/political_theology
 *
 * SUMMARY:
 *   A reading of the Quranic-Sunna corpus holding that the primary sense of
 *   jihad is the struggle against the self, that armed jihad is legitimate
 *   only as a response to aggression, that it requires legitimate authority
 *   and a high threshold of declaration, and that proportionality and
 *   non-combatant immunity bind the conduct of it, with coexistence toward
 *   non-Muslim communities as the privileged default. The arrangement this
 *   reading describes is the institutional complex that administers the
 *   doctrine: war-declaring authorities, an interpretive class, mobilized
 *   fighters, civilians in the war zone, pact communities, and internal
 *   dissenters. The interval 0-30 is a normalized span covering roughly the
 *   late-colonial through contemporary period; it is not a calendar.
 *
 * KEY AGENTS:
 *   - state_war_authority: primary declarer and enforcer (institutional/arbitrage) - holds the monopoly on authorizing armed jihad
 *   - juristic_interpretive_establishment: interpreter and administrator (organized/constrained) - defines the doctrine and adjudicates its limits
 *   - mobilized_muslim_fighters: primary target (powerless/constrained) - bear the fighting
 *   - muslim_civilians_in_conflict_zones: primary target (powerless/trapped) - bear the collateral costs
 *   - dissenting_interpreters: secondary target (moderate/constrained) - bear suppression for contesting the doctrine
 *   - non_muslim_protected_communities: protected party with a price (moderate/constrained) - inside the immunity norm, outside the interpretive authority
 *   - aggressor_state_forces: counterparty (powerful/mobile) - the party against whom defense is licensed
 *   - lay_believers: beneficiary and bearer of costs (moderate/constrained)
 *   - humanitarian_law_bodies: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jihad_quranic_corpus__defensive_spiritual_reading, 0.52).
domain_priors:suppression_score(jihad_quranic_corpus__defensive_spiritual_reading, 0.58).
domain_priors:theater_ratio(jihad_quranic_corpus__defensive_spiritual_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jihad_quranic_corpus__defensive_spiritual_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(jihad_quranic_corpus__defensive_spiritual_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(jihad_quranic_corpus__defensive_spiritual_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jihad_quranic_corpus__defensive_spiritual_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(jihad_quranic_corpus__defensive_spiritual_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jihad_quranic_corpus__defensive_spiritual_reading, tangled_rope).
narrative_ontology:human_readable(jihad_quranic_corpus__defensive_spiritual_reading, "Defensive-Spiritual Reading of Jihad: Constrained Armed Response and the Greater Struggle").
narrative_ontology:topic_domain(jihad_quranic_corpus__defensive_spiritual_reading, "religious_law/political_theology").

domain_priors:requires_active_enforcement(jihad_quranic_corpus__defensive_spiritual_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jihad_quranic_corpus__defensive_spiritual_reading, '060eebb3-c011-448f-b28d-8f78e6cbfc84').
narrative_ontology:cs_kernel_codification('060eebb3-c011-448f-b28d-8f78e6cbfc84', fixed_text).
narrative_ontology:cs_authority_grounding('060eebb3-c011-448f-b28d-8f78e6cbfc84', lineage).
narrative_ontology:cs_interpretation_layer_present('060eebb3-c011-448f-b28d-8f78e6cbfc84').
narrative_ontology:cs_reading_relation('060eebb3-c011-448f-b28d-8f78e6cbfc84', jihad_quranic_corpus__expansionist_legalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('060eebb3-c011-448f-b28d-8f78e6cbfc84', jihad_quranic_corpus__revolutionary_vanguard_reading, forecloses).
narrative_ontology:cs_axiom('060eebb3-c011-448f-b28d-8f78e6cbfc84', foundational, inward_struggle_is_primary_sense_of_jihad).
narrative_ontology:cs_axiom_status(inward_struggle_is_primary_sense_of_jihad, holdable).
narrative_ontology:cs_axiom_grounding('060eebb3-c011-448f-b28d-8f78e6cbfc84', inward_struggle_is_primary_sense_of_jihad, deontological).
narrative_ontology:cs_axiom('060eebb3-c011-448f-b28d-8f78e6cbfc84', foundational, armed_jihad_justified_only_by_aggression).
narrative_ontology:cs_axiom_status(armed_jihad_justified_only_by_aggression, holdable).
narrative_ontology:cs_axiom_grounding('060eebb3-c011-448f-b28d-8f78e6cbfc84', armed_jihad_justified_only_by_aggression, deontological).
narrative_ontology:cs_axiom('060eebb3-c011-448f-b28d-8f78e6cbfc84', secondary, legitimate_authority_must_declare_armed_jihad).
narrative_ontology:cs_axiom_status(legitimate_authority_must_declare_armed_jihad, holdable).
narrative_ontology:cs_axiom_grounding('060eebb3-c011-448f-b28d-8f78e6cbfc84', legitimate_authority_must_declare_armed_jihad, conventional).
narrative_ontology:cs_axiom('060eebb3-c011-448f-b28d-8f78e6cbfc84', secondary, noncombatant_immunity_binds_muslim_forces).
narrative_ontology:cs_axiom_status(noncombatant_immunity_binds_muslim_forces, holdable).
narrative_ontology:cs_axiom_grounding('060eebb3-c011-448f-b28d-8f78e6cbfc84', noncombatant_immunity_binds_muslim_forces, deontological).
narrative_ontology:cs_axiom('060eebb3-c011-448f-b28d-8f78e6cbfc84', secondary, perpetual_belligerency_default).
narrative_ontology:cs_axiom_status(perpetual_belligerency_default, overridden).
narrative_ontology:cs_axiom_grounding('060eebb3-c011-448f-b28d-8f78e6cbfc84', perpetual_belligerency_default, conventional).
narrative_ontology:cs_reference_frame('060eebb3-c011-448f-b28d-8f78e6cbfc84', defensive_restraint_baseline).
narrative_ontology:cs_drift_state('060eebb3-c011-448f-b28d-8f78e6cbfc84', contemporary_securitized_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('060eebb3-c011-448f-b28d-8f78e6cbfc84', '').
narrative_ontology:cs_kernel_id(jihad_quranic_corpus__defensive_spiritual_reading, jihad_quranic_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__defensive_spiritual_reading, state_war_authority).
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__defensive_spiritual_reading, juristic_interpretive_establishment).
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__defensive_spiritual_reading, non_muslim_protected_communities).
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__defensive_spiritual_reading, lay_believers).
narrative_ontology:constraint_victim(jihad_quranic_corpus__defensive_spiritual_reading, mobilized_muslim_fighters).
narrative_ontology:constraint_victim(jihad_quranic_corpus__defensive_spiritual_reading, muslim_civilians_in_conflict_zones).
narrative_ontology:constraint_victim(jihad_quranic_corpus__defensive_spiritual_reading, dissenting_interpreters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(jihad_quranic_corpus__defensive_spiritual_reading, non_muslim_protected_communities).
narrative_ontology:constraint_victim(jihad_quranic_corpus__defensive_spiritual_reading, aggressor_state_forces).
narrative_ontology:constraint_victim(jihad_quranic_corpus__defensive_spiritual_reading, lay_believers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the power to declare, license, and call off armed jihad, and uses the doctrine to mobilize, to legitimize campaigns, and to discipline claimants who act without permission. It draws legitimacy from the juristic framework and returns protection and standing to the interpreters. Its exit is real: a ruler can ignore the doctrine, sponsor a rival interpretation, or suppress the mobilization entirely, which is why its position sits closer to arbitrage than to constraint.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, state_war_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Produces the rulings that define when armed jihad is obligatory, permissible, or forbidden, and staffs the courts, councils, and seminaries that apply them. It gains authority and employment from administering the doctrine and bears the cost of dissent if it rules against the state. Its exit is constrained: leaving the institution means losing the platform from which the doctrine can be shaped at all.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, juristic_interpretive_establishment, agenda_setter,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(jihad_quranic_corpus__defensive_spiritual_reading, juristic_interpretive_establishment, beneficiary).

% Live under a pact that shields them from armed jihad and grants communal autonomy; in exchange they pay tribute and hold no authority over the interpretation that defines their protection. Within this reading they are outside the victim set unless they take up arms, but the shield is drawn by others, and its strength tracks a doctrinal balance they do not sit at the table for.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, non_muslim_protected_communities, beneficiary,
    moderate, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(jihad_quranic_corpus__defensive_spiritual_reading, non_muslim_protected_communities, payer).

% Are called, drafted, or persuaded into the fighting, and bear death, injury, and the moral weight of what is done there. They receive merit in the doctrine's accounting, but they do not set the terms, and refusing carries legal, social, and sometimes criminal consequences. Exit is constrained: the same authority that mobilizes them can define refusal as disobedience.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, mobilized_muslim_fighters, payer,
    powerless, biographical, constrained, regional).

% Bear the reprisals, displacement, and collateral death that the fighting brings, with no voice in whether it is declared or when it ends. They depend on the immunity norms being observed by both sides, and they are the first to pay when those norms are read loosely. Exit is trapped: flight is costly and often impossible.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, muslim_civilians_in_conflict_zones, payer,
    powerless, biographical, trapped, local).

% Argue for a narrower permission, for a stricter restraint, or against the state's authority to declare, and pay for it with lost position, prosecution, or worse. They are the internal check on the doctrine and the party the enforcement machinery is most directly aimed at. Exit is constrained: they remain inside the tradition they criticize.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, dissenting_interpreters, payer,
    moderate, biographical, constrained, national).

% Bear the defensive response. In this reading they are the only non-Muslim party against whom armed force may be directed, and only their combatants; proportionality and immunity rules govern what may be done to them and to the civilians among them. They can end the exposure by ending the aggression, which is why their position is closer to mobile than to trapped.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, aggressor_state_forces, payer,
    powerful, biographical, mobile, national).

% Receive from the doctrine a framework of meaning, communal belonging, and a discipline of self-restraint, and also carry its costs: reputation, surveillance, conscription risk, and grief. They are the constituency whose practice gives the doctrine its force, and they have little direct say in its elaboration. Exit is constrained: leaving the community is possible but costly.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, lay_believers, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(jihad_quranic_corpus__defensive_spiritual_reading, lay_believers, payer).

% Monitor conduct in the field against non-combatant immunity and proportionality, document violations, and publish findings. They hold no interpretive authority over the doctrine and cannot enforce it, but their records are the evidence base for judging whether the restraint norms bind or are theater.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__defensive_spiritual_reading, humanitarian_law_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jihad_quranic_corpus__defensive_spiritual_reading, state_war_authority).
narrative_ontology:fixing_cost_class(jihad_quranic_corpus__defensive_spiritual_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, textually grounded framework for deciding when a community may take up arms, who may authorize it, and what may not be done in the fighting, and it coordinates an inward discipline of self-restraint that gives the outward limits motivational force. It solves the problem of distinguishing defense from predation in a community addressed by both restraint and resistance commands.
% TRANSFER_FUNCTION: Moves legitimacy from the interpretive tradition to the war-declaring authority; moves merit and moral standing toward participants; moves life, limb, and livelihood from fighters and from civilians in the war zone toward the defense of the polity; moves tribute from pact communities toward the treasury and the institutions that administer the pact.
% ABSENT_VOICES: The dead, the displaced, and the conscientious objector have no seat; women are largely excluded from the deliberation that defines the obligation; pact communities live under rules they do not author; and interpreters who reject the state-authority gate are silenced or marginalized. Were they present, they would argue for a narrower permission and a fuller accounting of who pays.
% DISAPPEARANCE_RATIONALE: The doctrine is load-bearing for state legitimacy, military recruitment, communal identity, and the institutional standing of the interpretive class across many societies. If it vanished overnight, the authority that declares war, the seminaries that administer the doctrine, the pact arrangements built on it, and the self-understanding of millions of believers would reorganize, even though the underlying need to defend a community and the inward disciplines attached to it would persist in other forms.
% FOUNDING_PROBLEM: How to hold together a scriptural corpus that commands both restraint and resistance: how to defend a community against aggression without licensing predation, and how to give moral weight to inward struggle while still permitting a just war.
% FOUNDING_PROBLEM_CORROBORATION: The juristic establishment attests that the problem is still live, but it is a beneficiary of the arrangement and its attestation is self-serving. Outside the beneficiary set: military historians of the early conquests attest that expansion, not only defense, was practiced; pact communities and their chroniclers attest to subordination and tribute; and interpreters who dissent from the state-authority gate attest that the restraint framework is under-served. No party outside the benefiting set attests that the present institutional form solves the founding problem.
narrative_ontology:disappearance_verdict(jihad_quranic_corpus__defensive_spiritual_reading, world_rearranges).
narrative_ontology:founding_problem_status(jihad_quranic_corpus__defensive_spiritual_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jihad_quranic_corpus__defensive_spiritual_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jihad_quranic_corpus__defensive_spiritual_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jihad_quranic_corpus__defensive_spiritual_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jihad_quranic_corpus__defensive_spiritual_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jihad_quranic_corpus__defensive_spiritual_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jihad_quranic_corpus__defensive_spiritual_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim is tangled rope: there is a genuine coordination function (communal defense, a shared limit on who may be targeted, a discipline that motivates restraint), and there is asymmetric extraction through the same structure (authorities mobilize and legitimize; fighters and civilians absorb the costs; dissenters are disciplined). Requires_active_enforcement is true because the state-authority gate and the interpretive monopoly are maintained, not merely assumed. Extractiveness is moderate (0.52) rather than extreme: the restraint norms do real work, but the mobilization machinery does not pay its own costs. Suppression (0.58) tracks the disciplinary apparatus aimed at unauthorized claimants and at interpreters who reject the gate. Theater (0.45) reflects that declaration procedure, proportionality review, and the greater-jihad rhetoric are partly functional and partly legitimating. Accessibility collapse (0.42) is low because alternatives - quietist, pacifist, and state-bypassing - remain reachable. Resistance (0.55) is substantial, coming from competing interpretations and from those who bear the costs. All three time series share one six-point grid so that every metric is authored at every examined point; the suppression series is U-shaped because the imperial monopoly on declaration collapsed in the middle of the span and securitized enforcement rose afterward.
 *
 * PERSPECTIVAL GAP:
 *   The seats differ mainly in exit. The state has arbitrage and experiences the doctrine as a resource it can pick up or set down. The jurists have constrained exit and experience it as both platform and constraint. The fighters have constrained exit and experience it as a demand that can consume a life. The civilians are trapped and experience it as a risk imposed without consent. The pact communities are constrained and experience it as a shield with a price. The dissenters are constrained and experience it as a cage. The engine computes these per-seat divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the parties the arrangement demonstrably serves: the state (legitimacy, mobilization), the interpretive establishment (authority, employment), pact communities (physical protection and communal autonomy, at the price of tribute and legal subordination), and lay believers (meaning, belonging, security, at the price of reputation and conscription risk). Declared victims are the parties it demonstrably burdens: fighters, civilians in the war zone, and dissenting interpreters. Aggressor forces sit outside both arrays: they bear the defensive response, but they are not victims of the arrangement's extraction, and in this reading they are the only non-Muslims against whom force is licensed. The reading's structural delta - non-Muslims outside the victim set unless aggressors - is honored by keeping pact communities out of the victim declaration even though their position is costly.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the arrangement has outlived its mandate. If the founding problem (defense with restraint) is live, the arrangement is at worst a tangled rope. If defense is now handled by states and international law while the doctrine mainly supplies mobilization and legitimacy, the arrangement has drifted toward a piton maintained by institutional inertia. The authored metrics describe substantial extraction with real coordination still present, which is why the claim is tangled rope rather than snare or piton; the mismatch check between founding_problem_status and disappearance_verdict does not fire here because the status is contested rather than dead, and the omega on immunity observance is the question that would settle whether the restraint half is operative or theater.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_locus_within_kernel,
    'Where exactly does this reading diverge from its sibling readings of the same corpus - in the justification for armed force, in the authority to declare it, or in the primacy of the inward struggle?',
    'Structural comparison of the readings'' foundational axioms: this reading''s defense-only justification and state-authorization axiom against the siblings'' justification and authority axioms.',
    'If the divergence is located mainly in the authority question rather than the justification question, then this reading and the state-bypassing reading share more than they appear to, and the effective constraint boundary runs between licensed and unlicensed force rather than between defensive and offensive force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_locus_within_kernel, conceptual, 'This constraint is one reading of the jihad_quranic_corpus kernel; the omega records where the disagreement is located and what a sibling reading would change structurally.').

omega_variable(
    greater_jihad_historicity,
    'Is the primacy of the inward struggle an early and robust element of the corpus and practice, or a later ascetic accretion read back into the sources?',
    'Isnad-critical dating of the greater-jihad traditions, comparison against early legal and biographical texts, and attention to how early jurists actually used the term.',
    'If the spiritual-primacy tradition is late, the reading''s foundational axiom rests on weaker textual warrant, the extraction measure rises because the restraint reading is doing more work than its sources support, and the constraint is better described as a modern reformulation than as a recovery.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(greater_jihad_historicity, empirical, 'Textual-historical status of the inward-struggle primacy claim.').

omega_variable(
    immunity_observance_gap,
    'Do the proportionality and non-combatant immunity norms actually bind conduct in armed jihad, or do they function as legitimating theater?',
    'Independent casualty data from conflicts waged under the doctrine, compared against the norms'' stated requirements, plus the record of juristic sanction or censure following violations.',
    'If observance is thin, the restraint norms are cover for extraction, the authored theater ratio and extractiveness are understated, and the classification moves toward snare. If observance is substantial, the coordination component is larger than the authored extraction suggests.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(immunity_observance_gap, empirical, 'Whether the restraint norms are operative or performative.').

omega_variable(
    state_authority_function,
    'Does the state-authorization requirement protect the innocent by concentrating the decision to fight, or does it entrench rulers who can mobilize the doctrine opportunistically and suppress rivals with it?',
    'Comparative evidence on who initiates armed jihad under state monopoly versus decentralized authority, and on the fate of unauthorized claimants in each configuration.',
    'If the requirement mainly serves rulers, the beneficiary set is correctly centered on the state and suppression is a rent rather than a restraint. If it mainly restrains, extraction falls and the arrangement is closer to rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_authority_function, conceptual, 'Whether the declaration monopoly is a restraint on war or a resource for rulers.').

omega_variable(
    pact_community_net_position,
    'Is the protected-community framework a genuine protection, a subordinate extraction through tribute and legal disability, or both, and is it net benefit or net burden?',
    'Comparative study of pact-community records: rates of violence against them, scope of communal autonomy, tax burden, and conversion rates attributable to legal disability.',
    'Decides whether pact communities belong in the beneficiary set - as authored here - or are a victim set that this reading''s framework deliberately keeps outside the victim declaration.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(pact_community_net_position, conceptual, 'Net structural position of non-Muslim communities under the pact.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jihad_quranic_corpus__defensive_spiritual_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jiha_tr_t0, jihad_quranic_corpus__defensive_spiritual_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(jiha_tr_t6, jihad_quranic_corpus__defensive_spiritual_reading, theater_ratio, 6, 0.34).
narrative_ontology:measurement(jiha_tr_t12, jihad_quranic_corpus__defensive_spiritual_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement(jiha_tr_t18, jihad_quranic_corpus__defensive_spiritual_reading, theater_ratio, 18, 0.42).
narrative_ontology:measurement(jiha_tr_t24, jihad_quranic_corpus__defensive_spiritual_reading, theater_ratio, 24, 0.44).
narrative_ontology:measurement(jiha_tr_t30, jihad_quranic_corpus__defensive_spiritual_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(jiha_be_t0, jihad_quranic_corpus__defensive_spiritual_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(jiha_be_t6, jihad_quranic_corpus__defensive_spiritual_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(jiha_be_t12, jihad_quranic_corpus__defensive_spiritual_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(jiha_be_t18, jihad_quranic_corpus__defensive_spiritual_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(jiha_be_t24, jihad_quranic_corpus__defensive_spiritual_reading, base_extractiveness, 24, 0.51).
narrative_ontology:measurement(jiha_be_t30, jihad_quranic_corpus__defensive_spiritual_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(jiha_su_t0, jihad_quranic_corpus__defensive_spiritual_reading, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(jiha_su_t6, jihad_quranic_corpus__defensive_spiritual_reading, suppression_requirement, 6, 0.58).
narrative_ontology:measurement(jiha_su_t12, jihad_quranic_corpus__defensive_spiritual_reading, suppression_requirement, 12, 0.52).
narrative_ontology:measurement(jiha_su_t18, jihad_quranic_corpus__defensive_spiritual_reading, suppression_requirement, 18, 0.55).
narrative_ontology:measurement(jiha_su_t24, jihad_quranic_corpus__defensive_spiritual_reading, suppression_requirement, 24, 0.6).
narrative_ontology:measurement(jiha_su_t30, jihad_quranic_corpus__defensive_spiritual_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jihad_quranic_corpus__defensive_spiritual_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(jihad_quranic_corpus__defensive_spiritual_reading, expansionist_legalist_reading).
narrative_ontology:affects_constraint(jihad_quranic_corpus__defensive_spiritual_reading, revolutionary_vanguard_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the jihad_quranic_corpus kernel: one shared corpus, three readings, each with its own epsilon, beneficiary structure, and authority locus. This reading influences the legitimacy environment of the other two by privileging coexistence and state authorization; the family is linked so that contamination in one reading's purity propagates to its siblings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
