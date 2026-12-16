% ============================================================================
% CONSTRAINT STORY: rome_statute_jurisdiction__hybrid_complementarity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rome_statute_jurisdiction__hybrid_complementarity_reading, []).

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
 *   constraint_id: rome_statute_jurisdiction__hybrid_complementarity_reading
 *   human_readable: Rome Statute Complementarity Regime (Hybrid Reading)
 *   domain: international_law/treaty_interpretation/institutional_authority
 *
 * SUMMARY:
 *   This is the hybrid reading of the Rome Statute: the Court holds residual
 *   authority over the core crimes, but its operation is governed by
 *   complementarity deference to genuine domestic action, and enforcement
 *   depends on state cooperation. The reading treats authority as jointly
 *   grounded in the preamble's humanitarian aspiration and in treaty consent,
 *   with the admissibility test as the hinge that balances them. The metrics
 *   are authored for the standing arrangement as this reading sees it: a real
 *   coordination function (a permanent forum and shared definitions),
 *   substantial asymmetry (great-power shielding, a concentrated docket,
 *   victims who receive process rather than remedy), and enforcement that
 *   requires active state cooperation. The claim is tangled rope: genuine
 *   coordination and asymmetric burden carried through the same structure.
 *
 * KEY AGENTS:
 *   - states_parties_assembly: administrator and collective beneficiary (institutional/constrained)
 *   - icc_prosecutor_and_chambers: institutional agenda setter with no police power (institutional/constrained)
 *   - security_council_p5: beneficiary of referral, deferral, and non-party exemptions (institutional/arbitrage)
 *   - victims_of_atrocity_crimes: primary target of non-enforcement (powerless/trapped)
 *   - african_states_parties: concentrated burden with constrained exit (organized/constrained)
 *   - cooperating_states_responding_to_warrants: enforcement burden bearers (organized/constrained)
 *   - accused_persons: detained defendants with full due process (moderate/constrained)
 *   - non_party_states_bound_by_territorial_jurisdiction: governed without consent or voice (powerful/arbitrage)
 *   - civil_society_legal_advocates: analytical observers and advocates (organized/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rome_statute_jurisdiction__hybrid_complementarity_reading, 0.62).
domain_priors:suppression_score(rome_statute_jurisdiction__hybrid_complementarity_reading, 0.55).
domain_priors:theater_ratio(rome_statute_jurisdiction__hybrid_complementarity_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rome_statute_jurisdiction__hybrid_complementarity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__hybrid_complementarity_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__hybrid_complementarity_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rome_statute_jurisdiction__hybrid_complementarity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__hybrid_complementarity_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rome_statute_jurisdiction__hybrid_complementarity_reading, tangled_rope).
narrative_ontology:human_readable(rome_statute_jurisdiction__hybrid_complementarity_reading, "Rome Statute Complementarity Regime (Hybrid Reading)").
narrative_ontology:topic_domain(rome_statute_jurisdiction__hybrid_complementarity_reading, "international_law/treaty_interpretation/institutional_authority").

domain_priors:requires_active_enforcement(rome_statute_jurisdiction__hybrid_complementarity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rome_statute_jurisdiction__hybrid_complementarity_reading, '25b225da-5d66-476a-9135-d24e50258df3').
narrative_ontology:cs_kernel_codification('25b225da-5d66-476a-9135-d24e50258df3', fixed_text).
narrative_ontology:cs_authority_grounding('25b225da-5d66-476a-9135-d24e50258df3', lineage).
narrative_ontology:cs_interpretation_layer_present('25b225da-5d66-476a-9135-d24e50258df3').
narrative_ontology:cs_reading_relation('25b225da-5d66-476a-9135-d24e50258df3', rome_statute_jurisdiction__universalist_reading, influences).
narrative_ontology:cs_reading_relation('25b225da-5d66-476a-9135-d24e50258df3', rome_statute_jurisdiction__sovereigntist_reading, coexists_with).
narrative_ontology:cs_axiom('25b225da-5d66-476a-9135-d24e50258df3', foundational, atrocity_crimes_are_offenses_against_humanity_not_merely_treaty_breaches).
narrative_ontology:cs_axiom_status(atrocity_crimes_are_offenses_against_humanity_not_merely_treaty_breaches, holdable).
narrative_ontology:cs_axiom_grounding('25b225da-5d66-476a-9135-d24e50258df3', atrocity_crimes_are_offenses_against_humanity_not_merely_treaty_breaches, deontological).
narrative_ontology:cs_axiom('25b225da-5d66-476a-9135-d24e50258df3', foundational, admissibility_turns_on_genuine_domestic_action_not_sovereign_assertion).
narrative_ontology:cs_axiom_status(admissibility_turns_on_genuine_domestic_action_not_sovereign_assertion, holdable).
narrative_ontology:cs_axiom_grounding('25b225da-5d66-476a-9135-d24e50258df3', admissibility_turns_on_genuine_domestic_action_not_sovereign_assertion, conventional).
narrative_ontology:cs_reference_frame('25b225da-5d66-476a-9135-d24e50258df3', primary_state_jurisdiction_with_court_backstop).
narrative_ontology:cs_drift_state('25b225da-5d66-476a-9135-d24e50258df3', contemporary_post_ukraine_warrants, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('25b225da-5d66-476a-9135-d24e50258df3', '').
narrative_ontology:cs_kernel_id(rome_statute_jurisdiction__hybrid_complementarity_reading, rome_statute_jurisdiction).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__hybrid_complementarity_reading, security_council_p5).
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__hybrid_complementarity_reading, states_parties_assembly).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__hybrid_complementarity_reading, victims_of_atrocity_crimes).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__hybrid_complementarity_reading, african_states_parties).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__hybrid_complementarity_reading, cooperating_states_responding_to_warrants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__hybrid_complementarity_reading, accused_persons).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The states parties meet to elect judges and prosecutors, adopt the budget, and oversee the Court's management. They get a standing tribunal they can invoke without building ad hoc machinery, and they fund and defend it diplomatically. Formal withdrawal is available but costly: it takes effect a year after notice and does not end proceedings already under way, so most states stay and absorb the obligation instead.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, states_parties_assembly, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(rome_statute_jurisdiction__hybrid_complementarity_reading, states_parties_assembly, beneficiary).

% The prosecutor selects situations and cases from state referrals, Security Council referrals, and independent initiative, issues arrest warrants, and the chambers try the cases. The office can open a case but cannot arrest anyone: every arrest runs through a state's police and courts. Its docket is shaped by where states cooperate and by what the Assembly will fund, so its formal authority is much larger than its practical reach.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, icc_prosecutor_and_chambers, agenda_setter,
    institutional, generational, constrained, global).

% The five permanent members hold the powers to refer situations to the Court, even over states that never joined, to demand a renewable one-year deferral, and to decide whether an arrest request gets United Nations backing. Nationals of non-party states are outside the Court's reach unless a referral happens, so each member can protect its own clients while using the Court against rivals. Their options are wide: the Council channel, bilateral immunity agreements, and domestic systems capable of satisfying the admissibility test.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, security_council_p5, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(rome_statute_jurisdiction__hybrid_complementarity_reading, security_council_p5, agenda_setter).

% Survivors and families of genocide, war crimes, and crimes against humanity. The Statute gives them rights to participate, legal representation, and a reparations trust fund, but no remedy when no case is opened or no arrest is executed. Their cases move only as fast as states and the prosecutor choose; most wait for years, and many situations never reach a courtroom.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, victims_of_atrocity_crimes, payer,
    powerless, biographical, trapped, local).

% More than thirty African states parties have supplied roughly half of the Court's situations, several by self-referral, and most of its detained accused. Their governments cooperate with investigations while paying political costs at home; the African Union has pressed for collective withdrawal and Burundi left. They carry the reputational concentration of a docket whose African caseload is far larger than any other region's.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, african_states_parties, payer,
    organized, generational, constrained, regional).

% States that receive arrest and surrender requests and must weigh them against immunity agreements, obligations toward visiting heads of state, and domestic political alliances. South Africa's failure to arrest Al-Bashir, Mongolia's failure to arrest Putin in 2024, and the sanctions that follow cooperation show the cost. They carry the enforcement burden that the Court has no police power to carry itself.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, cooperating_states_responding_to_warrants, payer,
    organized, generational, constrained, national).

% Defendants held in detention at The Hague, some for years before trial. They receive full trials and appeals, which many victims wait through; several have been acquitted after long detention and others convicted. Their exit is the judgment, not a choice to leave; detention pending appeal can outlast the sentence itself.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, accused_persons, payer,
    moderate, biographical, constrained, global).

% States that never ratified but whose nationals can be prosecuted when the crime occurs on a party's territory: Russian officials through Ukraine's declarations and the multi-state referral, United States personnel through the Afghanistan situation. They have no Assembly vote, no judge they elect, and no budget voice, yet arrest warrants can name their officials. They call this jurisdiction without consent; states parties call it ordinary territorial jurisdiction.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, non_party_states_bound_by_territorial_jurisdiction, excluded,
    powerful, generational, arbitrage, global).

% The Coalition for the ICC, human-rights lawyers, and academic commentators track cases, file amicus briefs, and press states to cooperate. They have no formal decision power but supply the Court's most consistent constituency and much of the public record on non-cooperation.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__hybrid_complementarity_reading, civil_society_legal_advocates, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rome_statute_jurisdiction__hybrid_complementarity_reading, security_council_p5).
narrative_ontology:fixing_cost_class(rome_statute_jurisdiction__hybrid_complementarity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates one standing forum with agreed crime definitions, procedure, and a shared bench for prosecuting genocide, war crimes, crimes against humanity, and aggression, so states do not have to build a tribunal for each crisis. Complementarity leaves primary responsibility with states and reserves the Court for cases where they are unwilling or unable, which aligns the norm that atrocities are punishable with the practice of sovereign criminal jurisdiction.
% TRANSFER_FUNCTION: Moves legal authority over atrocity cases from the territorial state to a collective institution when domestic action is not genuine; moves the political and material cost of arrest onto the states where suspects reside; moves symbolic recognition, and occasionally reparations, to victims; and moves impunity protection to states whose domestic systems can absorb a case.
% ABSENT_VOICES: Populations of situations never opened or long pending, victims filtered out by prosecutorial discretion, and non-party states whose nationals are bound by territorial jurisdiction without any Assembly voice. They would argue that complementarity has worked as a filter protecting the powerful while the Court's attention concentrates on the weak.
% DISAPPEARANCE_RATIONALE: Without the Statute and its admissibility mechanism, accountability would return to case-by-case ad hoc tribunals, domestic prosecutions with no external backstop, and unilateral sanctions as the substitute. Every situation now before the Court, the outstanding warrants against heads of state, the domestic statutes aligned to the Statute's definitions, and the reparations mandates would reorganize.
% FOUNDING_PROBLEM: After Nuremberg and the tribunals for Yugoslavia and Rwanda there was no permanent criminal court: atrocity crimes went unpunished where states were unwilling or had collapsed, ad hoc tribunals were expensive and created selectively, and no state was obliged to surrender suspects.
% FOUNDING_PROBLEM_CORROBORATION: The Court and states parties attest that impunity remains live and the mechanism is the only standing answer. Victims' organizations, the African Union, and academic critics outside the benefiting set attest that the burden has fallen on weak states rather than on the powerful. No single seat's account is treated as authoritative.
narrative_ontology:disappearance_verdict(rome_statute_jurisdiction__hybrid_complementarity_reading, world_rearranges).
narrative_ontology:founding_problem_status(rome_statute_jurisdiction__hybrid_complementarity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rome_statute_jurisdiction__hybrid_complementarity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rome_statute_jurisdiction__hybrid_complementarity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rome_statute_jurisdiction__hybrid_complementarity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rome_statute_jurisdiction__hybrid_complementarity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rome_statute_jurisdiction__hybrid_complementarity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rome_statute_jurisdiction__hybrid_complementarity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 because the architecture delivers real adjudication to a small number of cases while leaving most victims outside any remedy, and because the enforcement burden falls on states that did not design the mechanism. Suppression is 0.55: the Court commands no police, and the pressure it exerts (warrants, cooperation requests, Assembly non-cooperation findings) requires states to act on its behalf, while immunity agreements and Council deferral run the other way. Theater is 0.48: trials and convictions are real, but unexecuted warrants, decade-long proceedings, and an annual budget near two hundred million euros for a handful of judgments make a large share of activity performative relative to the promise. Accessibility collapse is 0.45 because domestic prosecution, universal jurisdiction, hybrid tribunals, and ad hoc mechanisms remain genuine alternatives. Resistance is 0.65 given non-cooperation, withdrawals, and sanctions. The measurement grid runs 0 (1998, Statute adopted) to 27 (2025), and all three tracked metrics are authored at every shared time point.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the P5, the arrangement is a usable instrument with a sovereignty shield. From the Assembly, it is a shared project they fund and must defend. From the Court, it is a constrained mandate. From victims, it is a process that recognizes them without reaching them. From African states parties, it is a burden concentrated on the region that most supported the Court. From cooperating states, it is an obligation with diplomatic costs. From accused persons, it is long detention with full due process. From excluded non-party states, it is jurisdiction without consent.
 *
 * DIRECTIONALITY LOGIC:
 *   The P5 is declared a beneficiary: it holds referral and deferral powers and its non-party nationals sit outside jurisdiction, with arbitrage-grade exit through the Council, bilateral agreements, and capable domestic courts. The Assembly is beneficiary and administrator: it collects the legitimacy of a standing court while paying its budget. Victims of atrocity crimes are the primary targets, bearing the cost of non-enforcement with trapped exit. African states parties bear concentrated scrutiny with constrained exit. Cooperating states bear the enforcement burden with constrained exit. Accused persons bear detention but hold moderate power and due process. Non-party states bound by territorial jurisdiction are excluded from governance while subject to warrants. The derivation chain reads these declarations; no override is needed.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the complementarity regime still addresses its founding problem or is an institution maintained for its own sake. The tangled rope reading survives because the coordination function is observable: trials, convictions, reparations orders, and state cooperation in specific cases. A piton reading would win if the activity were mostly theatrical maintenance, but the theater ratio (0.48) is below the midpoint and the churn is substantial. A snare reading would win if no coordination function remained for any participant; the Assembly's continued funding and states' selective cooperation show otherwise. The founding-problem status is contested rather than dead, so the genealogy consumer should not flag capture; if the problem were declared dead while the world clearly rearranges around the Court, that mismatch would be the flag.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of the Rome Statute kernel actually sit: in the jurisdiction articles, the admissibility test, or the trigger mechanisms?',
    'Compare each reading''s axioms against Articles 12, 13, and 17 and against the Court''s admissibility jurisprudence (Kenya, Libya, Gaddafi).',
    'If the disagreement is located in the genuineness standard of Article 17, the hybrid reading is operative and the others are rhetorical frames; if it is located in Article 12, the strict-consent reading dominates structurally.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading under-determination: hybrid_complementarity_reading among universalist and sovereigntist siblings; a sibling reading would relocate authority between consent and humanitarian mandate.').

omega_variable(
    complementarity_genuineness_standard,
    'How demanding is the ''unwilling or unable'' test in practice?',
    'Track admissibility rulings and outcomes: Kenya (sham proceedings), Libya (ability to obtain evidence), and future cases.',
    'If the standard is demanding, the Court is a real backstop and the sovereignty shield is thin; if deferential, complementarity protects states and the burden on victims rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(complementarity_genuineness_standard, empirical, 'Whether complementarity operates as deference or as a genuine backstop.').

omega_variable(
    docket_selectivity_source,
    'Is the concentration of the Court''s docket on African and weak states a product of gravity criteria, self-referral patterns, or political bias?',
    'Code every situation by referral route, state cooperation, and outcome, and compare with the worldwide distribution of atrocity crimes.',
    'If referral route and cooperation explain the concentration, the Court is a coordination mechanism with an uneven burden; if not, the asymmetry is structural and the victims'' case for a pure-extraction reading strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(docket_selectivity_source, empirical, 'Source of docket concentration.').

omega_variable(
    great_power_shielding,
    'Do Article 12''s non-party limit and the P5''s referral and deferral powers amount to de facto impunity for great powers?',
    'Compare outcomes for nationals of great powers against others, tracking Afghanistan, Iraq, Palestine, and the warrants against Russian and Israeli officials.',
    'If shielding is systematic, the P5 is the seat where gains accrue and the arrangement is closer to pure extraction from victims; if jurisdiction can reach great-power officials, the tangled rope reading is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(great_power_shielding, empirical, 'Whether great powers are effectively shielded.').

omega_variable(
    authority_grounding_consent_or_humanity,
    'Is the Court''s authority grounded in the humanity of the crimes or in the consent of states?',
    'Observe non-party compliance with warrants: do non-parties surrender suspects without consent, or ignore requests?',
    'Resolution moves the reading toward the universalist or sovereigntist pole and changes whether the authority is hybrid at all.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_grounding_consent_or_humanity, conceptual, 'The hybrid reading''s central premise: consent and humanitarian mandate jointly ground authority.').

omega_variable(
    enforcement_dependence,
    'Can the Court function without state cooperation, or is cooperation structurally necessary?',
    'Track arrest execution rates, non-cooperation findings referred to the Assembly, and the outcomes of Security Council referrals.',
    'If cooperation is necessary, the Court''s authority in the enforcement dimension is residual and declaratory.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(enforcement_dependence, empirical, 'Whether enforcement is structurally dependent on states.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rome_statute_jurisdiction__hybrid_complementarity_reading, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rome_tr_t0, rome_statute_jurisdiction__hybrid_complementarity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(rome_tr_t5, rome_statute_jurisdiction__hybrid_complementarity_reading, theater_ratio, 5, 0.22).
narrative_ontology:measurement(rome_tr_t10, rome_statute_jurisdiction__hybrid_complementarity_reading, theater_ratio, 10, 0.32).
narrative_ontology:measurement(rome_tr_t15, rome_statute_jurisdiction__hybrid_complementarity_reading, theater_ratio, 15, 0.38).
narrative_ontology:measurement(rome_tr_t20, rome_statute_jurisdiction__hybrid_complementarity_reading, theater_ratio, 20, 0.43).
narrative_ontology:measurement(rome_tr_t27, rome_statute_jurisdiction__hybrid_complementarity_reading, theater_ratio, 27, 0.48).

% Extraction over time
narrative_ontology:measurement(rome_be_t0, rome_statute_jurisdiction__hybrid_complementarity_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(rome_be_t5, rome_statute_jurisdiction__hybrid_complementarity_reading, base_extractiveness, 5, 0.35).
narrative_ontology:measurement(rome_be_t10, rome_statute_jurisdiction__hybrid_complementarity_reading, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(rome_be_t15, rome_statute_jurisdiction__hybrid_complementarity_reading, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(rome_be_t20, rome_statute_jurisdiction__hybrid_complementarity_reading, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(rome_be_t27, rome_statute_jurisdiction__hybrid_complementarity_reading, base_extractiveness, 27, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(rome_su_t0, rome_statute_jurisdiction__hybrid_complementarity_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(rome_su_t5, rome_statute_jurisdiction__hybrid_complementarity_reading, suppression_requirement, 5, 0.25).
narrative_ontology:measurement(rome_su_t10, rome_statute_jurisdiction__hybrid_complementarity_reading, suppression_requirement, 10, 0.35).
narrative_ontology:measurement(rome_su_t15, rome_statute_jurisdiction__hybrid_complementarity_reading, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(rome_su_t20, rome_statute_jurisdiction__hybrid_complementarity_reading, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(rome_su_t27, rome_statute_jurisdiction__hybrid_complementarity_reading, suppression_requirement, 27, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rome_statute_jurisdiction__hybrid_complementarity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(rome_statute_jurisdiction__hybrid_complementarity_reading, rome_statute_jurisdiction__universalist_reading).
narrative_ontology:affects_constraint(rome_statute_jurisdiction__hybrid_complementarity_reading, rome_statute_jurisdiction__sovereigntist_reading).

% DUAL FORMULATION NOTE:
% Kernel family for rome_statute_jurisdiction: this hybrid reading shares the kernel with its sibling readings and is linked for contamination propagation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
