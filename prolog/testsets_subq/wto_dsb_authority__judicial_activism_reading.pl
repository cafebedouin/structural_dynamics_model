% ============================================================================
% CONSTRAINT STORY: wto_dsb_authority__judicial_activism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_wto_dsb_authority__judicial_activism_reading, []).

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
 *   constraint_id: wto_dsb_authority__judicial_activism_reading
 *   human_readable: WTO Dispute Settlement Interpretive Authority (Judicial-Activism Reading)
 *   domain: international_law/trade_governance/institutional_legitimacy
 *
 * SUMMARY:
 *   The WTO dispute settlement system is the compulsory adjudication
 *   mechanism of the multilateral trade regime: panels hear complaints that a
 *   member's measure violates the covered agreements, the Appellate Body
 *   hears appeals, reports are adopted by reverse consensus, and a member
 *   found inconsistent must comply, compensate, or face authorized suspension
 *   of concessions. This story is the judicial-activism reading of the
 *   wto_dsb_authority kernel. The reading's claim is that the interpretive
 *   layer has become a source of obligations the membership never bargained
 *   for: terms are filled in ways that bind future regulation, procedural
 *   doctrines such as burden of proof, standard of review, zeroing, and
 *   necessity tests migrate across agreements, and the accumulation is
 *   treated as precedent although the DSU never authorizes it. On this
 *   reading, the presentation that the adjudicators merely apply the treaty
 *   is the coordination cover, and the operative work is the reallocation of
 *   policy discretion away from legislatures and regulators toward a small
 *   adjudicative and litigation-capable set. The metrics record the reading's
 *   assessment of the standing arrangement it contests, never of the
 *   alternative it would prefer. Interval 0-30 models 1995 (DSU entry into
 *   force) through 2025 (Appellate Body paralysis, the Multi-Party Interim
 *   Appeal Arrangement in operation). The claim (tangled_rope) and the
 *   metrics are authored independently: the reading's rhetoric points toward
 *   pure extraction, while the structural record shows a genuine
 *   dispute-resolution function with an asymmetric distribution riding on it.
 *
 * KEY AGENTS:
 *   - appellate_body_adjudicators: agenda setter (institutional/constrained) - authors the operative interpretations that become obligations
 *   - wto_secretariat_legal_division: agenda setter and beneficiary (organized/constrained) - drafts reports and maintains the legal memory of the case law
 *   - litigation_capable_trade_powers: primary beneficiary (powerful/arbitrage) - captures market access and chooses when to enforce
 *   - trade_law_practitioner_bar: beneficiary (moderate/mobile) - professionalizes and staffs the interpretive layer
 *   - member_states_losing_policy_space: target (moderate/constrained) - must amend domestic measures or face suspension of concessions
 *   - developing_members_without_litigation_capacity: primary target (powerless/trapped) - bound by case law it did not litigate
 *   - domestic_legislatures_and_regulators: target (organized/constrained) - lose discretion without a seat in the disputes
 *   - civil_society_advocates: excluded (organized/constrained) - no standing, discretionary amicus access only
 *   - trade_law_academics: analytical observer (analytical/analytical) - records and critiques the drift
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(wto_dsb_authority__judicial_activism_reading, 0.72).
domain_priors:suppression_score(wto_dsb_authority__judicial_activism_reading, 0.68).
domain_priors:theater_ratio(wto_dsb_authority__judicial_activism_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(wto_dsb_authority__judicial_activism_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(wto_dsb_authority__judicial_activism_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(wto_dsb_authority__judicial_activism_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(wto_dsb_authority__judicial_activism_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(wto_dsb_authority__judicial_activism_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(wto_dsb_authority__judicial_activism_reading, tangled_rope).
narrative_ontology:human_readable(wto_dsb_authority__judicial_activism_reading, "WTO Dispute Settlement Interpretive Authority (Judicial-Activism Reading)").
narrative_ontology:topic_domain(wto_dsb_authority__judicial_activism_reading, "international_law/trade_governance/institutional_legitimacy").

domain_priors:requires_active_enforcement(wto_dsb_authority__judicial_activism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(wto_dsb_authority__judicial_activism_reading, '2aa9b0cf-bac2-4f7f-a672-887721843882').
narrative_ontology:cs_kernel_codification('2aa9b0cf-bac2-4f7f-a672-887721843882', fixed_text).
narrative_ontology:cs_authority_grounding('2aa9b0cf-bac2-4f7f-a672-887721843882', practice).
narrative_ontology:cs_interpretation_layer_present('2aa9b0cf-bac2-4f7f-a672-887721843882').
narrative_ontology:cs_reading_relation('2aa9b0cf-bac2-4f7f-a672-887721843882', wto_dsb_authority__binding_referee_reading, influences).
narrative_ontology:cs_reading_relation('2aa9b0cf-bac2-4f7f-a672-887721843882', wto_dsb_authority__advisory_coordination_reading, coexists_with).
narrative_ontology:cs_axiom('2aa9b0cf-bac2-4f7f-a672-887721843882', foundational, interpretation_must_not_create_obligations_beyond_the_bargain).
narrative_ontology:cs_axiom_status(interpretation_must_not_create_obligations_beyond_the_bargain, holdable).
narrative_ontology:cs_axiom_grounding('2aa9b0cf-bac2-4f7f-a672-887721843882', interpretation_must_not_create_obligations_beyond_the_bargain, conventional).
narrative_ontology:cs_axiom('2aa9b0cf-bac2-4f7f-a672-887721843882', foundational, member_consent_is_the_legitimating_source_of_trade_obligations).
narrative_ontology:cs_axiom_status(member_consent_is_the_legitimating_source_of_trade_obligations, holdable).
narrative_ontology:cs_axiom_grounding('2aa9b0cf-bac2-4f7f-a672-887721843882', member_consent_is_the_legitimating_source_of_trade_obligations, deontological).
narrative_ontology:cs_reference_frame('2aa9b0cf-bac2-4f7f-a672-887721843882', dsu_3_2_no_added_obligations_framework).
narrative_ontology:cs_drift_state('2aa9b0cf-bac2-4f7f-a672-887721843882', post_appellate_body_paralysis, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2aa9b0cf-bac2-4f7f-a672-887721843882', '').
narrative_ontology:cs_kernel_id(wto_dsb_authority__judicial_activism_reading, wto_dsb_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(wto_dsb_authority__judicial_activism_reading, appellate_body_adjudicators).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__judicial_activism_reading, wto_secretariat_legal_division).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__judicial_activism_reading, litigation_capable_trade_powers).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__judicial_activism_reading, trade_law_practitioner_bar).
narrative_ontology:constraint_victim(wto_dsb_authority__judicial_activism_reading, member_states_losing_policy_space).
narrative_ontology:constraint_victim(wto_dsb_authority__judicial_activism_reading, developing_members_without_litigation_capacity).
narrative_ontology:constraint_victim(wto_dsb_authority__judicial_activism_reading, domestic_legislatures_and_regulators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Standing appellate tribunal that reviews panel findings and writes the interpretations that become the operative meaning of the covered agreements for all members. Its reports are adopted unless every member rejects them, so a seven-member body's reading of a term settles what the treaty requires. Members serve fixed terms drawn from trade-law and diplomatic careers, and the institution's exit is the appointment crisis: new members are blocked and the body falls below quorum.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, appellate_body_adjudicators, agenda_setter,
    institutional, generational, constrained, global).

% The professional legal staff who advise panels, draft reports, and carry the internal memory of earlier findings from case to case. They decide nothing formally, but they frame what counts as the legal question and keep the interpretive accumulation continuous. Their careers and expertise are tied to the system's growth; exit means private practice, academia, or another international organization, available but costly after long tenure.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, wto_secretariat_legal_division, agenda_setter,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(wto_dsb_authority__judicial_activism_reading, wto_secretariat_legal_division, beneficiary).

% The largest trading members and customs unions, with the legal staff, budget, and diplomatic weight to file complaints, defend them, and retaliate when authorized. They gain market access from favorable findings and also lose cases, so the system binds them as much as it serves them. When findings go against them they can block appointments, delay compliance, or absorb the cost, choices that smaller members do not have.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, litigation_capable_trade_powers, beneficiary,
    powerful, generational, arbitrage, global).

% Law firms, arbitrators, and consultants who argue and staff the disputes. Each new interpretation creates demand for their expertise and becomes the working material of the profession. They set no rules and bear none of the costs. Exit is available, since they can move to another field, but the profession's prestige and earnings rest on the interpretive depth of the system.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, trade_law_practitioner_bar, beneficiary,
    moderate, biographical, mobile, global).

% Governments whose regulations, subsidies, or trade measures are found inconsistent with the agreements. After adoption, the government must amend the measure, offer compensation, or face suspension of concessions. The legislature and regulators that made the policy learn of the obligation after the finding. Exit means withdrawing concessions or leaving the system, both of which cost real trade access.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, member_states_losing_policy_space, payer,
    moderate, generational, constrained, global).

% Members with few trade lawyers, small budgets, and thin diplomatic staff. They rarely bring complaints and are frequently respondents when larger members do. They depend on the rules for protection yet have almost no ability to shape the case law that binds them. Leaving would forfeit the only rules-based shield they have, and staying means accepting obligations settled in cases they did not argue.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, developing_members_without_litigation_capacity, payer,
    powerless, generational, trapped, global).

% National parliaments, agencies, and ministries that make the policies later judged against the agreements. They hold no seat in the disputes and cannot address the adjudicators directly. Their discretion narrows through findings reached elsewhere, while their constituents hold them responsible for the results. Exit is non-compliance or a political mandate to renegotiate, both costly.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, domestic_legislatures_and_regulators, payer,
    organized, generational, constrained, national).

% Labor, environmental, consumer, and public-health organizations with views on how the agreements should be read. They have no standing and only discretionary access as amici. Nothing keeps them out for lack of interest; the rules of procedure do. Their absence from the conversation is the default state, not an outcome they chose.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, civil_society_advocates, excluded,
    organized, biographical, constrained, global).

% Scholars who study the case law and test its coherence with the bargains. They neither collect from the system nor pay for it, and their work is the main public record of interpretive drift. They can analyze freely, and their conclusions carry no operative weight.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__judicial_activism_reading, trade_law_academics, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(wto_dsb_authority__judicial_activism_reading, litigation_capable_trade_powers).
narrative_ontology:fixing_cost_class(wto_dsb_authority__judicial_activism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single standing forum in which trade disputes are adjudicated under agreed procedures and in which a member found in breach faces a defined sequence before any countermeasures, substituting a rule-governed process for unilateral retaliation and giving all members a shared reading of what the agreements require.
% TRANSFER_FUNCTION: Moves interpretive authority over the agreements from the contracting parties to panel and Appellate Body findings; moves market access and policy discretion from members found inconsistent to members that litigate successfully; and moves compliance costs onto governments that must amend domestic measures or accept suspension of concessions.
% ABSENT_VOICES: Domestic legislatures, labor and environmental constituencies, and developing members without litigation capacity. They would object that obligations are being created and removed far from the democratic processes that must implement them. They are absent because dispute settlement gives standing only to members, only in cases a member can afford to bring, and amicus access is discretionary.
% DISAPPEARANCE_RATIONALE: If the DSB and its adopted reports vanished, members would revert to unilateral determinations and self-help retaliation, negotiated settlements would be struck bilaterally under threat, and the shared meaning of the agreements would fragment into national interpretations. The case law that regulators and trade lawyers now treat as the operative text would cease to exist, and the weakest members would lose the only forum where a small claim can be adjudicated against a large one.
% FOUNDING_PROBLEM: Under the GATT, a losing party could block adoption of a panel report and enforcement depended on the injured party's own power. The DSU was negotiated to create a compulsory, time-bound process with reverse-consensus adoption, an appeal stage, and authorized countermeasures, so that a breach would be identified and answered within a shared procedure.
% FOUNDING_PROBLEM_CORROBORATION: The DSU's own text, especially Article 3.2's bar on adding to rights and obligations, and member-state statements in DSB meetings attest the founding problem. Its status is disputed from outside the benefiting parties: complainant governments and legal scholars say the problem is solved and the institution now legislates, while the adjudicators and the Secretariat say the problem is live and their work is what keeps it solved. No consensus exists among members, and no WTO body can settle the question.
narrative_ontology:disappearance_verdict(wto_dsb_authority__judicial_activism_reading, world_rearranges).
narrative_ontology:founding_problem_status(wto_dsb_authority__judicial_activism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(wto_dsb_authority__judicial_activism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(wto_dsb_authority__judicial_activism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(wto_dsb_authority__judicial_activism_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(wto_dsb_authority__judicial_activism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(wto_dsb_authority__judicial_activism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(wto_dsb_authority__judicial_activism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness rises from 0.50 to 0.72 because the interpretive corpus accumulates: each adopted finding is the working material for the next, and the share of domestic policy space effectively reviewable grows without any corresponding legislative act. Suppression ends at 0.68. There is no physical coercion; the suppression is exit cost (leaving the WTO means losing MFN access) combined with the near-impossibility of legislative correction (authoritative interpretation requires a three-quarters majority, amendment requires consensus or a critical-mass mechanism), plus authorized countermeasures. Theater rises from 0.22 to 0.48: the adjudicative work is real, but the maintenance of the faithful-application presentation grew, through repeated invocation of DSU 3.2 while obligations expand, the formal distinction between interpretation and gap-filling, and the increasingly ritual quality of the compliance process once enforcement weakened. Accessibility collapse 0.50: alternatives (negotiated settlement, renegotiation, authoritative interpretation, the interim appeal arrangement, exit) exist but are costly or rarely used. Resistance 0.70: appointment blocking, non-compliance with adverse findings, withdrawal from enforcement mechanisms, and scholarly and member-state challenge to Appellate Body jurisprudence. The three tracked metrics share one grid (0, 5, 10, 15, 20, 25, 30). The series is a monotone drift with a rupture rather than a cycle, so no cyclical modeling is claimed.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat and the target seats experience the same reports differently. From the adjudicative seat, a finding is the application of the bargain to a hard case, and the absence of an appeal is a loss of correctness. From a respondent seat, the same finding is a new obligation: a measure must be repealed or amended, and the legislature that enacted it learns of it afterward. From the capacity-poor respondent seat the process is not even adversarial, since cases are litigated between large members and the resulting case law binds everyone. The engine computes per-seat classifications from power and exit options, and the structural asymmetry is plain: adjudicative and litigation-capable seats have constrained but valuable exits (career, market access) and near-zero effective extraction, while trapped respondents have no exit and bear the full weight. The reading's own claim is that this asymmetry is concealed behind the neutral language of treaty application.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations (appellate_body_adjudicators, wto_secretariat_legal_division, litigation_capable_trade_powers, trade_law_practitioner_bar) reflect who collects from the interpretive layer: professional authority, career capital, and market access respectively. The victim declarations (member_states_losing_policy_space, developing_members_without_litigation_capacity, domestic_legislatures_and_regulators) reflect who bears the transfer: governments that must amend measures and parliaments whose discretion narrows. Most seats derive d from those declarations plus exit options. One override is authored: powerful to 0.32. Without it, a beneficiary declaration plus arbitrage exit would place the great powers at the extreme beneficiary end, which is wrong: they are also respondents, they lose cases, and adverse findings bind them. They are simultaneously capturers and subjects of the system, and the override keeps them on the beneficiary side of symmetric without pretending they are pure targets.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the dispute-settlement arrangement still serves the problem it was built for. Under this reading, the founding problem (blocked panel reports and self-help enforcement under the GATT) has been solved so thoroughly that continued institutional growth now serves a different master: the expansion of adjudicative authority. The R5 interview records this as contested, not dead: the coordination problem is genuinely live from the adjudicators' seat and from the seat of a small member trying to enforce a claim against a large one, while this reading holds that the added obligations are the institution's own. The classification matters because it separates two errors. Read as pure coordination, the accumulated case law looks like neutral gap-filling and the transfer of policy discretion disappears. Read as pure extraction, the forum's real service disappears: negotiated settlements, market-access predictability, and the only venue where a small member can bring a claim against a large one. A degraded-institution reading would fail in the other direction: the function has not atrophied, it is actively contested and actively used. Where the DSB actually sits is answerable only by measuring who captures the interpretive gains.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of WTO DSB authority located: in the bindingness of reports, in the interpretive latitude of panels and the Appellate Body, or in the legitimacy of the enforcement sequence?',
    'Compare the three kernel readings'' structural data. If the binding-referee and advisory-coordination readings differ mainly on bindingness while the judicial-activism reading differs on interpretive latitude, then the kernel''s disagreement is two-dimensional and no single reading captures it.',
    'If the real disagreement is interpretive method rather than authority, this reading''s high extractiveness collapses into a narrower claim about panel methodology and the constraint should be decomposed further.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading (judicial_activism_reading) of the wto_dsb_authority kernel; sibling readings would restructure the same referent differently.').

omega_variable(
    interpretive_drift_vs_ordinary_gap_filling,
    'Is the alleged creation of obligations beyond the bargain distinguishable from the ordinary, unavoidable gap-filling of any adjudicative system applying an incomplete text?',
    'Case-level coding of panel and Appellate Body findings against the Vienna Convention canons and against member-state reactions: how often a measure is found inconsistent only through a reading the negotiating record did not support, and how often the membership responds with an authoritative-interpretation request, an amendment, or non-compliance.',
    'High distinguishability supports substantial extractiveness and an activism classification; low distinguishability supports a binding-referee classification in which the interpretive layer is simply what adjudication is.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(interpretive_drift_vs_ordinary_gap_filling, empirical, 'Whether interpretive drift is a measurement or a metaphor.').

omega_variable(
    retaliation_authorization_legitimacy,
    'Is the authorization to suspend concessions a legitimate enforcement device or a coercive transfer that favors members with retaliatory capacity?',
    'Compare compliance outcomes where the complainant had retaliatory leverage with cases where it did not: if compliance is markedly higher when the complainant can credibly retaliate, the mechanism is coercion rather than rule-following, which changes the suppression assessment and the distribution of costs.',
    'If retaliation is the real enforcement mechanism, coercion falls mainly on weak respondents, the suppression score is understated for them, and the capacity-poor seat moves closer to the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(retaliation_authorization_legitimacy, empirical, 'Whether enforcement is rule-governed or retaliation-governed.').

omega_variable(
    beneficiary_structure_of_interpretive_expansion,
    'Do the gains from interpretive expansion accrue to the adjudicative institution and the Secretariat, to litigation-capable trade powers, or to the trading system generally, including exporters and consumers of all members?',
    'Distributional analysis of dispute outcomes by complainant and respondent capacity, together with the market-access consequences of leading interpretations: if gains concentrate in members with the most litigation capacity the capture account holds; if access gains diffuse, the coordination account holds.',
    'Determines whether gain_flow names a seat or is diffuse, and moves the classification between a coordination-dominant and an extraction-dominant profile.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_structure_of_interpretive_expansion, empirical, 'Who captures the value created by the interpretive layer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(wto_dsb_authority__judicial_activism_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wto__tr_t0, wto_dsb_authority__judicial_activism_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(wto__tr_t5, wto_dsb_authority__judicial_activism_reading, theater_ratio, 5, 0.26).
narrative_ontology:measurement(wto__tr_t10, wto_dsb_authority__judicial_activism_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(wto__tr_t15, wto_dsb_authority__judicial_activism_reading, theater_ratio, 15, 0.34).
narrative_ontology:measurement(wto__tr_t20, wto_dsb_authority__judicial_activism_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement(wto__tr_t25, wto_dsb_authority__judicial_activism_reading, theater_ratio, 25, 0.43).
narrative_ontology:measurement(wto__tr_t30, wto_dsb_authority__judicial_activism_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(wto__be_t0, wto_dsb_authority__judicial_activism_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(wto__be_t5, wto_dsb_authority__judicial_activism_reading, base_extractiveness, 5, 0.54).
narrative_ontology:measurement(wto__be_t10, wto_dsb_authority__judicial_activism_reading, base_extractiveness, 10, 0.58).
narrative_ontology:measurement(wto__be_t15, wto_dsb_authority__judicial_activism_reading, base_extractiveness, 15, 0.62).
narrative_ontology:measurement(wto__be_t20, wto_dsb_authority__judicial_activism_reading, base_extractiveness, 20, 0.65).
narrative_ontology:measurement(wto__be_t25, wto_dsb_authority__judicial_activism_reading, base_extractiveness, 25, 0.68).
narrative_ontology:measurement(wto__be_t30, wto_dsb_authority__judicial_activism_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(wto__su_t0, wto_dsb_authority__judicial_activism_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(wto__su_t5, wto_dsb_authority__judicial_activism_reading, suppression_requirement, 5, 0.36).
narrative_ontology:measurement(wto__su_t10, wto_dsb_authority__judicial_activism_reading, suppression_requirement, 10, 0.44).
narrative_ontology:measurement(wto__su_t15, wto_dsb_authority__judicial_activism_reading, suppression_requirement, 15, 0.5).
narrative_ontology:measurement(wto__su_t20, wto_dsb_authority__judicial_activism_reading, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(wto__su_t25, wto_dsb_authority__judicial_activism_reading, suppression_requirement, 25, 0.62).
narrative_ontology:measurement(wto__su_t30, wto_dsb_authority__judicial_activism_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(wto_dsb_authority__judicial_activism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(wto_dsb_authority__judicial_activism_reading, wto_dsb_authority__binding_referee_reading).
narrative_ontology:affects_constraint(wto_dsb_authority__judicial_activism_reading, wto_dsb_authority__advisory_coordination_reading).

% DUAL FORMULATION NOTE:
% One kernel (wto_dsb_authority), three readings. This story is the judicial-activism reading; the binding-referee and advisory-coordination readings share the referent (the DSB's interpretive authority) but differ in how they structure the relation between adjudicator and member states. The readings carry different epsilon values over the same standing arrangement because they assess it by different lights: activism sees created obligations (high), the referee reading sees treaty application (moderate), the advisory reading sees non-binding guidance that preserves member discretion (low). They are separate constraints, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(wto_dsb_authority__judicial_activism_reading, powerful, 0.32).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
