% ============================================================================
% CONSTRAINT STORY: eu_council_unanimity__diplomatic_capital_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_eu_council_unanimity__diplomatic_capital_reading, []).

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
 *   constraint_id: eu_council_unanimity__diplomatic_capital_reading
 *   human_readable: EU Council Unanimity as Consensus-Building (Diplomatic Capital Reading)
 *   domain: institutional/political
 *
 * SUMMARY:
 *   The EU Council's unanimity requirement governs treaty change, core
 *   foreign and security policy, and treaty-level tax measures (among other
 *   areas). This story is the diplomatic_capital_reading of that kernel:
 *   unanimity is a consensus-building requirement that forces iterative
 *   negotiation and, by making every government an author of the final
 *   package, strengthens policy legitimacy and durability. The reading is
 *   authored alone, as one constraint with one extractiveness: the sibling
 *   readings (sovereignty_guarantor_reading, veto_trap_reading) are separate
 *   constraints linked in the network, not perspectives folded into this
 *   file. Interval 0-30 is read as 1993-2023, from the Maastricht CFSP pillar
 *   through the post-2022 sanctions era; base_properties are the interval-end
 *   (T=30) values. Explicit assumption: the constraint is the unanimity rule
 *   as practiced in the Council, not any single policy file.
 *
 * KEY AGENTS:
 *   - council_presidency: administers and brokers the negotiation (organized/constrained)
 *   - european_commission: proposal power, no Council vote (institutional/constrained)
 *   - action_seeking_member_states: bear persuasion and delay costs (powerful/constrained)
 *   - holdout_member_states: consent is the scarce good, accommodations flow their way (powerful/constrained)
 *   - small_member_states: formal parity at the table under unanimity (moderate/constrained)
 *   - european_parliament: consulted, not deciding (institutional/constrained)
 *   - court_of_justice_eu: adjudicates legal-basis boundaries (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(eu_council_unanimity__diplomatic_capital_reading, 0.26).
domain_priors:suppression_score(eu_council_unanimity__diplomatic_capital_reading, 0.2).
domain_priors:theater_ratio(eu_council_unanimity__diplomatic_capital_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(eu_council_unanimity__diplomatic_capital_reading, extractiveness, 0.26).
narrative_ontology:constraint_metric(eu_council_unanimity__diplomatic_capital_reading, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(eu_council_unanimity__diplomatic_capital_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(eu_council_unanimity__diplomatic_capital_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(eu_council_unanimity__diplomatic_capital_reading, resistance, 0.32).

% --- Constraint claim ---
narrative_ontology:constraint_claim(eu_council_unanimity__diplomatic_capital_reading, rope).
narrative_ontology:human_readable(eu_council_unanimity__diplomatic_capital_reading, "EU Council Unanimity as Consensus-Building (Diplomatic Capital Reading)").
narrative_ontology:topic_domain(eu_council_unanimity__diplomatic_capital_reading, "institutional/political").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(eu_council_unanimity__diplomatic_capital_reading, '6423f97f-2fe9-4863-8383-f7104ae9e6c9').
narrative_ontology:cs_kernel_codification('6423f97f-2fe9-4863-8383-f7104ae9e6c9', formalized).
narrative_ontology:cs_authority_grounding('6423f97f-2fe9-4863-8383-f7104ae9e6c9', lineage).
narrative_ontology:cs_interpretation_layer_present('6423f97f-2fe9-4863-8383-f7104ae9e6c9').
narrative_ontology:cs_reading_relation('6423f97f-2fe9-4863-8383-f7104ae9e6c9', eu_council_unanimity__sovereignty_guarantor_reading, coexists_with).
narrative_ontology:cs_reading_relation('6423f97f-2fe9-4863-8383-f7104ae9e6c9', eu_council_unanimity__veto_trap_reading, coexists_with).
narrative_ontology:cs_axiom('6423f97f-2fe9-4863-8383-f7104ae9e6c9', foundational, consent_produces_durable_compliance).
narrative_ontology:cs_axiom_status(consent_produces_durable_compliance, holdable).
narrative_ontology:cs_axiom_grounding('6423f97f-2fe9-4863-8383-f7104ae9e6c9', consent_produces_durable_compliance, empirically_contingent).
narrative_ontology:cs_axiom('6423f97f-2fe9-4863-8383-f7104ae9e6c9', secondary, iterative_negotiation_improves_mutual_acceptability).
narrative_ontology:cs_axiom_status(iterative_negotiation_improves_mutual_acceptability, holdable).
narrative_ontology:cs_axiom_grounding('6423f97f-2fe9-4863-8383-f7104ae9e6c9', iterative_negotiation_improves_mutual_acceptability, instrumental).
narrative_ontology:cs_reference_frame('6423f97f-2fe9-4863-8383-f7104ae9e6c9', negotiated_consent_legitimacy).
narrative_ontology:cs_drift_state('6423f97f-2fe9-4863-8383-f7104ae9e6c9', contemporary_polarization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6423f97f-2fe9-4863-8383-f7104ae9e6c9', '').
narrative_ontology:cs_kernel_id(eu_council_unanimity__diplomatic_capital_reading, eu_council_unanimity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(eu_council_unanimity__diplomatic_capital_reading, holdout_member_states).
narrative_ontology:constraint_beneficiary(eu_council_unanimity__diplomatic_capital_reading, small_member_states).
narrative_ontology:constraint_victim(eu_council_unanimity__diplomatic_capital_reading, action_seeking_member_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(eu_council_unanimity__diplomatic_capital_reading, action_seeking_member_states).
narrative_ontology:constraint_vindicates(eu_council_unanimity__diplomatic_capital_reading, consensus_decision_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the six-month chair. Sets the Council agenda, drafts compromise texts, runs negotiating rounds, and brokers the package deals that bring every delegation to consent. Gains at most reputational credit for success and owns the blame for stalled files. Cannot exit the institution it chairs; its influence depends on all sides trusting it as an honest broker.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__diplomatic_capital_reading, council_presidency, agenda_setter,
    organized, immediate, constrained, continental).

% Holds the formal right of initiative in most unanimity domains: drafts the proposal, adjusts it through negotiation, and can withdraw it if consensus fails. Has no vote in the Council. Its officials must anticipate every capital's red lines before the first meeting, and adoption is the measure of success.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__diplomatic_capital_reading, european_commission, agenda_setter,
    institutional, generational, constrained, continental).

% Governments that want a common decision (a sanctions package, a treaty-level tax measure) and therefore carry the costs of persuasion: bilateral outreach, linkage offers, and waiting. They contribute to packages that satisfy blockers and absorb the domestic cost of delay. They cannot leave the Council, and changing the voting rule would require consent from the very states they must persuade.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__diplomatic_capital_reading, action_seeking_member_states, payer,
    powerful, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(eu_council_unanimity__diplomatic_capital_reading, action_seeking_member_states, beneficiary).

% Governments whose consent is withheld and whose objections must be addressed. Their position converts into text adjustments, derogations, or linked concessions, though which state plays this role rotates across files and time. They also bear isolation pressure and reputational cost when they block.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__diplomatic_capital_reading, holdout_member_states, beneficiary,
    powerful, biographical, constrained, continental).

% Governments whose voting weight is small but whose consent is formally equal under unanimity. The rule gives them a seat at every table and leverage disproportionate to their size; under majority voting their preferences would more often be outvoted. They defend the rule across policy areas, not only when they block.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__diplomatic_capital_reading, small_member_states, beneficiary,
    moderate, generational, constrained, continental).

% Is consulted, not deciding, in the unanimity domains (taxation, parts of foreign policy, treaty change). Has repeatedly called for majority voting; its members can publicize blockage but cannot unlock it. Sees the negotiation from outside the chamber where it happens.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__diplomatic_capital_reading, european_parliament, excluded,
    institutional, generational, constrained, continental).

% Adjudicates legal-basis disputes: whether a measure falls under a unanimity basis (taxation, foreign policy) or a majority basis, and whether unanimity-based measures respect the treaties. Does not set policy; its rulings shift which decision rule applies and therefore where negotiation happens.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__diplomatic_capital_reading, court_of_justice_eu, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(eu_council_unanimity__diplomatic_capital_reading, holdout_member_states).
narrative_ontology:fixing_cost_class(eu_council_unanimity__diplomatic_capital_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a decision rule under which sovereign, heterogeneous member states can undertake joint commitments (sanctions, foreign policy, treaty-level tax measures) only after every government's objection has been negotiated into the package. Iteration aggregates red lines into a text all can own, which is what lets the decision be implemented by the states rather than imposed on them.
% TRANSFER_FUNCTION: Moves diplomatic capital, time, and negotiated concessions: action-seeking governments spend persuasion and linkage resources; withholding governments receive text adjustments, derogations, or linked offers; the presidency transfers brokering capacity; and the adopted measure carries transferred legitimacy into national implementation.
% ABSENT_VOICES: European publics, NGOs, and would-be policy beneficiaries are not at the table; the European Parliament is consulted but does not decide. They would push for faster action and for majority voting where they see blockage serving particular interests. Sanction targets and regulated firms affected by the eventual measure are likewise absent. The consent recorded is therefore consent of governments, not of policy publics.
% DISAPPEARANCE_RATIONALE: If the rule vanished overnight, the Council's bargaining pattern, the presidency's brokerage role, small states' leverage, and package-deal logrolling would reorganize immediately. Decisions would arrive faster and with a different durability profile, and the consent protection governments currently claim would be gone.
% FOUNDING_PROBLEM: How to bind sovereign states with heterogeneous interests, in policy areas touching core state prerogatives (tax, foreign policy, treaty change), to collective action each government would own and implement.
% FOUNDING_PROBLEM_CORROBORATION: The European Commission and the European Parliament (neither a beneficiary of the rule) attest the sovereignty concern differently: the Commission works the process daily and Parliament repeatedly demands its abolition, both documenting that the problem is live. Historians of European integration document the founding concern from outside current beneficiaries. No independent body attests that unanimity as practiced today solves the problem rather than serving those who hold vetoes.
narrative_ontology:disappearance_verdict(eu_council_unanimity__diplomatic_capital_reading, world_rearranges).
narrative_ontology:founding_problem_status(eu_council_unanimity__diplomatic_capital_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(eu_council_unanimity__diplomatic_capital_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(eu_council_unanimity__diplomatic_capital_reading, 'none', 1).
narrative_ontology:epsilon_provenance(eu_council_unanimity__diplomatic_capital_reading, 0.26, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(eu_council_unanimity__diplomatic_capital_reading_tests).
:- end_tests(eu_council_unanimity__diplomatic_capital_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.26 is low relative to majoritarian-extraction constraints but not zero: negotiation consumes time and diplomatic resources and produces accommodations that are not shared by all. Suppression 0.20: the rule does not coerce acceptance of a decision, but it forecloses majority voting in its domains and exerts consensus pressure on holdouts. Theater 0.22: most negotiating activity is substantive drafting and coalition work; a share of public 'consensus' language in conclusions is declaratory. Accessibility collapse 0.38: alternatives persist nearby (QMV in adjacent domains, passerelle clauses, enhanced cooperation, intergovernmental agreements), yet changing the rule itself requires unanimity, so exit from the rule is far costlier than exit from any decision. Resistance 0.32: reform-minded governments, the European Parliament, and policy advocates actively resist the rule. The temporal series shares one grid (0, 6, 12, 18, 24, 30): extractiveness and theater rise modestly as membership grew from 12 to 27 and bargaining rounds multiplied; no suppression series is authored because this story does not track enforcement-capacity change (the static enforcement picture is carried by the scalar). Claimed type (rope) and the metrics are authored independently: the claim states the reading's structural belief, the metrics state what the arrangement's operation looks like, and any divergence between them is a measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally, not rhetorically. Small states and holdouts experience unanimity as protection and leverage: their consent cannot be bypassed, so their directionality sits on the beneficiary side. Action-seeking governments experience the same rule as friction and package cost: high directionality. The presidency and Commission sit near symmetric as brokers, gaining reputational credit while bearing negotiation work. Within the 'institutional' power atom the three institutional seats still diverge: the Commission sets the proposal, Parliament is shut out of the decision, and the Court polices the boundary. Parliament sees a closed door rather than a cost or a benefit. The engine computes these per-seat classifications from the authored structural data; the authored rope claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are holdout_member_states and small_member_states: the consent requirement delivers accommodations to the first and equal voice to the second, so their derived directionality sits on the beneficiary side (low d). Declared victims are action_seeking_member_states: they carry persuasion costs, package payments, and delay, so their derived directionality sits on the target side (high d). The presidency, Commission, Parliament, and Court appear in neither array; their d comes from power-atom fallbacks, which correctly leaves them near symmetric or outside the extraction axis (Parliament is excluded from the deciding chamber rather than paying or collecting). No directionality_overrides are authored: overrides apply per power atom, and holdouts and action-seekers share the 'powerful' atom, so an override would blur two seats the structural data already distinguishes. All member-state seats are continental, so the engine's scope modifier applies uniformly.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether unanimity's consensus function is live or whether its mandate is dead and only ritual persists. This reading says live: negotiation produces texts governments later implement. The veto-trap reading says atrophied into side-payment extraction. Two omegas carry the resolving evidence: side_payment_capture (are concessions policy-relevant improvements or rents?) and durability_payoff (do unanimous decisions actually comply better?). Policy-relevant concessions plus a measurable durability difference support the live-function account; pure rents with no durability difference support mandatrophy. The R5 pair authored here is founding_problem_status=live with disappearance_verdict=world_rearranges, which is not the dead-plus-world_rearranges mismatch, and the underlying question stays genuinely open in the omega set.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading (diplomatic_capital_reading) of the kernel eu_council_unanimity; sibling readings (sovereignty_guarantor_reading, veto_trap_reading) classify the same formal rule very differently. Where is the disagreement structurally located?',
    'Compare the three readings'' authored extractiveness, beneficiary declarations, and stakeholder directionalities for the same formal rule, and identify which structural element (negotiation cost, consent protection, blocking leverage) drives each classification difference.',
    'If the veto-trap reading better fits a given domain (for example sanctions bargaining), the low extractiveness authored here is wrong for that domain; if the sovereignty reading better fits taxation, the coordination framing here overstates mutuality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: same kernel, three live readings with different extractiveness.').

omega_variable(
    side_payment_capture,
    'Are the adjustments, derogations, and linked concessions that bring holdouts along legitimate improvements to the common policy, or rents exchanged for consent?',
    'Case-level study of concessions in specific files: whether the accommodation is policy-relevant (improves the shared measure for all parties) or benefits the holdout alone (budget transfers, permanent opt-outs, unrelated linkage).',
    'If rents dominate, the receipt is not diffuse but concentrated in holdout_member_states and the arrangement reads as asymmetric extraction rather than consensus-building; extractiveness would be substantially higher than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(side_payment_capture, empirical, 'Whether holdout accommodations are policy improvements or rents.').

omega_variable(
    durability_payoff,
    'Do decisions adopted unanimously actually produce more durable compliance than comparable qualified-majority decisions?',
    'Compare implementation and defection rates for Council decisions adopted by unanimity versus by qualified majority in comparable policy areas (transposition, sanctions follow-through, foreign-policy implementation).',
    'If there is no durability difference, the legitimacy payoff that justifies the negotiation cost is unproven and the low authored extractiveness reduces to coordination cost without its payoff; the reading collapses toward the veto-trap account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(durability_payoff, empirical, 'Whether the legitimacy payoff of unanimous consent is empirically real.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(eu_council_unanimity__diplomatic_capital_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(eu_c_tr_t0, eu_council_unanimity__diplomatic_capital_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(eu_c_tr_t6, eu_council_unanimity__diplomatic_capital_reading, theater_ratio, 6, 0.12).
narrative_ontology:measurement(eu_c_tr_t12, eu_council_unanimity__diplomatic_capital_reading, theater_ratio, 12, 0.14).
narrative_ontology:measurement(eu_c_tr_t18, eu_council_unanimity__diplomatic_capital_reading, theater_ratio, 18, 0.16).
narrative_ontology:measurement(eu_c_tr_t24, eu_council_unanimity__diplomatic_capital_reading, theater_ratio, 24, 0.19).
narrative_ontology:measurement(eu_c_tr_t30, eu_council_unanimity__diplomatic_capital_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(eu_c_be_t0, eu_council_unanimity__diplomatic_capital_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(eu_c_be_t6, eu_council_unanimity__diplomatic_capital_reading, base_extractiveness, 6, 0.2).
narrative_ontology:measurement(eu_c_be_t12, eu_council_unanimity__diplomatic_capital_reading, base_extractiveness, 12, 0.21).
narrative_ontology:measurement(eu_c_be_t18, eu_council_unanimity__diplomatic_capital_reading, base_extractiveness, 18, 0.22).
narrative_ontology:measurement(eu_c_be_t24, eu_council_unanimity__diplomatic_capital_reading, base_extractiveness, 24, 0.24).
narrative_ontology:measurement(eu_c_be_t30, eu_council_unanimity__diplomatic_capital_reading, base_extractiveness, 30, 0.26).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(eu_council_unanimity__diplomatic_capital_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(eu_council_unanimity__diplomatic_capital_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(eu_council_unanimity__diplomatic_capital_reading, eu_council_unanimity__sovereignty_guarantor_reading).
narrative_ontology:affects_constraint(eu_council_unanimity__diplomatic_capital_reading, eu_council_unanimity__veto_trap_reading).

% DUAL FORMULATION NOTE:
% Kernel eu_council_unanimity is decomposed into three readings linked as a constraint family: diplomatic_capital_reading (this file), sovereignty_guarantor_reading, and veto_trap_reading. The readings share the formal rule and differ in authored extractiveness, beneficiary structure, and stakeholder directionalities. This file authors only its own reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
