% ============================================================================
% CONSTRAINT STORY: basic_law_interpretive_boundary__parliamentary_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_basic_law_interpretive_boundary__parliamentary_sovereignty_reading, []).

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
 *   constraint_id: basic_law_interpretive_boundary__parliamentary_sovereignty_reading
 *   human_readable: Knesset Sovereignty over Basic Law Interpretation and Amendment
 *   domain: constitutional law / comparative constitutionalism / judicial review theory
 *
 * SUMMARY:
 *   The Knesset, as the constituent body that enacted the Basic Laws, retains
 *   final authority to say what they mean: it may amend them by simple
 *   majority and may legislate past a Supreme Court interpretation, including
 *   through an override clause. This story is one reading of the contested
 *   kernel basic_law_interpretive_boundary
 *   (parliamentary_sovereignty_reading), authored as a single Îµ-invariant
 *   constraint. The referent is the standing Knesset-court arrangement over
 *   Basic Law interpretation, assessed by this reading's own lights:
 *   democratic self-government with a narrow residue of cost borne by
 *   permanent minorities and by the international treaty limit. The metrics
 *   follow that assessment rather than the critics'. Interval 0-30 maps to
 *   1995-2025.
 *
 * KEY AGENTS:
 *   - knesset_majority_coalition: agenda-setter and beneficiary (institutional/arbitrage) - sets the interpretive rule and collects the authority it confers
 *   - israeli_supreme_court: payer (institutional/constrained) - its interpretations are overridable, not binding
 *   - opposition_blocs: payer (organized/constrained) - minority factions whose only institutional channel is the court
 *   - arab_palestinian_citizens: payer (powerless/trapped) - permanent minority under simple-majority rules
 *   - rights_petitioners: payer (powerless/constrained) - remedies are reversible after the fact
 *   - majority_electorate: beneficiary (organized/mobile) - obtains policy without judicial veto, exits via the ballot
 *   - international_treaty_counterparties: excluded (institutional/constrained) - the one acknowledged external limit, with no domestic channel
 *   - constitutional_scholars: observer (analytical/analytical) - describe and contest the arrangement without deciding anything
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, 0.28).
domain_priors:suppression_score(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, 0.5).
domain_priors:theater_ratio(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, "Knesset Sovereignty over Basic Law Interpretation and Amendment").
narrative_ontology:topic_domain(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, "constitutional law / comparative constitutionalism / judicial review theory").

domain_priors:requires_active_enforcement(basic_law_interpretive_boundary__parliamentary_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, '25ca12f3-3d85-4a42-96e0-788c9a65d4b9').
narrative_ontology:cs_kernel_codification('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', formalized).
narrative_ontology:cs_authority_grounding('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', practice).
narrative_ontology:cs_interpretation_layer_present('25ca12f3-3d85-4a42-96e0-788c9a65d4b9').
narrative_ontology:cs_reading_relation('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', basic_law_interpretive_boundary__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', basic_law_interpretive_boundary__balanced_contestation_reading, influences).
narrative_ontology:cs_axiom('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', foundational, popular_sovereignty_grounds_constitutional_meaning).
narrative_ontology:cs_axiom_status(popular_sovereignty_grounds_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', popular_sovereignty_grounds_constitutional_meaning, deontological).
narrative_ontology:cs_axiom('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', foundational, simple_majority_amendment_is_constitutionally_sufficient).
narrative_ontology:cs_axiom_status(simple_majority_amendment_is_constitutionally_sufficient, holdable).
narrative_ontology:cs_axiom_grounding('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', simple_majority_amendment_is_constitutionally_sufficient, conventional).
narrative_ontology:cs_reference_frame('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', legislative_supremacy_framework).
narrative_ontology:cs_drift_state('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', post_judicial_review_consolidation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('25ca12f3-3d85-4a42-96e0-788c9a65d4b9', '').
narrative_ontology:cs_kernel_id(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, basic_law_interpretive_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, knesset_majority_coalition).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, majority_electorate).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, israeli_supreme_court).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, opposition_blocs).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, arab_palestinian_citizens).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, rights_petitioners).
narrative_ontology:constraint_vindicates(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, parliamentary_sovereignty_doctrine).
narrative_ontology:constraint_vindicates(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, democratic_majoritarian_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The coalition holding a Knesset majority. It decides what a Basic Law means when the Supreme Court reads the text differently, and it can amend the text by simple majority or legislate an override. Coalition discipline, not any external check, is the practical limit on how far it can go. Its exit from the arrangement is not escape but control: it can rewrite the rules it operates under, and it loses that position only by losing an election.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, knesset_majority_coalition, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, knesset_majority_coalition, beneficiary).

% Exercises judicial review over Basic Laws and legislation and issues interpretations that the Knesset can set aside. Its judgments carry public authority, delay and agenda-setting power, but no mechanism makes them binding against a determined majority. It cannot leave the constitutional order; its options are to decide narrowly, to defer, or to risk an override that would leave it formally weaker.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, israeli_supreme_court, payer,
    institutional, generational, constrained, national).

% Knesset factions outside the majority. They can win arguments and elections but cannot change an interpretive outcome while they remain a minority. They rely on the court as the one institutional channel that can produce outcomes a majority does not want, which is exactly the channel the arrangement subordinates. Their exit is electoral: a future majority, not a present remedy.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, opposition_blocs, payer,
    organized, biographical, constrained, national).

% A permanent national minority that is not, by any realistic electoral arithmetic, a potential Knesset majority. Under simple-majority amendment and override, any protection they hold exists only as long as the majority chooses not to reverse it. Emigration is the formal exit; within the demos, they carry the cost of rules written by others without an expectation of ever writing them.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, arab_palestinian_citizens, payer,
    powerless, generational, trapped, national).

% Individuals and organizations who litigate rights claims under Basic Law: Human Dignity and Liberty and similar provisions. They can obtain a court remedy but not a durable one: a simple-majority amendment or override can reverse the precedent after the fact. Their options are to keep litigating for delay and public attention, or to accept the legislative outcome.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, rights_petitioners, payer,
    powerless, biographical, constrained, national).

% Voters in the winning coalition. They obtain the policy their majority supports without a judicial veto, and they can change the government if they dislike the result. Their exit is the ballot, and it is real; the cost of the arrangement falls on people who cannot use it.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, majority_electorate, beneficiary,
    organized, biographical, mobile, national).

% Other states and international bodies with treaty relations. Under this reading they are the one acknowledged external limit: the Knesset's authority is complete over domestic constitutional meaning but is exercised within standing international obligations. They have no vote in the Knesset and no channel to invalidate a Basic Law; their leverage is diplomatic and reciprocal, not constitutional.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, international_treaty_counterparties, excluded,
    institutional, generational, constrained, global).

% Israeli and comparative constitutional academics who describe, contest and theorize the arrangement. They hold no office and decide nothing; their influence runs through argument, testimony and public debate, and they disagree sharply among themselves about whether the Knesset's ultimate authority is a defect or a legitimate design.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, knesset_majority_coalition).
narrative_ontology:fixing_cost_class(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single final decider on the meaning of the Basic Laws. Where the Knesset and the Supreme Court read the same text differently, one of them must have the last word or the application of law stalls; the arrangement locates that last word in the elected legislature, so a disputed question can always be resolved by an enacted answer.
% TRANSFER_FUNCTION: Moves final interpretive authority, and with it control over contested policy, from the Supreme Court to the Knesset majority coalition. The cost of reversal moves from the majority (which would otherwise lose in court) to those who cannot assemble a majority: opposition blocs, permanent minorities, and individual rights litigants.
% ABSENT_VOICES: Arab-Palestinian citizens, individual rights petitioners and international human rights bodies would object that rights held against a majority are revocable by that same majority. They are absent not from the country but from the deciding room: a permanent minority cannot reach a Knesset majority, and treaty bodies have no standing to invalidate a Basic Law.
% DISAPPEARANCE_RATIONALE: If the Knesset's power to amend Basic Laws by simple majority and to override judicial review vanished overnight, the Supreme Court would become the final interpreter of contested constitutional text, entrenched provisions would harden, coalition policy on religion, security and citizenship would become reviewable on the merits, and party competition would reorganize around who appoints judges rather than who wins elections.
% FOUNDING_PROBLEM: A state with Basic Laws but no written constitution and no constitutional convention needed an answer to who decides when the legislature and the court disagree about what those laws mean. The Knesset's authority as the constituent body is that answer: the same body that enacted the Basic Laws interprets and revises them.
% FOUNDING_PROBLEM_CORROBORATION: The Knesset majority and its legal defenders attest the problem is still live, framing the court's review as an unelected veto. The Supreme Court, the Attorney General's office and most constitutional scholars attest that the specific problem (no final decider) is already solved in practice and that the arrangement now shields coalition policy from review. Neither attestation comes from outside the benefiting set for the Knesset's account; the court and scholarly accounts sit outside the coalition's beneficiary set, and the scholarly community itself is split.
narrative_ontology:disappearance_verdict(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(basic_law_interpretive_boundary__parliamentary_sovereignty_reading_tests).
:- end_tests(basic_law_interpretive_boundary__parliamentary_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   claimed_type is tangled_rope because the arrangement does two things at once: it settles a real coordination problem (finality over contested constitutional meaning) and it transfers interpretive control to whichever coalition holds a majority. Îµ is authored at 0.28: by this reading's own lights the arrangement is legitimate self-government, and the residue above zero is the permanent minority's irreversibility plus the treaty limit, not a charge of bad faith. Suppression is 0.50 - the judicial alternative is not abolished, only subordinated, and the Knesset's override power is asserted more often than exercised. Theater is 0.45: the Basic Laws carry constitutional form (entrenchment clauses, review, constitutional rhetoric) while the amendment power stays simple-majority, so part of the apparatus is form rather than constraint. Accessibility collapse is 0.55: review survives, its finality does not. Resistance is 0.65: the court, parts of the legal establishment, minority blocs and international bodies push back. The three measurement series share one time grid, with the endpoint of each matching its base_properties value.
 *
 * PERSPECTIVAL GAP:
 *   From the coalition seat the arrangement is self-government: an elected body answers an unelected one. From the court's seat every judgment is advisory in the last instance, which converts reasoning into persuasion aimed at a political audience. From the Arab citizen's seat the same structure is one in which protection exists at the pleasure of a majority that will never be them. From the treaty counterparty's seat the sovereign is formally unconstrained except by obligations it can reinterpret. The engine computes these per-seat divergences from power and exit options; the prose does not classify them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: knesset_majority_coalition (arbitrage exit - it can rewrite the rules it operates under) and majority_electorate (mobile exit - the ballot). Targets: israeli_supreme_court (constrained - no exit from the order, only from the decision), opposition_blocs (constrained - electoral exit only), arab_palestinian_citizens (trapped - permanent minority), rights_petitioners (constrained - the remedy is reversible). Treaty counterparties are excluded rather than paying: they have no domestic channel. Scholars are observers: neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (no final decider) is honestly contested as to whether it is live. The mismatch check runs on founding_problem_status x disappearance_verdict: contested + world_rearranges yields no capture flag, because the arrangement is not a surviving shell of a dead function but a live structure whose function is disputed. Had the status been dead while the verdict was world_rearranges, that would have been the zombie signal. The coordination function is real and the beneficiaries of the current allocation are also real; the same structure serves both, which is exactly why it reads as hybrid rather than as either pure coordination or pure extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_authority_location,
    'This story is one reading of kernel basic_law_interpretive_boundary. Where is the disagreement with the sibling readings located: in the text of the Basic Laws, or in who is entitled to say what they mean?',
    'Compare the readings'' axioms. The judicial supremacy reading holds the Basic Laws to be a higher-order framework binding the Knesset; the balanced reading holds both institutions bounded; this reading holds the Knesset final. The text is shared; the attribution of final authority is what differs.',
    'If the disagreement is authority attribution rather than textual meaning, per-seat directionality inverts across readings: the Knesset is the beneficiary here and the target under judicial supremacy, and the court is the reverse. The engine computes different per-seat types over the same kernel.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_authority_location, conceptual, 'The kernel''s contest is over final authority, not over the text''s meaning.').

omega_variable(
    majority_self_binding_credibility,
    'Can a simple-majority sovereign credibly bind itself through entrenchment clauses, or does the amendment power dissolve every purported constraint?',
    'Observe whether entrenched Basic Law provisions survive a determined majority. The Nation-State Law and the override-clause push are the natural experiments; a Knesset that leaves an entrenchment clause intact when it wants the underlying policy would be evidence of credible self-binding.',
    'If self-binding is not credible, the arrangement''s coordination function is thinner than claimed and effective extraction borne by minorities rises toward the pure-extraction end for those seats. If it is credible, part of the measured extraction is coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(majority_self_binding_credibility, empirical, 'Whether entrenchment constrains a simple-majority sovereign in fact.').

omega_variable(
    permanent_minority_cost_classification,
    'Is the cost borne by Arab-Palestinian citizens the ordinary cost of losing elections, or an asymmetric extraction that no election can reverse?',
    'Track over multiple electoral cycles whether the affected position can plausibly change hands. A minority that can never be a majority is in a different structural position from an opposition bloc that can.',
    'If permanent, that seat''s directionality sits at the full-target end and its per-seat type reads as pure extraction rather than hybrid; if the position is reversible, the reading''s democratic framing covers it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(permanent_minority_cost_classification, empirical, 'Whether a permanent minority''s loss is reversible or structural.').

omega_variable(
    treaty_constraint_reality,
    'Do international treaty obligations actually constrain the Knesset''s interpretive sovereignty, or are they internalized only as interpretive presumptions the legislature may set aside?',
    'Compare Knesset practice where a Basic Law amendment conflicts with a treaty obligation against the reading''s claim that treaties are the one acknowledged external limit. Judicial treatment of treaties in Israeli law is the evidence.',
    'If treaties are only presumptive, the reading''s ''unconstrained except treaties'' collapses toward fully unconstrained, lowering the acknowledged external limit to near zero and raising measured extraction for those relying on international protection.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(treaty_constraint_reality, empirical, 'Whether treaty obligations bind the sovereign in fact.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(basi_tr_t0, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(basi_tr_t6, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(basi_tr_t12, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(basi_tr_t18, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(basi_tr_t24, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(basi_tr_t30, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(basi_be_t0, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(basi_be_t6, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, base_extractiveness, 6, 0.2).
narrative_ontology:measurement(basi_be_t12, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, base_extractiveness, 12, 0.22).
narrative_ontology:measurement(basi_be_t18, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, base_extractiveness, 18, 0.24).
narrative_ontology:measurement(basi_be_t24, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, base_extractiveness, 24, 0.27).
narrative_ontology:measurement(basi_be_t30, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, base_extractiveness, 30, 0.28).

% Suppression requirement over time
narrative_ontology:measurement(basi_su_t0, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(basi_su_t6, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, suppression_requirement, 6, 0.36).
narrative_ontology:measurement(basi_su_t12, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(basi_su_t18, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, suppression_requirement, 18, 0.46).
narrative_ontology:measurement(basi_su_t24, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(basi_su_t30, basic_law_interpretive_boundary__parliamentary_sovereignty_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, judicial_supremacy_reading).
narrative_ontology:affects_constraint(basic_law_interpretive_boundary__parliamentary_sovereignty_reading, balanced_contestation_reading).

% DUAL FORMULATION NOTE:
% Constraint family: basic_law_interpretive_boundary. This file is the parliamentary_sovereignty_reading. The family decomposes by authority attribution over a shared referent, and each reading carries its own stable Îµ: this reading attributes near-final authority to the elected legislature and therefore authors a low Îµ, while the judicial supremacy reading attributes binding authority to the court and would author a higher Îµ for the same arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
