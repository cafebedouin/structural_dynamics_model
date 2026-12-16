% ============================================================================
% CONSTRAINT STORY: first_amendment_speech_protection__absolutist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_first_amendment_speech_protection__absolutist_reading, []).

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
 *   constraint_id: first_amendment_speech_protection__absolutist_reading
 *   human_readable: First Amendment Speech Protection (Absolutist Reading: 'no law' means no law)
 *   domain: legal/constitutional/speech_regulation
 *
 * SUMMARY:
 *   The speech clause is a contested kernel: one text, several structurally
 *   distinct readings. This story is the absolutist reading: 'no law' means
 *   no law, protection is categorical, and the only exceptions are the narrow
 *   historical ones the tradition has always recognized. The arrangement
 *   under contest is the standing regime of maximal protection with its
 *   closed exception list, which this reading defends as the text's plain
 *   command. Two sibling readings of the same kernel are linked by network
 *   edges: the harm-limited reading (protection yields to demonstrable
 *   unconsented-to harm) and the categorical-balancing reading (protection is
 *   decided by weighing speech value against harm). The family's epsilon
 *   values differ because their victim sets differ: the absolutist reading's
 *   referent externalizes harm onto targeted minorities, while the
 *   harm-limited reading's referent is designed to internalize it. All three
 *   share the kernel text; none shares another's structural delta.
 *
 * KEY AGENTS:
 *   - appellate_courts: agenda setter (institutional/constrained) - administer the categorical rule and its doctrinal exceptions
 *   - majority_speakers: primary beneficiary (powerful/mobile) - protected expression accrues to them at almost no cost
 *   - commercial_publishers_and_platforms: beneficiary (institutional/arbitrage) - monetize the protected speech economy and can relocate across jurisdictions
 *   - targeted_minority_communities: primary target (powerless/constrained) - bear the harm of protected hostility without remedy
 *   - harassment_claimants: target and excluded claimant (powerless/trapped) - barred from the conversation as harm claimants
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical) - document the regime's exceptionalism among liberal democracies
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(first_amendment_speech_protection__absolutist_reading, 0.58).
domain_priors:suppression_score(first_amendment_speech_protection__absolutist_reading, 0.35).
domain_priors:theater_ratio(first_amendment_speech_protection__absolutist_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(first_amendment_speech_protection__absolutist_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(first_amendment_speech_protection__absolutist_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(first_amendment_speech_protection__absolutist_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(first_amendment_speech_protection__absolutist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(first_amendment_speech_protection__absolutist_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(first_amendment_speech_protection__absolutist_reading, tangled_rope).
narrative_ontology:human_readable(first_amendment_speech_protection__absolutist_reading, "First Amendment Speech Protection (Absolutist Reading: 'no law' means no law)").
narrative_ontology:topic_domain(first_amendment_speech_protection__absolutist_reading, "legal/constitutional/speech_regulation").

domain_priors:requires_active_enforcement(first_amendment_speech_protection__absolutist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(first_amendment_speech_protection__absolutist_reading, 'dab27366-3e3e-4ed4-abdd-30753c58c4be').
narrative_ontology:cs_kernel_codification('dab27366-3e3e-4ed4-abdd-30753c58c4be', fixed_text).
narrative_ontology:cs_authority_grounding('dab27366-3e3e-4ed4-abdd-30753c58c4be', lineage).
narrative_ontology:cs_interpretation_layer_present('dab27366-3e3e-4ed4-abdd-30753c58c4be').
narrative_ontology:cs_reading_relation('dab27366-3e3e-4ed4-abdd-30753c58c4be', first_amendment_speech_protection__harm_limited_reading, forecloses).
narrative_ontology:cs_reading_relation('dab27366-3e3e-4ed4-abdd-30753c58c4be', first_amendment_speech_protection__categorical_balancing_reading, coexists_with).
narrative_ontology:cs_axiom('dab27366-3e3e-4ed4-abdd-30753c58c4be', foundational, categorical_protection_admits_no_harm_based_exception).
narrative_ontology:cs_axiom_status(categorical_protection_admits_no_harm_based_exception, holdable).
narrative_ontology:cs_axiom_grounding('dab27366-3e3e-4ed4-abdd-30753c58c4be', categorical_protection_admits_no_harm_based_exception, deontological).
narrative_ontology:cs_axiom('dab27366-3e3e-4ed4-abdd-30753c58c4be', secondary, historical_exception_list_is_closed_and_strictly_construed).
narrative_ontology:cs_axiom_status(historical_exception_list_is_closed_and_strictly_construed, holdable).
narrative_ontology:cs_axiom_grounding('dab27366-3e3e-4ed4-abdd-30753c58c4be', historical_exception_list_is_closed_and_strictly_construed, conventional).
narrative_ontology:cs_reference_frame('dab27366-3e3e-4ed4-abdd-30753c58c4be', categorical_textual_command).
narrative_ontology:cs_drift_state('dab27366-3e3e-4ed4-abdd-30753c58c4be', contemporary_doctrinal_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('dab27366-3e3e-4ed4-abdd-30753c58c4be', '').
narrative_ontology:cs_kernel_id(first_amendment_speech_protection__absolutist_reading, first_amendment_speech_protection).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(first_amendment_speech_protection__absolutist_reading, majority_speakers).
narrative_ontology:constraint_beneficiary(first_amendment_speech_protection__absolutist_reading, commercial_publishers_and_platforms).
narrative_ontology:constraint_victim(first_amendment_speech_protection__absolutist_reading, targeted_minority_communities).
narrative_ontology:constraint_victim(first_amendment_speech_protection__absolutist_reading, harassment_claimants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret and apply the clause in every case that reaches them, drawing the boundary of what counts as protected speech and administering the exception list. They are bound by the text they administer and by their own prior decisions, and they must reconcile an apparently categorical command with the practical need to decide concrete disputes. Their rulings determine which harms can be heard at all and which speech must be tolerated.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__absolutist_reading, appellate_courts, agenda_setter,
    institutional, generational, constrained, national).

% Their views are the ones most likely to be expressed, funded, and heard. The clause shields them from the content-based restriction they would otherwise face from opposing factions, and they bear almost none of the costs generated by hostile speech. They can move between venues (broadcast, print, platforms, public space) wherever protection is strongest.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__absolutist_reading, majority_speakers, beneficiary,
    powerful, biographical, mobile, national).

% Distribute and monetize protected expression at scale. The clause limits the liability and regulatory exposure that would otherwise attach to what they carry, and they can shift incorporation, hosting, and distribution across jurisdictions to exploit differences in protection. They are not the government and are not directly bound by the clause, yet they inherit its protection.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__absolutist_reading, commercial_publishers_and_platforms, beneficiary,
    institutional, generational, arbitrage, global).

% Live inside a public sphere in which hostility toward them is legally protected. They cannot exit the environment where the speech circulates; withdrawing from public life is the only reliable avoidance, and it costs them the participation the clause is said to guarantee. Their harms are not cognizable as a ground for restriction, so the cost of the protection is absorbed by them rather than by the speakers who generate it.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__absolutist_reading, targeted_minority_communities, payer,
    powerless, generational, constrained, national).

% Bring civil claims for threats, stalking, and sustained abuse and find those claims limited by the same clause that protects their abusers' expression. They bear the immediate cost of the speech and stand outside the constitutional conversation: their harm is the thing the doctrine declines to count. They can neither leave the situation nor get the state to weigh it.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__absolutist_reading, harassment_claimants, payer,
    powerless, immediate, trapped, local).
narrative_ontology:stakeholder_secondary_role(first_amendment_speech_protection__absolutist_reading, harassment_claimants, excluded).

% Study the clause against other democracies' speech regimes, which are more uniformly harm-limited. They neither collect from nor pay into the arrangement; they document that the categorical approach is exceptional among liberal constitutional systems and analyze what the exception protects and what it costs.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__absolutist_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(first_amendment_speech_protection__absolutist_reading, majority_speakers).
narrative_ontology:fixing_cost_class(first_amendment_speech_protection__absolutist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Who decides what may be said? The clause removes content-based restriction from the government's option set, so rival factions cannot use state power to silence each other. It underwrites opposition, a free press, assembly, and the circulation of information needed to check officials, and it settles a problem no speaker can solve alone: nobody's speech is safe unless everyone's is.
% TRANSFER_FUNCTION: It moves the risk of suppression off speakers and onto the people who bear the consequences of speech. The speaker receives an immunity from restriction; the target of the speech absorbs the harm without state remedy; the court transfers the cost of the liberty to whoever is least able to refuse it. Money and attention flow the same way: protected expression is monetizable by publishers and platforms, while the costs concentrate on those without a channel of their own.
% ABSENT_VOICES: Targets of harassment and hate speech would object that the liberty is distributed unequally and that their harm is never counted; they appear as litigants and amici but never as a cognizable constitutional claimant. Communities chilled by private violence, and legislators who would regulate, sit outside the frame the doctrine establishes. Their absence is structural rather than accidental: the reading's coherence depends on not counting the harm.
% DISAPPEARANCE_RATIONALE: If the clause vanished overnight, legislatures would immediately enact content-based restrictions, the press and opposition would lose their shield, and speech would reallocate toward whoever holds office. Courts, publishers, and platforms that depend on the arrangement would reorganize within weeks. Targets of hostile speech would arguably gain at once, which is exactly the disputed point: the rearrangement is real for everyone, and its direction is what the kernel's readings contest.
% FOUNDING_PROBLEM: Before the clause, seditious libel prosecutions and press licensing let whoever held office define what could be said, and criticism of government was itself a crime. The founding problem was to deny the state the power to declare its critics criminal.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians attest the seditious-libel origin from outside the benefiting parties, and the courts' own opinions attest the continuing problem of official criticism. Civil rights litigants and critical race scholars also attest from outside, but contend the problem has been solved for the powerful while an unequal burden remains for everyone else. No source outside the benefiting parties attests that the arrangement still solves the founding problem uniformly.
narrative_ontology:disappearance_verdict(first_amendment_speech_protection__absolutist_reading, world_rearranges).
narrative_ontology:founding_problem_status(first_amendment_speech_protection__absolutist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(first_amendment_speech_protection__absolutist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(first_amendment_speech_protection__absolutist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(first_amendment_speech_protection__absolutist_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(first_amendment_speech_protection__absolutist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(first_amendment_speech_protection__absolutist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(first_amendment_speech_protection__absolutist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is tangled_rope: the clause performs a genuine coordination function (it settles who may silence whom, and it underwrites opposition, press, and assembly) while distributing the cost of that coordination asymmetrically: the speaker receives the immunity, the target absorbs the harm without remedy, and the courts actively enforce the line that keeps the harm out of the ledger. Extractiveness 0.58 is a middle value because both facts are real. Suppression 0.35 is moderate: the constraint's coercive force runs mostly against would-be regulators and claimants rather than against speakers. Theater 0.40 reflects the persistent gap between categorical rhetoric and operative categories. Accessibility collapse 0.45 and resistance 0.45 reflect that alternatives to the arrangement exist (other democracies' regimes, civil remedies, counterspeech) and are actively pressed by the harmed. An absolutist adherent would author lower extractiveness and higher suppression against the state; a harm-side author would invert them. The omega on harm externalization records that this reading-indexed value is not an error. The temporal series run on one shared grid so every tracked metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda setter's seat the clause is a rule of restraint the courts impose on themselves: the categories are the price of making the limit judicially manageable. From the beneficiary's seat it is a shield with almost no cost attached. From the payer's seat the same structure guarantees that their abusers may continue: the protection is real, and they pay for it. The engine computes these divergences from role, power, and exit options; the prose does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Majority speakers and commercial publishers are declared beneficiaries: they receive the protection and can move (mobile and arbitrage exits), so directionality sits near the beneficiary end. Targeted minority communities and harassment claimants are declared victims with constrained or trapped exits, so directionality sits near the full-target end. The courts are agenda setters: they administer the rule without collecting from it and are bound by the text they enforce, which puts them nearer the symmetric middle. No overrides are declared because the beneficiary/victim declarations plus exit options already express the asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The genealogy question is whether the mandate has outlived its function. Founding-problem status is contested rather than dead: no party attests that official censorship is gone, but the harmed parties attest that the arrangement's burden has moved rather than lifted. With the disappearance verdict at world_rearranges, the (contested x rearranges) pair does not trigger the capture flag: this is not an arrangement whose justification is dead while its machinery runs on. The analysis guards against two mislabels: calling it pure extraction would ignore the real coordination it performs (opposition and press survive under it), and calling it pure coordination would ignore that the costs concentrate on those with the least power to refuse them. The tangled profile is the record of both.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    harm_externalization_vs_liberty_benefit,
    'Is the harm borne by targeted communities a necessary cost of the liberty the clause secures, or an avoidable distributional consequence of how protection is allocated?',
    'Comparative evidence from harm-limited democracies on chilling effects, harassment prevalence, and counterspeech efficacy, combined with measurement of who actually exercises protected speech.',
    'If the harm is avoidable without losing the coordination function, the extraction is asymmetric rent rather than coordination cost and the tangled profile is confirmed; if the two are inseparable, part of the measured extraction is the price of the liberty itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(harm_externalization_vs_liberty_benefit, empirical, 'Whether the externalized harm is intrinsic to categorical protection or a distributional choice.').

omega_variable(
    closed_exception_list_coherence,
    'Can the narrow historical exclusions remain a closed list, or does any coherent doctrine of exceptions expand by analogy to new harms?',
    'Analysis of doctrinal history: whether the recognized categories (incitement, threats, fighting words, obscenity, fraud) have expanded or contracted over the interval, and whether the reasoning admitting them is principled or ad hoc.',
    'If the list cannot stay closed, the absolutist reading collapses into the balancing reading it claims to separate from, and the categorical claim is overstated; if it can, the reading is a stable framework with a bounded exception set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(closed_exception_list_coherence, conceptual, 'Whether a closed exception list is doctrinally stable.').

omega_variable(
    kernel_reading_location_first_amendment,
    'This constraint is one reading of kernel first_amendment_speech_protection: where exactly do the sibling readings differ structurally?',
    'Side-by-side comparison of the three stories'' victim sets, directionality declarations, and cs_structure axioms: the absolutist reading locates the disagreement at the closure of the exception list, the harm-limited reading at the cognizability of harm, the balancing reading at the method of decision.',
    'If the disagreement is only at the exception list''s closure, the readings share a kernel and differ in the scope of protection; if it is at the cognizability of harm, they differ in the victim set itself and are structurally distinct constraints with different referents.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_first_amendment, conceptual, 'Locates the kernel contest for the first_amendment_speech_protection family.').

omega_variable(
    speaker_benefit_heterogeneity,
    'Does the protection benefit speakers uniformly, or does it accrue disproportionately to already-powerful speakers and to the platforms that distribute expression?',
    'Empirical analysis of who litigates successfully under the clause, who can afford to speak at scale, and how liability shields distribute across publishing industries versus individual speakers.',
    'Strong heterogeneity would establish that the beneficiary set is concentrated rather than universal, moving the constraint toward the extraction end despite its coordination function; uniformity would support a coordination-only reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(speaker_benefit_heterogeneity, empirical, 'Whether the protected class of speakers is homogeneous.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(first_amendment_speech_protection__absolutist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(firs_tr_t0, first_amendment_speech_protection__absolutist_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(firs_tr_t6, first_amendment_speech_protection__absolutist_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(firs_tr_t12, first_amendment_speech_protection__absolutist_reading, theater_ratio, 12, 0.27).
narrative_ontology:measurement(firs_tr_t18, first_amendment_speech_protection__absolutist_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement(firs_tr_t24, first_amendment_speech_protection__absolutist_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(firs_tr_t30, first_amendment_speech_protection__absolutist_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(firs_be_t0, first_amendment_speech_protection__absolutist_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(firs_be_t6, first_amendment_speech_protection__absolutist_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(firs_be_t12, first_amendment_speech_protection__absolutist_reading, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(firs_be_t18, first_amendment_speech_protection__absolutist_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(firs_be_t24, first_amendment_speech_protection__absolutist_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(firs_be_t30, first_amendment_speech_protection__absolutist_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(firs_su_t0, first_amendment_speech_protection__absolutist_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(firs_su_t6, first_amendment_speech_protection__absolutist_reading, suppression_requirement, 6, 0.22).
narrative_ontology:measurement(firs_su_t12, first_amendment_speech_protection__absolutist_reading, suppression_requirement, 12, 0.25).
narrative_ontology:measurement(firs_su_t18, first_amendment_speech_protection__absolutist_reading, suppression_requirement, 18, 0.28).
narrative_ontology:measurement(firs_su_t24, first_amendment_speech_protection__absolutist_reading, suppression_requirement, 24, 0.32).
narrative_ontology:measurement(firs_su_t30, first_amendment_speech_protection__absolutist_reading, suppression_requirement, 30, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(first_amendment_speech_protection__absolutist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(first_amendment_speech_protection__absolutist_reading, first_amendment_speech_protection__harm_limited_reading).
narrative_ontology:affects_constraint(first_amendment_speech_protection__absolutist_reading, first_amendment_speech_protection__categorical_balancing_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the first_amendment_speech_protection kernel family: absolutist (categorical protection with a closed exception list), categorical_balancing (weighing speech value against harm), and harm_limited (protection yields to demonstrable harm). The three share one kernel text but differ in victim set, beneficiary structure, and epsilon; each is authored as its own invariant constraint, not as one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
