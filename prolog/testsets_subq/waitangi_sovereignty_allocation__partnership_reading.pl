% ============================================================================
% CONSTRAINT STORY: waitangi_sovereignty_allocation__partnership_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_waitangi_sovereignty_allocation__partnership_reading, []).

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
 *   constraint_id: waitangi_sovereignty_allocation__partnership_reading
 *   human_readable: Treaty of Waitangi Crown-Maori Partnership Principle (good-faith consultation and active protection)
 *   domain: constitutional_law/indigenous_rights
 *
 * SUMMARY:
 *   The partnership reading holds that the Treaty of Waitangi / Te Tiriti o
 *   Waitangi established an ongoing relationship between the Crown and Maori
 *   obliging the Crown to act reasonably and in good faith and to actively
 *   protect Maori interests, notwithstanding the divergence between the
 *   English and Maori texts. The constraint is the operational arrangement
 *   that carries this reading: Treaty clauses in statutes, the principles
 *   doctrine applied by the courts, Waitangi Tribunal inquiries, consultation
 *   requirements, and the settlement process. It coordinates two founding
 *   polities inside one state and distributes the benefits and costs of that
 *   coordination unevenly: the Crown retains ultimate authority, settled iwi
 *   hold settlement assets and statutory roles, and claimant hapu, urban
 *   Maori and rangatiratanga advocates carry process, extinguishment and
 *   legitimation costs. The authored claim (tangled rope) and the authored
 *   metrics describe that mixed structure independently: the engine computes
 *   per-seat types from the structural data.
 *
 * KEY AGENTS:
 *   - crown_executive: Primary beneficiary and agenda setter (institutional/mobile) - administers the partnership and retains ultimate authority
 *   - parliament: Agenda setter holding sovereignty (institutional/mobile) - can legislate against Treaty principles
 *   - maori_claimant_hapu: Primary target (organized/constrained) - bears process and extinguishment costs
 *   - settlement_iwi_entities: Beneficiary (organized/constrained) - collects settlement assets and statutory roles
 *   - urban_maori: Target (powerless/trapped) - bound by settlements without receiving them
 *   - rangatiratanga_advocates: Target and excluded voice (organized/identity_locked) - contests the sovereignty premise
 *   - waitangi_tribunal: Analytical observer (institutional/analytical) - inquires and reports without binding authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(waitangi_sovereignty_allocation__partnership_reading, 0.58).
domain_priors:suppression_score(waitangi_sovereignty_allocation__partnership_reading, 0.46).
domain_priors:theater_ratio(waitangi_sovereignty_allocation__partnership_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__partnership_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 0.46).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__partnership_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__partnership_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(waitangi_sovereignty_allocation__partnership_reading, tangled_rope).
narrative_ontology:human_readable(waitangi_sovereignty_allocation__partnership_reading, "Treaty of Waitangi Crown-Maori Partnership Principle (good-faith consultation and active protection)").
narrative_ontology:topic_domain(waitangi_sovereignty_allocation__partnership_reading, "constitutional_law/indigenous_rights").

domain_priors:requires_active_enforcement(waitangi_sovereignty_allocation__partnership_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(waitangi_sovereignty_allocation__partnership_reading, '8b5851a0-7919-4bf2-a874-f360afe6c0af').
narrative_ontology:cs_kernel_codification('8b5851a0-7919-4bf2-a874-f360afe6c0af', fixed_text).
narrative_ontology:cs_authority_grounding('8b5851a0-7919-4bf2-a874-f360afe6c0af', lineage).
narrative_ontology:cs_interpretation_layer_present('8b5851a0-7919-4bf2-a874-f360afe6c0af').
narrative_ontology:cs_reading_relation('8b5851a0-7919-4bf2-a874-f360afe6c0af', waitangi_sovereignty_allocation__crown_sovereignty_reading, coexists_with).
narrative_ontology:cs_reading_relation('8b5851a0-7919-4bf2-a874-f360afe6c0af', waitangi_sovereignty_allocation__rangatiratanga_reading, influences).
narrative_ontology:cs_axiom('8b5851a0-7919-4bf2-a874-f360afe6c0af', foundational, treaty_partnership_imposes_good_faith_and_active_protection).
narrative_ontology:cs_axiom_status(treaty_partnership_imposes_good_faith_and_active_protection, holdable).
narrative_ontology:cs_axiom_grounding('8b5851a0-7919-4bf2-a874-f360afe6c0af', treaty_partnership_imposes_good_faith_and_active_protection, deontological).
narrative_ontology:cs_axiom('8b5851a0-7919-4bf2-a874-f360afe6c0af', foundational, partnership_constrains_without_displacing_parliamentary_sovereignty).
narrative_ontology:cs_axiom_status(partnership_constrains_without_displacing_parliamentary_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('8b5851a0-7919-4bf2-a874-f360afe6c0af', partnership_constrains_without_displacing_parliamentary_sovereignty, conventional).
narrative_ontology:cs_reference_frame('8b5851a0-7919-4bf2-a874-f360afe6c0af', partnership_within_parliamentary_sovereignty).
narrative_ontology:cs_drift_state('8b5851a0-7919-4bf2-a874-f360afe6c0af', contemporary_treaty_settlement_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('8b5851a0-7919-4bf2-a874-f360afe6c0af', '').
narrative_ontology:cs_kernel_id(waitangi_sovereignty_allocation__partnership_reading, waitangi_sovereignty_allocation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__partnership_reading, crown_executive).
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__partnership_reading, settlement_iwi_entities).
narrative_ontology:constraint_victim(waitangi_sovereignty_allocation__partnership_reading, maori_claimant_hapu).
narrative_ontology:constraint_victim(waitangi_sovereignty_allocation__partnership_reading, urban_maori).
narrative_ontology:constraint_victim(waitangi_sovereignty_allocation__partnership_reading, rangatiratanga_advocates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the Treaty relationship: sets consultation requirements, negotiates and signs settlements, decides which statutory Treaty clauses are included or removed, and funds the Waitangi Tribunal. It retains ultimate legal authority while drawing legitimacy from Maori consent to the partnership. Its exit is cheap: it can redefine the terms of the relationship by policy or legislation without leaving it.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__partnership_reading, crown_executive, agenda_setter,
    institutional, generational, mobile, national).

% Holds the ultimate rule-making authority that Treaty principles can constrain politically but not legally. It incorporates Treaty clauses into statutes, receives Tribunal reports, and has legislated against Maori interests when the electoral cost seemed bearable. It can exit the constraint unilaterally, which is why the partnership limits discretion rather than sovereignty.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__partnership_reading, parliament, agenda_setter,
    institutional, generational, mobile, national).

% Bring claims before the Tribunal and courts, carry years of evidentiary and process burden, and negotiate settlements that extinguish historical claims for assets and apology. They gain consultation rights and redress but not authority over the underlying constitutional question. Leaving the framework forfeits the only legal channel for redress.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__partnership_reading, maori_claimant_hapu, payer,
    organized, generational, constrained, national).

% Post-settlement governance bodies holding settlement assets and statutory co-management roles. They collect from the arrangement and are bound by its deeds: settled claims cannot be reopened and their authority is defined in Crown legislation. Their standing depends on the partnership framework continuing.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__partnership_reading, settlement_iwi_entities, beneficiary,
    organized, generational, constrained, regional).

% Maori without a tribal settlement base, or living away from it. They are bound by settlements they do not receive and had to litigate for inclusion in fisheries allocation. The benefits of the framework are distributed by tribal affiliation, which leaves them carrying costs without the corresponding assets. Exit is not available to them.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__partnership_reading, urban_maori, payer,
    powerless, biographical, trapped, local).

% Hold that the Treaty retained Maori authority and that partnership under Crown sovereignty concedes the question. They bear the cost of a framework that uses their vocabulary while denying their conclusion, and their position is not a negotiable option in the settlement process. Exit into the framework means accepting the premise they reject.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__partnership_reading, rangatiratanga_advocates, payer,
    organized, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(waitangi_sovereignty_allocation__partnership_reading, rangatiratanga_advocates, excluded).

% A Crown institution with inquiry powers whose reports can find Treaty breach but whose recommendations are not binding. It documents the record, shapes principles doctrine, and depends on Crown funding and goodwill. It neither collects settlement assets nor bears claimant costs.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__partnership_reading, waitangi_tribunal, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(waitangi_sovereignty_allocation__partnership_reading, crown_executive).
narrative_ontology:fixing_cost_class(waitangi_sovereignty_allocation__partnership_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared constitutional framework in which two founding polities can negotiate, litigate, and settle claims without rupturing the state: it coordinates expectations about consultation, redress, and the limits of Crown discretion, and gives both parties a common doctrinal language for disputes that would otherwise be zero-sum.
% TRANSFER_FUNCTION: Moves political legitimacy and practical quiescence from Maori to the Crown while moving settlement assets, statutory roles, and consultation rights from the Crown to claimant groups and settled iwi; it also shifts the evidentiary and process burden onto claimants and converts historical grievances into extinguishable claims.
% ABSENT_VOICES: Rangatiratanga advocates who dispute the Crown's underlying authority and urban Maori without tribal settlement bases are structurally outside the negotiating table, and the question of ultimate constitutional authority is ruled out of the settlement process by design. Future generations of Maori, who inherit the extinguishment, are also absent.
% DISAPPEARANCE_RATIONALE: If the partnership principle and its machinery vanished overnight, statutory Treaty clauses, co-management arrangements, settlement deeds, and the consultation apparatus built on them would lose their basis. Maori claimants would lose the only legal channel for redress, while the Crown would lose the legitimacy the partnership supplies. The Crown would still govern, but the constitutional order would be forced to confront the sovereignty question directly.
% FOUNDING_PROBLEM: In 1840 the British Crown sought a treaty securing settlement and cession while Maori sought protection and the retention of authority. Two texts with divergent meanings left what was ceded unresolved, and the post-1975 legal order needed a doctrine that could make the relationship governable without reopening the sovereignty question.
% FOUNDING_PROBLEM_CORROBORATION: The Crown attests that the founding problem is being resolved through settlements and partnership. From outside the benefiting set, the Waitangi Tribunal's Te Paparahi o Te Raki report and rangatiratanga advocates attest that the authority question remains live, and the courts have declared partnership duties without resolving it. No party outside the benefiting set attests that the founding problem is settled.
narrative_ontology:disappearance_verdict(waitangi_sovereignty_allocation__partnership_reading, world_rearranges).
narrative_ontology:founding_problem_status(waitangi_sovereignty_allocation__partnership_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(waitangi_sovereignty_allocation__partnership_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(waitangi_sovereignty_allocation__partnership_reading, 'none', 1).
narrative_ontology:epsilon_provenance(waitangi_sovereignty_allocation__partnership_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(waitangi_sovereignty_allocation__partnership_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(waitangi_sovereignty_allocation__partnership_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(waitangi_sovereignty_allocation__partnership_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is substantial rather than maximal: the arrangement delivers real redress and consultation rights, and it also converts historical grievances into extinguishable claims while leaving ultimate authority with the Crown. Suppression (0.46) is moderate: there is no routine physical coercion, but the legal order offers no exit from Crown sovereignty and the settlement process is the only channel for redress. Theater ratio (0.40) is moderate and rising: consultation and settlement rituals produce genuine outcomes in some cases and legitimate predetermined ones in others, and the apparatus has professionalized over the interval. Accessibility collapse (0.50): the rangatiratanga alternative remains visible but is not reachable through the legal system. Resistance (0.55): litigation, protest and constitutional opposition coexist with substantial Maori participation in the framework. The temporal series share one eight-point grid (0, 6, 12, 18, 22, 28, 34, 40) so every tracked metric is authored at every examined point. Extractiveness dips through the settlement expansion of the 1990s and rises again as the framework consolidated; suppression peaks at point 18 (the 2004 Foreshore and Seabed legislation), falls after its repeal, and rises again with the recent retrenchment. The suppression series is authored because the enforcement-capacity record is exactly what the interval tracks.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown seat the arrangement is genuine coordination maintained at cost; from claimant seats the same structure is enforced settlement under authority they do not consent to; from settled iwi seats it is hard-won and real benefit; from rangatiratanga seats it is the absorption of their vocabulary into a framework that denies their conclusion. The engine computes these divergences from the declared structure, not from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: the Crown converts Maori consent into legitimacy and retains authority, and settled iwi collect assets and statutory roles without running the arrangement. Victims sit near the target end: claimant hapu carry evidentiary and extinguishment costs, urban Maori are bound by settlements whose benefits they do not receive, and rangatiratanga advocates bear the cost of a framework that uses their vocabulary while denying their conclusion. Exit modulation differentiates the targets: claimant hapu are constrained (settle, litigate, or decline), urban Maori are trapped (benefits allocate by tribal affiliation they lack), and rangatiratanga advocates are identity-locked (exit would require abandoning the commitment that constitutes their position). The Waitangi Tribunal is an analytical seat: institutional power, no collection and no payment.
 *
 * MANDATROPHY ANALYSIS:
 *   The partnership mandate was created to make the Crown-Maori relationship governable once the Treaty's non-enforceability became untenable (the 1987 State-Owned Enterprises litigation). Its mandate is contested: the Crown and settled iwi treat it as live and resolving grievances through settlements, while rangatiratanga advocates and many claimants treat it as atrophied into a legitimacy mechanism that cannot address the authority question. Classifying the arrangement as a tangled rope keeps the coordination function visible (some Maori parties genuinely rely on consultation and settlements) and keeps the extraction visible (the Crown is not merely a coercive taker: it constrains itself and transfers real assets). The resolution is not settled here; the measurement exists so the temporal record can decide whether theater overtakes function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings located, and what structural change would a sibling reading produce?',
    'Compare the readings against the same standing arrangement: the crown sovereignty reading treats authority as exhaustively ceded, the rangatiratanga reading treats it as retained by Maori, and this reading treats it as held by the Crown in form but constrained by Treaty duties. Cross-reading comparison of beneficiary/victim declarations and exit options would show which reading the structural data supports.',
    'If the rangatiratanga reading is structurally correct, directionality inverts for the Crown (beneficiary becomes target) and the partnership appears as an extraction mechanism rather than a coordination one. If the crown sovereignty reading is correct, the partnership duties are non-binding gloss and extraction is lower for claimant seats.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement and the structural delta between readings.').

omega_variable(
    consultation_versus_consent,
    'Does the good-faith consultation duty function as a genuine constraint on Crown decisions, or as a procedural veneer that legitimates decisions already made?',
    'Track decision outcomes before and after consultation in cases where claimant participation was in good faith, and count decisions that changed as a result.',
    'If consultation rarely changes outcomes, the theater ratio should be read higher and the coordination function thinner; if it regularly does, the partnership is a genuine coordination component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consultation_versus_consent, empirical, 'Whether consultation constrains Crown decisions or legitimates them.').

omega_variable(
    settlement_finality_and_authority,
    'Do full-and-final settlements resolve the founding problem or convert an authority dispute into an extinguished property claim?',
    'Examine whether post-settlement governance arrangements transfer authority or delegate Crown authority, and whether settled iwi reopen constitutional claims after settlement.',
    'If settlements entrench Crown sovereignty, extractiveness is higher and the founding problem remains live despite its claimed resolution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlement_finality_and_authority, conceptual, 'Whether settlement extinguishes the authority question or only its property form.').

omega_variable(
    partnership_justiciability,
    'Can the partnership duties be enforced against statute, or only against executive action where a statute incorporates them?',
    'Survey case law on Treaty clause incorporation and judicial review of Crown decisions; identify whether any court has held a statute inconsistent with partnership duties.',
    'If the duties are non-justiciable against statute, suppression and extraction should be read higher for claimant seats: the partnership constrains discretion, not sovereignty.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(partnership_justiciability, empirical, 'Justiciability of partnership duties against statute.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(waitangi_sovereignty_allocation__partnership_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wait_tr_t0, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(wait_tr_t6, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(wait_tr_t12, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(wait_tr_t18, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 18, 0.32).
narrative_ontology:measurement(wait_tr_t22, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 22, 0.34).
narrative_ontology:measurement(wait_tr_t28, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 28, 0.36).
narrative_ontology:measurement(wait_tr_t34, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 34, 0.38).
narrative_ontology:measurement(wait_tr_t40, waitangi_sovereignty_allocation__partnership_reading, theater_ratio, 40, 0.4).

% Extraction over time
narrative_ontology:measurement(wait_be_t0, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(wait_be_t6, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(wait_be_t12, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 12, 0.43).
narrative_ontology:measurement(wait_be_t18, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(wait_be_t22, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 22, 0.49).
narrative_ontology:measurement(wait_be_t28, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 28, 0.52).
narrative_ontology:measurement(wait_be_t34, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 34, 0.55).
narrative_ontology:measurement(wait_be_t40, waitangi_sovereignty_allocation__partnership_reading, base_extractiveness, 40, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(wait_su_t0, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(wait_su_t6, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 6, 0.33).
narrative_ontology:measurement(wait_su_t12, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 12, 0.35).
narrative_ontology:measurement(wait_su_t18, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 18, 0.46).
narrative_ontology:measurement(wait_su_t22, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 22, 0.4).
narrative_ontology:measurement(wait_su_t28, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 28, 0.41).
narrative_ontology:measurement(wait_su_t34, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 34, 0.44).
narrative_ontology:measurement(wait_su_t40, waitangi_sovereignty_allocation__partnership_reading, suppression_requirement, 40, 0.46).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(waitangi_sovereignty_allocation__partnership_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(waitangi_sovereignty_allocation__partnership_reading, waitangi_sovereignty_allocation__crown_sovereignty_reading).
narrative_ontology:affects_constraint(waitangi_sovereignty_allocation__partnership_reading, waitangi_sovereignty_allocation__rangatiratanga_reading).

% DUAL FORMULATION NOTE:
% One member of the waitangi_sovereignty_allocation constraint family: three readings of one kernel, each instantiating a distinct constraint with its own extractiveness and beneficiary/victim structure. Reading-level relations are recorded in cs_structure.reading_relations under reading IDs; constraint-level links are recorded here under constraint IDs. The family is linked for contamination-propagation analysis; reading comparisons live in each story's kernel_context and omegas.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
