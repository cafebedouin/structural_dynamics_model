% ============================================================================
% CONSTRAINT STORY: common_law_precedent_corpus__strict_stare_decisis
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_common_law_precedent_corpus__strict_stare_decisis, []).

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
 *   constraint_id: common_law_precedent_corpus__strict_stare_decisis
 *   human_readable: Strict Stare Decisis: Backward-Binding Precedent Corpus
 *   domain: legal/jurisprudential
 *
 * SUMMARY:
 *   Strict stare decisis treats the common-law precedent corpus as a backward
 *   constraint: a court is bound by prior holdings, and departure requires
 *   extraordinary justification. The corpus is administered by appellate
 *   courts, applied by lower courts, and encountered as a closed door by
 *   claimants whose claims an earlier decision already forecloses. Settled
 *   entitlement holders, repeat players, and the legal profession collect the
 *   stability it produces; one-shot claimants and criminal defendants bear
 *   its costs. The authored metrics describe the standing arrangement:
 *   substantial extraction concentrated on those least able to pay, active
 *   legal enforcement of the departure threshold, and a moderate but rising
 *   theatrical component in the justification ritual. Claim and metrics are
 *   authored independently; the engine computes the seat-level
 *   classifications.
 *
 * KEY AGENTS:
 *   - apex_appellate_court: sets and applies the departure threshold; the only seat with practical arbitrage across holdings (institutional/arbitrage)
 *   - lower_courts: must apply binding precedent and bear reversal risk; constrained exit (institutional/constrained)
 *   - settled_entitlement_holders: protected by the corpus; collect stability without litigating (powerful/mobile)
 *   - repeat_institutional_litigants: plan and settle around settled rules; absorb rigidity as a price (powerful/mobile)
 *   - legal_profession: gatekeepers whose working capital is the corpus itself (organized/mobile)
 *   - individual_claimants_under_adverse_precedent: claims foreclosed before argument; largest cost, least capacity (powerless/trapped)
 *   - criminal_defendants: liberty governed by entrenched holdings at an immediate horizon (powerless/trapped)
 *   - future_generations: inherit the corpus with no seat in its making (powerless/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(common_law_precedent_corpus__strict_stare_decisis, 0.56).
domain_priors:suppression_score(common_law_precedent_corpus__strict_stare_decisis, 0.62).
domain_priors:theater_ratio(common_law_precedent_corpus__strict_stare_decisis, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(common_law_precedent_corpus__strict_stare_decisis, extractiveness, 0.56).
narrative_ontology:constraint_metric(common_law_precedent_corpus__strict_stare_decisis, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(common_law_precedent_corpus__strict_stare_decisis, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(common_law_precedent_corpus__strict_stare_decisis, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(common_law_precedent_corpus__strict_stare_decisis, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(common_law_precedent_corpus__strict_stare_decisis, tangled_rope).
narrative_ontology:human_readable(common_law_precedent_corpus__strict_stare_decisis, "Strict Stare Decisis: Backward-Binding Precedent Corpus").
narrative_ontology:topic_domain(common_law_precedent_corpus__strict_stare_decisis, "legal/jurisprudential").

domain_priors:requires_active_enforcement(common_law_precedent_corpus__strict_stare_decisis).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(common_law_precedent_corpus__strict_stare_decisis, '833643a8-13bd-473e-812d-529065120816').
narrative_ontology:cs_kernel_codification('833643a8-13bd-473e-812d-529065120816', fixed_text).
narrative_ontology:cs_authority_grounding('833643a8-13bd-473e-812d-529065120816', lineage).
narrative_ontology:cs_interpretation_layer_present('833643a8-13bd-473e-812d-529065120816').
narrative_ontology:cs_reading_relation('833643a8-13bd-473e-812d-529065120816', common_law_precedent_corpus__evolutionary_framework, coexists_with).
narrative_ontology:cs_reading_relation('833643a8-13bd-473e-812d-529065120816', common_law_precedent_corpus__pluralist_balancing, influences).
narrative_ontology:cs_axiom('833643a8-13bd-473e-812d-529065120816', foundational, settled_holdings_bind_regardless_of_merit).
narrative_ontology:cs_axiom_status(settled_holdings_bind_regardless_of_merit, holdable).
narrative_ontology:cs_axiom_grounding('833643a8-13bd-473e-812d-529065120816', settled_holdings_bind_regardless_of_merit, conventional).
narrative_ontology:cs_axiom('833643a8-13bd-473e-812d-529065120816', foundational, departure_requires_extraordinary_justification).
narrative_ontology:cs_axiom_status(departure_requires_extraordinary_justification, holdable).
narrative_ontology:cs_axiom_grounding('833643a8-13bd-473e-812d-529065120816', departure_requires_extraordinary_justification, instrumental).
narrative_ontology:cs_reference_frame('833643a8-13bd-473e-812d-529065120816', binding_chain_of_holdings).
narrative_ontology:cs_drift_state('833643a8-13bd-473e-812d-529065120816', contemporary_apex_court_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('833643a8-13bd-473e-812d-529065120816', '').
narrative_ontology:cs_kernel_id(common_law_precedent_corpus__strict_stare_decisis, common_law_precedent_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__strict_stare_decisis, settled_entitlement_holders).
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__strict_stare_decisis, repeat_institutional_litigants).
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__strict_stare_decisis, legal_profession).
narrative_ontology:constraint_victim(common_law_precedent_corpus__strict_stare_decisis, individual_claimants_under_adverse_precedent).
narrative_ontology:constraint_victim(common_law_precedent_corpus__strict_stare_decisis, criminal_defendants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(common_law_precedent_corpus__strict_stare_decisis, lower_courts).
narrative_ontology:constraint_vindicates(common_law_precedent_corpus__strict_stare_decisis, finality_of_judgments).
narrative_ontology:constraint_vindicates(common_law_precedent_corpus__strict_stare_decisis, reliance_interest_protection).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives petitions asking it to depart from its own holdings and decides whether the extraordinary-justification standard is met. It administers the corpus: it can overrule, narrow, or distinguish, but every departure is charged against its legitimacy as an interpreter rather than a legislator. Its practical freedom is arbitrage across the corpus's own exceptions, not escape from it.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, apex_appellate_court, agenda_setter,
    institutional, generational, arbitrage, national).

% Apply holdings to new facts and must dismiss claims that conflict with binding precedent even where the judge finds the precedent wrong. They bear the discipline of the corpus directly: reversal risk on appeal, workload from distinction-hunting, and the professional obligation to write opinions that appear faithful. Their room to move is only what the precedent itself leaves open.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, lower_courts, agenda_setter,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(common_law_precedent_corpus__strict_stare_decisis, lower_courts, payer).

% Hold property, contract, and status rights fixed by earlier decisions. The corpus stabilizes what they hold: the longer their position goes unquestioned, the heavier the justification required to disturb it. They are unharmed by the constraint and collect the security it produces; they rarely need to litigate because the rule already runs in their favor.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, settled_entitlement_holders, beneficiary,
    powerful, generational, mobile, national).

% Insurers, firms, and agencies that litigate continuously and can plan, settle, and select forums around settled rules. Predictability is their direct gain: they price risk and avoid relitigating the same question. They can adapt if a holding shifts, which is why rigidity costs them far less than it costs a one-shot claimant.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, repeat_institutional_litigants, beneficiary,
    powerful, biographical, mobile, national).

% Counsels, argues, and gatekeeps entry into the corpus. The accumulated holdings are its working capital: clients need expertise in its distinctions, and predictability sustains demand for advice. Its members collect from the arrangement without personally bearing its binding force, and they can advise clients to navigate rather than challenge.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, legal_profession, beneficiary,
    organized, biographical, mobile, national).

% Bring claims that an earlier decision already forecloses. They are told, usually at the pleading stage, that the law has answered; their chance to argue the answer is wrong is reserved to a court that rarely grants review. They carry the cost of the backward constraint with the least capacity to pay it, and they cannot leave the legal order or change it.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, individual_claimants_under_adverse_precedent, payer,
    powerless, biographical, trapped, national).

% Face constitutional and statutory rules fixed by decades of prior decisions, at the immediate horizon of a prosecution. The corpus governs their liberty directly, and departure from precedent is the exception rather than a defense strategy. The binding force is designed to be independent of their argument.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, criminal_defendants, payer,
    powerless, immediate, trapped, national).

% Will inherit the corpus as a whole. They have no seat in any proceeding that fixes the rules they will live under, and their normative options are shaped by holdings they never contested. Their absence is structural, not accidental.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__strict_stare_decisis, future_generations, excluded,
    powerless, civilizational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(common_law_precedent_corpus__strict_stare_decisis, diffuse).
narrative_ontology:fixing_cost_class(common_law_precedent_corpus__strict_stare_decisis, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a stable, shared rule-source so that like cases are decided alike without relitigating first principles. It coordinates the expectations of parties who plan around settled law, gives lower courts a decision procedure that does not require re-deriving the answer, and carries already-resolved questions forward.
% TRANSFER_FUNCTION: Moves justificatory burden and decisional authority backward in time: present claimants transfer their chance to contest a rule to the adjudications that settled it, while the resulting stability flows to holders of settled entitlements, repeat players, and the legal profession. The costs concentrate on claimants whose claims the corpus forecloses.
% ABSENT_VOICES: Claimants whose claims are extinguished before argument, non-parties who will be bound by holdings they never contested, and future generations who inherit the corpus without a seat. Losing dissenters of earlier eras are also absent, surviving only as dicta. They are kept out by the same departure threshold that the arrangement defends as stability.
% DISAPPEARANCE_RATIONALE: If the backward constraint vanished overnight, every dispute would reopen its governing rule. Dockets would inflate, settlement would fall, and the allocation of rights would shift to whichever adjudicator hears the case first. Some coordination would re-emerge in other forms, but the current distribution of entitlements and the authority of courts would reorganize substantially.
% FOUNDING_PROBLEM: Adjudication without repetition: the risk that like cases would be decided differently by different judges, that resolved disputes would be perpetually reopened, and that no party could rely on the law's answer long enough to plan.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and comparative-law scholars outside the benefiting parties attest that inconsistent adjudication was a real problem and that stare decisis addressed it. Critics outside the judiciary also attest that the arrangement now protects settled outcomes as much as consistency, and that the strict departure threshold outlives the problem it was built for. The judiciary attests the problem remains live; no independent source corroborates that the strict threshold, rather than a weaker one, is what still solves it.
narrative_ontology:disappearance_verdict(common_law_precedent_corpus__strict_stare_decisis, world_rearranges).
narrative_ontology:founding_problem_status(common_law_precedent_corpus__strict_stare_decisis, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(common_law_precedent_corpus__strict_stare_decisis, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(common_law_precedent_corpus__strict_stare_decisis, 'none', 1).
narrative_ontology:epsilon_provenance(common_law_precedent_corpus__strict_stare_decisis, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(common_law_precedent_corpus__strict_stare_decisis_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(common_law_precedent_corpus__strict_stare_decisis, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(common_law_precedent_corpus__strict_stare_decisis_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.56): the constraint imposes old answers on present parties and places the cost of correction on those least able to pursue it, yet it also delivers real predictability. Suppression is higher (0.62) because the constraint persists through active legal enforcement, not consent: claims are dismissed, review is denied, and lower courts must obey. Theater is moderate (0.38) and rising: the justification ritual is real but increasingly selective. Accessibility collapse (0.60) reflects that argument against a holding survives mainly at the apex, while resistance (0.48) reflects persistent dissents, overruling petitions, legislative overrides, and scholarly critique. Temporal series for extractiveness and theater share one six-point grid across the interval so no metric's end-state value is substituted into earlier rows.
 *
 * PERSPECTIVAL GAP:
 *   From the apex court's seat the constraint is a duty of fidelity it administers and occasionally arbitrages; from a lower court's seat it is a command that overrides the judge's own judgment; from the claimant's seat it is a wall met before argument; from the settled holder's seat it is invisible protection. The same structure produces these different experiences because exit options differ sharply across seats, not because the constraint differs.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared structure should derive low directionality for settled entitlement holders and repeat players: the arrangement subsidizes their positions and they can exit. Individual claimants and criminal defendants should derive near the full-target end: they pay the cost with trapped exit. The apex court is mixed (administers, yet bound, with arbitrage), and lower courts are mixed in the other direction (enforce, yet cannot exit). The legal profession is beneficiary-side without running the arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two misreadings. Treating the corpus as pure coordination would erase the concentrated cost on claimants and the enforcement needed to hold the departure threshold; treating it as pure extraction would erase the genuine coordination that keeps parties planning, settling, and trusting judgments. Tangled rope records both through one structure: coordination for those inside settled positions, extraction from those outside them. Whether the maintenance layer has atrophied into theater is left to the omega on ritual versus function rather than asserted here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading of the common_law_precedent_corpus kernel (the strict_stare_decisis reading). Where is the inter-reading disagreement structurally located: in the weight precedent carries, or in who holds authority to reinterpret the corpus?',
    'Compare the structural commitments each reading generates: a reading that treats the corpus as an adaptive framework relocates authority from accumulated holdings to the contemporary interpreter; a domain-sensitive reading distributes it contextually; the strict reading keeps it in the holdings. The beneficiary and victim sets each reading produces are the observable evidence.',
    'If the disagreement is only about weight, the readings share a structure and differ in a parameter; if it is about the locus of authority, they instantiate structurally distinct constraints with different extraction profiles and different victim sets.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Records that this is the strict_stare_decisis reading of the common-law-precedent kernel and locates the inter-reading disagreement.').

omega_variable(
    bindingness_intrinsic_or_revisable,
    'Is the backward bindingness of precedent an intrinsic feature of adjudication, or a revisable institutional commitment?',
    'Comparative analysis of legal systems with weaker or absent stare decisis and their stability outcomes, plus counterfactual analysis of a court that abandons bindingness.',
    'If intrinsic, the strict reading approaches a natural-law-like constraint and the departure threshold is largely epiphenomenal; if institutional, the threshold is a policy variable and the extraction it imposes on claimants is a design choice the beneficiaries can change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(bindingness_intrinsic_or_revisable, conceptual, 'Whether precedent''s bindingness is intrinsic to adjudication or a revisable institutional commitment.').

omega_variable(
    cost_incidence_of_rigidity,
    'Do the costs of strict bindingness fall primarily on individual claimants, or are they absorbed by courts, the profession, and settled parties?',
    'Docket-level analysis of cases dismissed on precedent grounds, disaggregated by party resources; comparison of overruling rates across party types; measurement of how often the extraordinary-justification standard is invoked and satisfied.',
    'If costs concentrate on powerless claimants, the asymmetric-extraction reading is confirmed; if they are broadly absorbed, the constraint moves toward coordination-dominant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_incidence_of_rigidity, empirical, 'Who actually bears the cost of the departure threshold.').

omega_variable(
    justification_ritual_vs_function,
    'Is the extraordinary-justification standard a functioning constraint or a ritual that rationalizes outcomes chosen on other grounds?',
    'Compare the rate at which apex courts find extraordinary justification when they are disposed to overrule against the rate when they are not; examine distinguishing behavior for evidence of outcome-first reasoning.',
    'High selectivity would indicate the theater ratio is understated and that part of the constraint''s binding force is performative, strengthening a piton-side reading of the maintenance layer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(justification_ritual_vs_function, empirical, 'Whether the departure threshold functions or is ritual.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(common_law_precedent_corpus__strict_stare_decisis, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, common_law_precedent_corpus__strict_stare_decisis, theater_ratio, 0, 0.15).
narrative_ontology:measurement(comm_tr_t20, common_law_precedent_corpus__strict_stare_decisis, theater_ratio, 20, 0.2).
narrative_ontology:measurement(comm_tr_t40, common_law_precedent_corpus__strict_stare_decisis, theater_ratio, 40, 0.25).
narrative_ontology:measurement(comm_tr_t60, common_law_precedent_corpus__strict_stare_decisis, theater_ratio, 60, 0.3).
narrative_ontology:measurement(comm_tr_t80, common_law_precedent_corpus__strict_stare_decisis, theater_ratio, 80, 0.34).
narrative_ontology:measurement(comm_tr_t100, common_law_precedent_corpus__strict_stare_decisis, theater_ratio, 100, 0.38).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, common_law_precedent_corpus__strict_stare_decisis, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(comm_be_t20, common_law_precedent_corpus__strict_stare_decisis, base_extractiveness, 20, 0.43).
narrative_ontology:measurement(comm_be_t40, common_law_precedent_corpus__strict_stare_decisis, base_extractiveness, 40, 0.47).
narrative_ontology:measurement(comm_be_t60, common_law_precedent_corpus__strict_stare_decisis, base_extractiveness, 60, 0.51).
narrative_ontology:measurement(comm_be_t80, common_law_precedent_corpus__strict_stare_decisis, base_extractiveness, 80, 0.54).
narrative_ontology:measurement(comm_be_t100, common_law_precedent_corpus__strict_stare_decisis, base_extractiveness, 100, 0.56).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(common_law_precedent_corpus__strict_stare_decisis, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(common_law_precedent_corpus__strict_stare_decisis, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
