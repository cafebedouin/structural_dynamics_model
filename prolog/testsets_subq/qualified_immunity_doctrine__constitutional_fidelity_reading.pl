% ============================================================================
% CONSTRAINT STORY: qualified_immunity_doctrine__constitutional_fidelity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qualified_immunity_doctrine__constitutional_fidelity_reading, []).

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
 *   constraint_id: qualified_immunity_doctrine__constitutional_fidelity_reading
 *   human_readable: Qualified Immunity as Unauthorized Judicial Immunity (Constitutional Fidelity Reading)
 *   domain: legal/constitutional/civil rights
 *
 * SUMMARY:
 *   Qualified immunity shields government officers from damages liability
 *   unless the violated right was 'clearly established' at a high level of
 *   specificity. This story is the constitutional-fidelity reading: the
 *   damages statute provides that persons acting under color of law shall be
 *   liable, and no constitutional text or enacted statute authorizes the
 *   judiciary to create an officer-specific immunity. On this reading the
 *   doctrine is illegitimate regardless of whether it produces good policy
 *   outcomes; the question is authorization, not efficacy. The reading's
 *   beneficiary is the judiciary itself, whose authority over the definition
 *   of rights and remedies expands each time the immunity is applied.
 *
 * KEY AGENTS:
 *   - article_iii_judiciary: agenda setter and declared beneficiary (institutional power, arbitrage exit)
 *   - rank_and_file_officers: shielded beneficiary with a secondary legitimacy cost (moderate power, constrained exit)
 *   - civil_rights_claimants: target and bearer of the violation (powerless, trapped)
 *   - congress: institutional agenda setter with dormant remedial authority (mobile exit)
 *   - state_legislatures: institutional agenda setters who can create or close alternative remedies (mobile exit)
 *   - constitutional_law_scholars: analytical observer (analytical seat)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qualified_immunity_doctrine__constitutional_fidelity_reading, 0.64).
domain_priors:suppression_score(qualified_immunity_doctrine__constitutional_fidelity_reading, 0.79).
domain_priors:theater_ratio(qualified_immunity_doctrine__constitutional_fidelity_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qualified_immunity_doctrine__constitutional_fidelity_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__constitutional_fidelity_reading, suppression_requirement, 0.79).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__constitutional_fidelity_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qualified_immunity_doctrine__constitutional_fidelity_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__constitutional_fidelity_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qualified_immunity_doctrine__constitutional_fidelity_reading, snare).
narrative_ontology:human_readable(qualified_immunity_doctrine__constitutional_fidelity_reading, "Qualified Immunity as Unauthorized Judicial Immunity (Constitutional Fidelity Reading)").
narrative_ontology:topic_domain(qualified_immunity_doctrine__constitutional_fidelity_reading, "legal/constitutional/civil rights").

domain_priors:requires_active_enforcement(qualified_immunity_doctrine__constitutional_fidelity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qualified_immunity_doctrine__constitutional_fidelity_reading, 'c2b85410-e8f8-442c-a181-e737bd23dcbf').
narrative_ontology:cs_kernel_codification('c2b85410-e8f8-442c-a181-e737bd23dcbf', formalized).
narrative_ontology:cs_authority_grounding('c2b85410-e8f8-442c-a181-e737bd23dcbf', extraction).
narrative_ontology:cs_interpretation_layer_present('c2b85410-e8f8-442c-a181-e737bd23dcbf').
narrative_ontology:cs_reading_relation('c2b85410-e8f8-442c-a181-e737bd23dcbf', qualified_immunity_doctrine__protective_scaffold_reading, influences).
narrative_ontology:cs_reading_relation('c2b85410-e8f8-442c-a181-e737bd23dcbf', qualified_immunity_doctrine__accountability_void_reading, coexists_with).
narrative_ontology:cs_axiom('c2b85410-e8f8-442c-a181-e737bd23dcbf', foundational, officer_immunity_requires_enacted_authorization).
narrative_ontology:cs_axiom_status(officer_immunity_requires_enacted_authorization, holdable).
narrative_ontology:cs_axiom_grounding('c2b85410-e8f8-442c-a181-e737bd23dcbf', officer_immunity_requires_enacted_authorization, conventional).
narrative_ontology:cs_axiom('c2b85410-e8f8-442c-a181-e737bd23dcbf', foundational, policy_efficacy_cannot_legitimize_unauthorized_doctrine).
narrative_ontology:cs_axiom_status(policy_efficacy_cannot_legitimize_unauthorized_doctrine, holdable).
narrative_ontology:cs_axiom_grounding('c2b85410-e8f8-442c-a181-e737bd23dcbf', policy_efficacy_cannot_legitimize_unauthorized_doctrine, deontological).
narrative_ontology:cs_reference_frame('c2b85410-e8f8-442c-a181-e737bd23dcbf', constitutional_remedial_default).
narrative_ontology:cs_drift_state('c2b85410-e8f8-442c-a181-e737bd23dcbf', post_modern_immunity_expansion, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c2b85410-e8f8-442c-a181-e737bd23dcbf', '').
narrative_ontology:cs_kernel_id(qualified_immunity_doctrine__constitutional_fidelity_reading, qualified_immunity_doctrine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qualified_immunity_doctrine__constitutional_fidelity_reading, article_iii_judiciary).
narrative_ontology:constraint_victim(qualified_immunity_doctrine__constitutional_fidelity_reading, civil_rights_claimants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(qualified_immunity_doctrine__constitutional_fidelity_reading, rank_and_file_officers).
narrative_ontology:constraint_victim(qualified_immunity_doctrine__constitutional_fidelity_reading, rank_and_file_officers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the doctrine, decides when a right is 'clearly established', and controls the remedial gate for constitutional damages claims. It bears none of the liability it allocates and can widen or narrow the immunity case by case; its own decisions define the baseline against which officers are judged.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__constitutional_fidelity_reading, article_iii_judiciary, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(qualified_immunity_doctrine__constitutional_fidelity_reading, article_iii_judiciary, beneficiary).

% Receive personal damages immunity for conduct on the job, but under standards they do not set and cannot reliably predict: the same conduct may be shielded in one circuit and not another, and the baseline shifts with judicial decisions. They are shielded from judgments but not from being sued, investigated, or disciplined, and they act without ex ante rules.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__constitutional_fidelity_reading, rank_and_file_officers, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(qualified_immunity_doctrine__constitutional_fidelity_reading, rank_and_file_officers, payer).

% Bear the constitutional violation and must litigate through a gate that can dismiss the claim before discovery. They must show that the right violated was clearly established at a high level of specificity, often without counsel, while injured or incarcerated. Their practical exit is abandoning the claim; no alternative forum can award damages against the officer.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__constitutional_fidelity_reading, civil_rights_claimants, payer,
    powerless, biographical, trapped, national).

% Enacted the damages remedy and holds the constitutional power to define the immunities attached to it. It has considered but not enacted amendments to abrogate qualified immunity, and its inaction is read by courts as acquiescence. Its members disagree about whether the doctrine usurps legislative authority.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__constitutional_fidelity_reading, congress, agenda_setter,
    institutional, generational, mobile, national).

% Control state-law tort claims and state constitutional remedies. Several have abolished or narrowed qualified immunity for state claims while the federal doctrine remains, creating alternative remedial paths; others preserve immunity by statute.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__constitutional_fidelity_reading, state_legislatures, agenda_setter,
    institutional, generational, mobile, regional).

% Analyze the doctrine's textual and historical warrant and are cited by litigants and courts, but bear none of the liability. They disagree sharply about whether the doctrine is a legitimate interpretive gloss or a judicial fabrication, and their disagreement is part of the record the courts invoke.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__constitutional_fidelity_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qualified_immunity_doctrine__constitutional_fidelity_reading, article_iii_judiciary).
narrative_ontology:fixing_cost_class(qualified_immunity_doctrine__constitutional_fidelity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates the risk of constitutional error among officers, public employers, and injured persons, and gives courts a threshold mechanism for resolving damages claims before trial.
% TRANSFER_FUNCTION: Moves the cost of constitutional violations from officers and public employers onto the individuals whose rights were violated, and moves remedial authority from legislatures to courts.
% ABSENT_VOICES: People whose rights were violated but who cannot obtain counsel, are incarcerated, or never file; and Congress as a body, whose authority over the remedy the doctrine exercises without enactment. They would object that a legislative question has been converted into a judicial one.
% DISAPPEARANCE_RATIONALE: Without the doctrine, damages actions would proceed to discovery and trial far more often; officers, municipalities, and insurers would face liability, indemnification and insurance markets would reprice, and courts would lose a major docket-management tool. The current allocation of constitutional risk depends on it.
% FOUNDING_PROBLEM: How to protect officers from personal liability for split-second decisions made under unclear law, and how to keep the threat of damages litigation from chilling vigorous enforcement.
% FOUNDING_PROBLEM_CORROBORATION: The protective account is attested by the courts that created the doctrine and by law-enforcement organizations. Outside the benefiting parties, empirical scholars dispute the chilling-effect premise, civil-rights litigators attest that the doctrine's main effect is impunity, and several state legislatures have abolished or narrowed the immunity for state-law claims. No neutral party attests that the founding problem required a judge-made federal immunity.
narrative_ontology:disappearance_verdict(qualified_immunity_doctrine__constitutional_fidelity_reading, world_rearranges).
narrative_ontology:founding_problem_status(qualified_immunity_doctrine__constitutional_fidelity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qualified_immunity_doctrine__constitutional_fidelity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qualified_immunity_doctrine__constitutional_fidelity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qualified_immunity_doctrine__constitutional_fidelity_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qualified_immunity_doctrine__constitutional_fidelity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(qualified_immunity_doctrine__constitutional_fidelity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(qualified_immunity_doctrine__constitutional_fidelity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is authored as what this reading takes the structure to be, while the metrics are authored independently from the doctrine's operation. Extractiveness (0.64 at interval end) is substantial because the remedial gate removes the ordinary consequence of a proven violation. Suppression (0.79) is higher because persistence rests on early dismissal, qualified-immunity appeals, and the 'clearly established' specificity requirement rather than on litigant consent. Theater (0.46) reflects the share of doctrinal activity devoted to reciting the protective rationale while the operative work is claim disposal. Accessibility collapse (0.70) and resistance (0.58) describe a constraint that leaves some alternative paths open while meeting real opposition from dissenting judges, scholars, and litigants. The temporal series share one grid; the gate tightens across it.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat experiences the doctrine as an ordinary, incremental exercise in statutory interpretation and docket management. The claimant seat experiences the same structure as a dismissal machine that can end a case before any facts are discovered. The officer seat experiences a shield that is real but unstable, since the baseline can shift between circuits and over time. The engine computes these per-seat differences from the declared structural data; the authored claim is not adjusted to them.
 *
 * DIRECTIONALITY LOGIC:
 *   The judiciary is declared the beneficiary: it defines the right and the remedy and bears no liability, so its directionality sits near the beneficiary end. Claimants are declared targets: they bear the violation and the dismissal, with no alternative forum, so they sit near the full-target end. Officers are dual-positioned but net shielded. Congress and state legislatures are agenda setters with exit options, and scholars occupy the analytical seat; none of them collects the extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading does not need to resolve whether the founding problem is live in order to classify the constraint: on a fidelity account, authorization is prior to policy. If the protective problem were shown dead, the doctrine would be a vestige; if live, it would still be an unauthorized arrangement. The classification tracks the declared structural data and the measured operation, not the policy argument, which is how the reading avoids relabeling coordination as extraction or the reverse.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of kernel qualified_immunity_doctrine; which reading is it, and where is the disagreement located?',
    'Read it against the sibling constraints qualified_immunity_doctrine__protective_scaffold_reading and qualified_immunity_doctrine__accountability_void_reading under the same kernel_id.',
    'A different reading would change the beneficiary set and the claimed type: protective centers officer protection, accountability centers impunity, this reading centers the absence of enacted authority.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-axis identity: constitutional_fidelity_reading of qualified_immunity_doctrine.').

omega_variable(
    epsilon_indeterminacy_contested_framework,
    'What is the base extraction of a framework whose legitimacy is itself the contested object?',
    'Author epsilon separately under each kernel reading over the same standing arrangement and compare; this reading supplies 0.64 for the arrangement as an unauthorized remedial gate.',
    'If the framework is legitimate, part of the measured extraction is coordination cost; if not, it is extraction by an unauthorized doctrine. Epsilon is reading-indexed, not topic-indexed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(epsilon_indeterminacy_contested_framework, conceptual, 'Base extraction is indeterminate across readings because the framework''s legitimacy is what is disputed.').

omega_variable(
    judicial_power_vs_officer_protection,
    'Does the doctrine primarily expand judicial authority over remedies or protect officers from liability?',
    'Compare dismissal outcomes, indemnification data, and the institutional locus of doctrinal change; trace who controls the ''clearly established'' baseline.',
    'If officer protection dominates, the beneficiary set shifts toward officers and the reading approaches the protective_scaffold_reading; if judicial power dominates, the snare classification is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(judicial_power_vs_officer_protection, empirical, 'Beneficiary-structure ambiguity between the judiciary and officers.').

omega_variable(
    clearly_established_specificity_level,
    'At what level of specificity is a right ''clearly established''?',
    'Track circuit decisions and dismissal rates after precedent-setting cases; compare outcomes across circuits for materially identical conduct.',
    'Higher specificity compresses the class of actionable violations and raises effective extraction; lower specificity restores remedies without changing the doctrine''s formal existence.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(clearly_established_specificity_level, empirical, 'The doctrinal parameter that controls the constraint''s actual extraction.').

omega_variable(
    statutory_authorization_question,
    'Did the damages statute preserve common-law immunities or abolish them?',
    'Examine the 1871 Act''s text, the common-law record at enactment, and the Court''s own conflicting statements about the doctrine''s source.',
    'If no immunity was preserved, the doctrine lacks statutory authorization and the fidelity reading''s central claim is confirmed; if preserved, the doctrine has a statutory footing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(statutory_authorization_question, empirical, 'The interpretive question on which the doctrine''s statutory legitimacy turns.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qualified_immunity_doctrine__constitutional_fidelity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qual_tr_t0, qualified_immunity_doctrine__constitutional_fidelity_reading, theater_ratio, 0, 0.24).
narrative_ontology:measurement(qual_tr_t6, qualified_immunity_doctrine__constitutional_fidelity_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(qual_tr_t12, qualified_immunity_doctrine__constitutional_fidelity_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(qual_tr_t18, qualified_immunity_doctrine__constitutional_fidelity_reading, theater_ratio, 18, 0.37).
narrative_ontology:measurement(qual_tr_t24, qualified_immunity_doctrine__constitutional_fidelity_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(qual_tr_t30, qualified_immunity_doctrine__constitutional_fidelity_reading, theater_ratio, 30, 0.46).

% Extraction over time
narrative_ontology:measurement(qual_be_t0, qualified_immunity_doctrine__constitutional_fidelity_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(qual_be_t6, qualified_immunity_doctrine__constitutional_fidelity_reading, base_extractiveness, 6, 0.51).
narrative_ontology:measurement(qual_be_t12, qualified_immunity_doctrine__constitutional_fidelity_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(qual_be_t18, qualified_immunity_doctrine__constitutional_fidelity_reading, base_extractiveness, 18, 0.58).
narrative_ontology:measurement(qual_be_t24, qualified_immunity_doctrine__constitutional_fidelity_reading, base_extractiveness, 24, 0.61).
narrative_ontology:measurement(qual_be_t30, qualified_immunity_doctrine__constitutional_fidelity_reading, base_extractiveness, 30, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(qual_su_t0, qualified_immunity_doctrine__constitutional_fidelity_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(qual_su_t6, qualified_immunity_doctrine__constitutional_fidelity_reading, suppression_requirement, 6, 0.58).
narrative_ontology:measurement(qual_su_t12, qualified_immunity_doctrine__constitutional_fidelity_reading, suppression_requirement, 12, 0.64).
narrative_ontology:measurement(qual_su_t18, qualified_immunity_doctrine__constitutional_fidelity_reading, suppression_requirement, 18, 0.69).
narrative_ontology:measurement(qual_su_t24, qualified_immunity_doctrine__constitutional_fidelity_reading, suppression_requirement, 24, 0.74).
narrative_ontology:measurement(qual_su_t30, qualified_immunity_doctrine__constitutional_fidelity_reading, suppression_requirement, 30, 0.79).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qualified_immunity_doctrine__constitutional_fidelity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(qualified_immunity_doctrine__constitutional_fidelity_reading, qualified_immunity_doctrine__protective_scaffold_reading).
narrative_ontology:affects_constraint(qualified_immunity_doctrine__constitutional_fidelity_reading, qualified_immunity_doctrine__accountability_void_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel qualified_immunity_doctrine. The readings share the same standing arrangement as referent but assign different epsilon, beneficiary sets, and types; they are linked, not merged, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
