% ============================================================================
% CONSTRAINT STORY: first_amendment_speech_protection__harm_limited_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-14
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_first_amendment_speech_protection__harm_limited_reading, []).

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
 *   constraint_id: first_amendment_speech_protection__harm_limited_reading
 *   human_readable: Harm-Bounded Speech Protection (First Amendment, harm-limited reading)
 *   domain: legal/constitutional/speech
 *
 * SUMMARY:
 *   The harm-limited reading holds that First Amendment protection is
 *   defeasible: expression that causes demonstrable, unconsented-to harm
 *   falls outside the protection and may be regulated. The reading treats the
 *   harm principle as the kernel's true structure rather than an exception
 *   grafted onto it: the protected speech set contracts around the harm
 *   boundary, and the declared beneficiary of the contraction is the
 *   vulnerable audience that bears the cost of unprotected expression, while
 *   the speakers whose expression causes harm bear the constraint's coercive
 *   weight. This story is one reading of the
 *   first_amendment_speech_protection kernel; the sibling readings
 *   (absolutist_reading, categorical_balancing_reading) are separate
 *   constraints with their own beneficiaries, victims, and extractiveness,
 *   not alternatives folded into this one.
 *
 * KEY AGENTS:
 *   - hate_speech_targets: primary beneficiary (powerless/constrained) - protected from targeted expression
 *   - harm_causing_speakers: primary target (moderate/constrained) - bear injunction, damages, or prosecution
 *   - chilled_speakers: secondary target (powerless/trapped) - self-censor without ever appearing in the record
 *   - speech_adjudicating_courts: agenda setter (institutional/analytical) - draw the harm boundary case by case
 *   - harm_regulating_legislatures: agenda setter (institutional/constrained) - codify harm-based limits
 *   - platform_speech_moderators: agenda setter (institutional/arbitrage) - administer a private harm boundary at global scope
 *   - constitutional_scholars: analytical observer (analytical/analytical) - contest whether harm is the kernel's true structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(first_amendment_speech_protection__harm_limited_reading, 0.55).
domain_priors:suppression_score(first_amendment_speech_protection__harm_limited_reading, 0.6).
domain_priors:theater_ratio(first_amendment_speech_protection__harm_limited_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(first_amendment_speech_protection__harm_limited_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(first_amendment_speech_protection__harm_limited_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(first_amendment_speech_protection__harm_limited_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(first_amendment_speech_protection__harm_limited_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(first_amendment_speech_protection__harm_limited_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(first_amendment_speech_protection__harm_limited_reading, tangled_rope).
narrative_ontology:human_readable(first_amendment_speech_protection__harm_limited_reading, "Harm-Bounded Speech Protection (First Amendment, harm-limited reading)").
narrative_ontology:topic_domain(first_amendment_speech_protection__harm_limited_reading, "legal/constitutional/speech").

domain_priors:requires_active_enforcement(first_amendment_speech_protection__harm_limited_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(first_amendment_speech_protection__harm_limited_reading, '18304952-eef0-4d19-beeb-8b10e7656d0d').
narrative_ontology:cs_kernel_codification('18304952-eef0-4d19-beeb-8b10e7656d0d', fixed_text).
narrative_ontology:cs_authority_grounding('18304952-eef0-4d19-beeb-8b10e7656d0d', practice).
narrative_ontology:cs_interpretation_layer_present('18304952-eef0-4d19-beeb-8b10e7656d0d').
narrative_ontology:cs_reading_relation('18304952-eef0-4d19-beeb-8b10e7656d0d', first_amendment_speech_protection__absolutist_reading, coexists_with).
narrative_ontology:cs_reading_relation('18304952-eef0-4d19-beeb-8b10e7656d0d', first_amendment_speech_protection__categorical_balancing_reading, influences).
narrative_ontology:cs_axiom('18304952-eef0-4d19-beeb-8b10e7656d0d', foundational, unconsented_harm_defeats_speech_protection).
narrative_ontology:cs_axiom_status(unconsented_harm_defeats_speech_protection, holdable).
narrative_ontology:cs_axiom_grounding('18304952-eef0-4d19-beeb-8b10e7656d0d', unconsented_harm_defeats_speech_protection, deontological).
narrative_ontology:cs_axiom('18304952-eef0-4d19-beeb-8b10e7656d0d', secondary, harm_must_be_demonstrable_not_merely_offensive).
narrative_ontology:cs_axiom_status(harm_must_be_demonstrable_not_merely_offensive, holdable).
narrative_ontology:cs_axiom_grounding('18304952-eef0-4d19-beeb-8b10e7656d0d', harm_must_be_demonstrable_not_merely_offensive, empirically_contingent).
narrative_ontology:cs_reference_frame('18304952-eef0-4d19-beeb-8b10e7656d0d', harm_principle_liberty_framework).
narrative_ontology:cs_drift_state('18304952-eef0-4d19-beeb-8b10e7656d0d', contemporary_doctrinal_moment, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('18304952-eef0-4d19-beeb-8b10e7656d0d', '').
narrative_ontology:cs_kernel_id(first_amendment_speech_protection__harm_limited_reading, first_amendment_speech_protection).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(first_amendment_speech_protection__harm_limited_reading, hate_speech_targets).
narrative_ontology:constraint_victim(first_amendment_speech_protection__harm_limited_reading, harm_causing_speakers).
narrative_ontology:constraint_victim(first_amendment_speech_protection__harm_limited_reading, chilled_speakers).
narrative_ontology:constraint_vindicates(first_amendment_speech_protection__harm_limited_reading, millian_harm_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bear targeted expression aimed at their identity. They can seek redress only through the same courts and platforms that define what counts as harm, so their protection depends on convincing an adjudicator that the harm was demonstrable and unconsented. Exit is unavailable: they cannot leave the audience of speech directed at them, and abandoning public life is the only way to reduce exposure.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__harm_limited_reading, hate_speech_targets, beneficiary,
    powerless, biographical, constrained, national).

% Face injunction, damages, or prosecution when their expression is found to have caused unconsented harm. They may argue the harm was consented to, was not demonstrable, or was mere offense, but the boundary is drawn by others; the practical exit is to modify or abandon the expression, which is why their position is constrained rather than mobile.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__harm_limited_reading, harm_causing_speakers, payer,
    moderate, biographical, constrained, national).

% Never litigate. They self-censor because the cost of an adverse harm determination - legal fees, exposure, reputational damage - exceeds what they can bear. Their suppression is silent and appears nowhere in the record the courts and platforms use to define harm, so the conversation about where the boundary sits proceeds without them.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__harm_limited_reading, chilled_speakers, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(first_amendment_speech_protection__harm_limited_reading, chilled_speakers, excluded).

% Decide whether harm is demonstrable and unconsented, and thereby draw the protected/unprotected boundary case by case. They do not speak; they define what counts as harm and who must prove it. Their authority grows as the boundary moves from the constitutional text into their judgments.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__harm_limited_reading, speech_adjudicating_courts, agenda_setter,
    institutional, generational, analytical, national).

% Enact statutes - harassment, defamation, incitement, hate crime, campus speech codes - that codify harm-based limits. They are constrained by courts that may strike those statutes down, and each enactment shifts resources toward the harm-determination machinery rather than toward the speakers or the harmed.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__harm_limited_reading, harm_regulating_legislatures, agenda_setter,
    institutional, generational, constrained, national).

% Apply private harm-based rules to billions of utterances without constitutional constraint. They define harm operationally - harassment, hate, misinformation - and their determinations are usually unappealable, so they administer much of the harm boundary that public courts have left unpoliced. They can relocate operations across jurisdictions, which is why their exit options are arbitrage.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__harm_limited_reading, platform_speech_moderators, agenda_setter,
    institutional, generational, arbitrage, global).

% Analyze whether the harm principle is the true structure of the First Amendment or a rationalization layered over institutional convenience. They neither bear the constraint's costs nor collect its benefits, but their readings shape which arguments courts and legislators treat as serious.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__harm_limited_reading, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(first_amendment_speech_protection__harm_limited_reading, hate_speech_targets).
narrative_ontology:fixing_cost_class(first_amendment_speech_protection__harm_limited_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines a shared boundary between protected and regulable expression: it tells speakers, audiences, and adjudicators in advance that expression causing demonstrable unconsented harm may be regulated, so communication can proceed on terms everyone can anticipate without each utterance being litigated from scratch.
% TRANSFER_FUNCTION: Moves expressive liberty from speakers to those harmed by their speech, and moves boundary-setting authority from the constitutional text to courts, legislatures, and platform moderators: when harm is proven, the speaker's immunity is transferred to the harmed party's protection.
% ABSENT_VOICES: Chilled speakers who never litigate, and audiences who lose access to controversial expression, are absent from the record. They would object that the cost of proving non-harm falls on those least able to bear it, and that the harm boundary is drawn by institutions that gain from expanding it. The seated absence is real: the adjudication hears only those who can afford to appear.
% DISAPPEARANCE_RATIONALE: If the harm boundary disappeared overnight, either the First Amendment would become categorical - leaving the audiences protected by defamation, threats, and incitement law without remedy - or the boundary would collapse into ad hoc state discretion, the bad-tendency regime the doctrine replaced. Either way the allocation of speaking liberty and of protection from speech would reorganize: platforms would absorb the entire harm boundary, and speakers would be either freed from all liability or exposed to unprincipled regulation.
% FOUNDING_PROBLEM: Unconstrained expression imposes costs the people bearing them never consented to: fraud, defamation, threats, incitement, targeted harassment. The founding problem is to distinguish those costs from mere offense without handing the state general power over opinion.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by empirical research documenting the material effects of targeted harassment; by international instruments (ICCPR Articles 19-20) and comparative speech law; and by free-speech advocates who concede harm from speech is real while disputing the boundary. The harmed parties attest it as well, but their testimony is not the only source.
narrative_ontology:disappearance_verdict(first_amendment_speech_protection__harm_limited_reading, world_rearranges).
narrative_ontology:founding_problem_status(first_amendment_speech_protection__harm_limited_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(first_amendment_speech_protection__harm_limited_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(first_amendment_speech_protection__harm_limited_reading, 'none', 1).
narrative_ontology:epsilon_provenance(first_amendment_speech_protection__harm_limited_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(first_amendment_speech_protection__harm_limited_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(first_amendment_speech_protection__harm_limited_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(first_amendment_speech_protection__harm_limited_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.55): the constraint burdens the speakers it reaches and chills those it never reaches, but most expression is untouched. Suppression is higher (0.60) because the constraint persists through active enforcement machinery - injunctions, damages, prosecution, platform moderation - rather than through voluntary compliance. Theater is moderate (0.40): the 'demonstrable harm' inquiry is often a consensus declaration reached before the evidence is weighed, so a substantial share of adjudicative activity defends an outcome already fixed by institutional judgment. Accessibility collapse (0.50) and resistance (0.65) reflect that alternative framings remain live and strongly defended. The measurement grid runs 1990-2020 on one shared time grid (0-30, sampled every six years); extraction, theatricality, and suppression requirement rise together as the harm boundary migrates from constitutional courts to statutory codes and private platform governance. The receipt surface records that the extraction is receipted as protection for the harmed audience - that is why removal is costed prohibitive: unwinding the boundary would touch defamation, threats, incitement, harassment, and moderation at once, and would leave conceded harms without remedy.
 *
 * PERSPECTIVAL GAP:
 *   From the hate_speech_targets seat the same structure is provision of protection; from the harm_causing_speakers seat it is a liability regime; from the platform moderator seat it is an unconstrained private authority that the public courts have largely vacated. The seats diverge because their structural positions differ - power, exit options, and beneficiary/victim standing - not because they describe different constraints. The engine computes these per-seat divergences from the structural data rather than from the descriptions the parties give of themselves.
 *
 * DIRECTIONALITY LOGIC:
 *   Hate_speech_targets are beneficiaries: the coercive weight falls on others and their protection is the declared purpose, so their directionality sits near the beneficiary end. Harm-causing speakers are targets: they bear legal costs, and exit is constrained because ceasing or modifying the expression is the only reliable way out. Chilled speakers sit nearer the full-target end than litigants: they are trapped, unrepresented, and carry suppression internally, so their effective burden exceeds what the record shows. Courts, legislatures, and platforms set the boundary and gain authority from administering it rather than collecting its protection; they are agenda setters, and their directionality should not be read as beneficiary merely because the reading names them as the mechanism of protection.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the harm principle is coordination (rope), a hybrid that coordinates while extracting from speakers (tangled rope), or a cover story for institutional control of speech (snare). The tangled-rope classification keeps both halves visible: there is a genuine coordination function - harm from speech is real, and adjudicating it solves a collective-action problem no speaker can solve alone - and there is asymmetric extraction: the harm boundary is set by institutions that bear little of its cost, and the burden of proving non-harm falls on speakers in proportion to their resources. Calling it a rope would accept the reading's self-description as measurement; calling it a snare would accept the critics' description and discard the coordination that even critics concede. The omega variables keep the boundary open where the evidence cannot decide.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the first_amendment_speech_protection kernel; what would the sibling readings change structurally, and where is the disagreement located?',
    'Compare the compiled sibling constraints (absolutist_reading, categorical_balancing_reading) against this one: they share the kernel but differ at the harm-boundary element, so their extractiveness, victim sets, and beneficiary sets are read side by side rather than averaged.',
    'If the absolutist reading is adopted the protected set is categorical and the victim set shifts toward audiences harmed by speech; if categorical balancing is adopted the harm requirement is replaced by ad hoc weighting and the beneficiary set becomes less determinate. This story''s classification holds only for the harm-limited reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-axis note: one reading of the first_amendment_speech_protection kernel; disagreement located at the harm boundary.').

omega_variable(
    demonstrability_standard,
    'What evidentiary standard makes harm ''demonstrable'', and does it vary with the resources of the parties?',
    'Coding of decided cases by standard of proof and by party resources, compared across jurisdictions and across public and private adjudication.',
    'If demonstrability is applied selectively, measured extractiveness understates the effective burden on under-resourced speakers and the arrangement''s classification moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(demonstrability_standard, empirical, 'Whether the demonstrable-harm standard is applied uniformly across parties.').

omega_variable(
    harm_boundary_elasticity,
    'Is ''unconsented-to harm'' a stable boundary, or does it expand to cover offense, discomfort, or political injury?',
    'Longitudinal coding of what courts and platform moderators accept as cognizable harm; check whether accepted harm categories grow without corresponding evidentiary tightening.',
    'If harm expands to mere offense the protected speech set collapses, the constraint becomes substantially more extractive, and the tangled-rope classification would move toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(harm_boundary_elasticity, conceptual, 'Whether the harm boundary is stable or elastic under institutional pressure.').

omega_variable(
    chill_internalization,
    'Is the suppression experienced by chilled speakers structural or internalized?',
    'Observe expression after a doctrinal or statutory change removes the threatened sanction: if chilled speakers resume expression the suppression was structural; if they do not, it was internalized.',
    'If internalized, effective suppression exceeds the measured structural suppression and the target directionality of chilled speakers should be read nearer 1.0.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(chill_internalization, empirical, 'Structural versus internalized suppression among speakers who never litigate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(first_amendment_speech_protection__harm_limited_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fa_speech_harm_limited_tr_t0, first_amendment_speech_protection__harm_limited_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(fa_speech_harm_limited_tr_t6, first_amendment_speech_protection__harm_limited_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(fa_speech_harm_limited_tr_t12, first_amendment_speech_protection__harm_limited_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(fa_speech_harm_limited_tr_t18, first_amendment_speech_protection__harm_limited_reading, theater_ratio, 18, 0.32).
narrative_ontology:measurement(fa_speech_harm_limited_tr_t24, first_amendment_speech_protection__harm_limited_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(fa_speech_harm_limited_tr_t30, first_amendment_speech_protection__harm_limited_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(fa_speech_harm_limited_be_t0, first_amendment_speech_protection__harm_limited_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(fa_speech_harm_limited_be_t6, first_amendment_speech_protection__harm_limited_reading, base_extractiveness, 6, 0.35).
narrative_ontology:measurement(fa_speech_harm_limited_be_t12, first_amendment_speech_protection__harm_limited_reading, base_extractiveness, 12, 0.4).
narrative_ontology:measurement(fa_speech_harm_limited_be_t18, first_amendment_speech_protection__harm_limited_reading, base_extractiveness, 18, 0.45).
narrative_ontology:measurement(fa_speech_harm_limited_be_t24, first_amendment_speech_protection__harm_limited_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(fa_speech_harm_limited_be_t30, first_amendment_speech_protection__harm_limited_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(fa_speech_harm_limited_su_t0, first_amendment_speech_protection__harm_limited_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(fa_speech_harm_limited_su_t6, first_amendment_speech_protection__harm_limited_reading, suppression_requirement, 6, 0.4).
narrative_ontology:measurement(fa_speech_harm_limited_su_t12, first_amendment_speech_protection__harm_limited_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(fa_speech_harm_limited_su_t18, first_amendment_speech_protection__harm_limited_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(fa_speech_harm_limited_su_t24, first_amendment_speech_protection__harm_limited_reading, suppression_requirement, 24, 0.55).
narrative_ontology:measurement(fa_speech_harm_limited_su_t30, first_amendment_speech_protection__harm_limited_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(first_amendment_speech_protection__harm_limited_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(first_amendment_speech_protection__harm_limited_reading, first_amendment_speech_protection__absolutist_reading).
narrative_ontology:affects_constraint(first_amendment_speech_protection__harm_limited_reading, first_amendment_speech_protection__categorical_balancing_reading).

% DUAL FORMULATION NOTE:
% The three readings share the first_amendment_speech_protection kernel but instantiate distinct constraints with distinct extractiveness: the absolutist reading protects a categorical set, the categorical-balancing reading protects whatever survives ad hoc weighing, and the harm-limited reading protects whatever does not cause demonstrable unconsented harm. They are linked as a family, never averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
