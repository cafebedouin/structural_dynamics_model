% ============================================================================
% CONSTRAINT STORY: deferential_realism_ontology__rhetorical_scaffold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-13
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_deferential_realism_ontology__rhetorical_scaffold_reading, []).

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
 *   constraint_id: deferential_realism_ontology__rhetorical_scaffold_reading
 *   human_readable: Constraint Typology as Normative Vocabulary in Policy Critique
 *   domain: epistemology/normative_theory/institutional_design
 *
 * SUMMARY:
 *   The constraint is the Deferential Realism typology as it operates in
 *   policy critique. Under this reading the typology is a normative
 *   vocabulary: typing a mechanism as extractive is not the discovery of a
 *   measured rate but a declaration that the mechanism serves illegitimate
 *   beneficiaries, and the framework's worth lies in how well that
 *   declaration persuades. The quantitative apparatus -- extractiveness,
 *   suppression, directionality -- supplies a comparable grammar for the
 *   declaration without determining it. The arrangement seats maintainers who
 *   administer the vocabulary, advocates who wield it, audiences who act on
 *   it, operators who are classified by it, communities who are invoked by
 *   it, and rival analysts who are argued past. The authored claim (tangled
 *   rope: real coordination plus asymmetric extraction) is kept independent
 *   of the authored metrics (low suppression, moderate extraction, moderate
 *   theater); the engine, not the author, computes the resulting
 *   classification. Provenance metadata is best-effort from the generation
 *   context and should be stamped by the pipeline.
 *
 * KEY AGENTS:
 *   - framework_maintainers: agenda setter (organized/constrained) -- administers the typology, its categories, and its metric templates
 *   - policy_advocates: beneficiary (moderate/mobile) -- wields the vocabulary in policy critique and gains persuasive traction
 *   - classified_mechanism_operators: payer (powerful/constrained) -- bears the consequences of a declaration it cannot appeal
 *   - policy_audiences: payer with secondary beneficiary role (moderate/constrained) -- gains a comparative grammar, pays verification costs
 *   - affected_communities: excluded (powerless/constrained) -- invoked as the warrant of critiques it does not author
 *   - rival_framework_proponents: excluded (organized/mobile) -- offers competing accounts that the vocabulary argues past
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(deferential_realism_ontology__rhetorical_scaffold_reading, 0.48).
domain_priors:suppression_score(deferential_realism_ontology__rhetorical_scaffold_reading, 0.22).
domain_priors:theater_ratio(deferential_realism_ontology__rhetorical_scaffold_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(deferential_realism_ontology__rhetorical_scaffold_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(deferential_realism_ontology__rhetorical_scaffold_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(deferential_realism_ontology__rhetorical_scaffold_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(deferential_realism_ontology__rhetorical_scaffold_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(deferential_realism_ontology__rhetorical_scaffold_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(deferential_realism_ontology__rhetorical_scaffold_reading, tangled_rope).
narrative_ontology:human_readable(deferential_realism_ontology__rhetorical_scaffold_reading, "Constraint Typology as Normative Vocabulary in Policy Critique").
narrative_ontology:topic_domain(deferential_realism_ontology__rhetorical_scaffold_reading, "epistemology/normative_theory/institutional_design").

domain_priors:requires_active_enforcement(deferential_realism_ontology__rhetorical_scaffold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(deferential_realism_ontology__rhetorical_scaffold_reading, 'bfd90770-55b0-47f5-949b-324d2787d091').
narrative_ontology:cs_kernel_codification('bfd90770-55b0-47f5-949b-324d2787d091', formalized).
narrative_ontology:cs_authority_grounding('bfd90770-55b0-47f5-949b-324d2787d091', practice).
narrative_ontology:cs_interpretation_layer_present('bfd90770-55b0-47f5-949b-324d2787d091').
narrative_ontology:cs_reading_relation('bfd90770-55b0-47f5-949b-324d2787d091', deferential_realism_ontology__immutable_diagnostic_reading, forecloses).
narrative_ontology:cs_reading_relation('bfd90770-55b0-47f5-949b-324d2787d091', deferential_realism_ontology__hybrid_pragmatic_reading, influences).
narrative_ontology:cs_axiom('bfd90770-55b0-47f5-949b-324d2787d091', foundational, classification_is_normative_declaration).
narrative_ontology:cs_axiom_status(classification_is_normative_declaration, holdable).
narrative_ontology:cs_axiom_grounding('bfd90770-55b0-47f5-949b-324d2787d091', classification_is_normative_declaration, deontological).
narrative_ontology:cs_axiom('bfd90770-55b0-47f5-949b-324d2787d091', foundational, persuasive_uptake_is_the_frameworks_measure).
narrative_ontology:cs_axiom_status(persuasive_uptake_is_the_frameworks_measure, holdable).
narrative_ontology:cs_axiom_grounding('bfd90770-55b0-47f5-949b-324d2787d091', persuasive_uptake_is_the_frameworks_measure, instrumental).
narrative_ontology:cs_axiom('bfd90770-55b0-47f5-949b-324d2787d091', secondary, metric_profiles_adjudicate_without_normative_input).
narrative_ontology:cs_axiom_status(metric_profiles_adjudicate_without_normative_input, overridden).
narrative_ontology:cs_axiom_grounding('bfd90770-55b0-47f5-949b-324d2787d091', metric_profiles_adjudicate_without_normative_input, empirically_contingent).
narrative_ontology:cs_reference_frame('bfd90770-55b0-47f5-949b-324d2787d091', openly_normative_vocabulary).
narrative_ontology:cs_drift_state('bfd90770-55b0-47f5-949b-324d2787d091', contemporary_metricated_discourse, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bfd90770-55b0-47f5-949b-324d2787d091', '').
narrative_ontology:cs_kernel_id(deferential_realism_ontology__rhetorical_scaffold_reading, deferential_realism_ontology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__rhetorical_scaffold_reading, framework_maintainers).
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__rhetorical_scaffold_reading, policy_advocates).
narrative_ontology:constraint_victim(deferential_realism_ontology__rhetorical_scaffold_reading, classified_mechanism_operators).
narrative_ontology:constraint_victim(deferential_realism_ontology__rhetorical_scaffold_reading, policy_audiences).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__rhetorical_scaffold_reading, policy_audiences).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Author and administer the typology: they define the six categories, publish the metric templates, and steward the vocabulary's authority across policy domains. They set the terms in which mechanisms are compared and can revise them, but their standing is bound to the framework's credibility, so abandoning it would cost them what they have built. They administer the terms of argument; the persuasive gain of any particular critique lands with the advocate who makes it.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__rhetorical_scaffold_reading, framework_maintainers, agenda_setter,
    organized, generational, constrained, global).

% Deploy the vocabulary in policy critique: they classify a mechanism, name its beneficiaries, and argue that its coordination story is cover. What flows to them is persuasive traction -- a normative position carried in the grammar of structural analysis -- and they can switch to another framework if it stops working. They do not run the typology and bear little of its costs.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__rhetorical_scaffold_reading, policy_advocates, beneficiary,
    moderate, biographical, mobile, national).

% Agencies, firms, boards, or platforms whose mechanism has been typed as extractive. They bear the reputational and political consequences of a declaration they did not consent to and cannot appeal to a neutral arbiter, because the classification rests on the classifier's judgment about whose benefit is legitimate. Leaving the mechanism is the only exit, and it means abandoning the function they perform.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__rhetorical_scaffold_reading, classified_mechanism_operators, payer,
    powerful, biographical, constrained, national).

% Legislators, officials, journalists, and publics who receive advocacy in the grammar of structural findings. They gain a compact comparative vocabulary and pay for it with verification work: acting on a classification commits resources, while checking it requires reconstructing the normative premises behind the metrics. They can discount the analysis, but only by doing that independent work.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__rhetorical_scaffold_reading, policy_audiences, payer,
    moderate, immediate, constrained, national).
narrative_ontology:stakeholder_secondary_role(deferential_realism_ontology__rhetorical_scaffold_reading, policy_audiences, beneficiary).

% The people whose grievances a critique invokes and whose interests it claims to represent. They are the warrant for the classification but rarely its author, and they cannot exit the description that speaks for them. If seated, they would contest the beneficiary attribution, the account of their interest, and the presumption that the advocate's judgment is theirs.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__rhetorical_scaffold_reading, affected_communities, excluded,
    powerless, biographical, constrained, local).

% Analysts in competing traditions (institutionalist, public-choice, Marxist, and others) who offer different accounts of the same mechanisms. They are neither refuted nor incorporated; they are argued past. They would object that shared persuasion is not evidence and that the typology's categories encode a normative program rather than a neutral comparison set. Their exit is cheap -- they keep their own vocabularies -- but they lose the audience the shared grammar commands.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__rhetorical_scaffold_reading, rival_framework_proponents, excluded,
    organized, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(deferential_realism_ontology__rhetorical_scaffold_reading, policy_advocates).
narrative_ontology:fixing_cost_class(deferential_realism_ontology__rhetorical_scaffold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared comparative grammar -- types, beneficiaries, victims, directionality -- in which otherwise incommensurable policy mechanisms can be described and argued about, so that critics, advocates, and audiences discuss the same objects instead of talking past one another.
% TRANSFER_FUNCTION: Moves persuasive authority from the appearance of structural measurement to the normative positions of whoever classifies, and moves attention and pressure from audiences toward the mechanisms and operators typed as extractive. Audiences trade verification effort for a compact vocabulary; operators trade reputational standing for nothing they chose.
% ABSENT_VOICES: The people inside classified mechanisms and the communities invoked as beneficiaries are absent from the conversation that types them; they would contest both the description and the speaking-for. Rival framework proponents are present in the field but excluded from the typology's adjudication. Their absence is what lets the vocabulary's consensus look cleaner than it is.
% DISAPPEARANCE_RATIONALE: The mechanisms would persist, but the argumentative practice would reorganize: advocates would fall back on rival vocabularies, audiences would lose the comparative grammar, and the community that maintains the typology would lose the standing built on it. Because this reading holds the vocabulary's value to be its persuasive power, its disappearance would change what policy argument can do even if it changed no mechanism.
% FOUNDING_PROBLEM: Policy critique lacked a shared grammar for separating coordinated arrangements from extractive ones: without it each critique built its own vocabulary, and the same mechanism could be described equally plausibly as natural, cooperative, or predatory depending on who described it.
% FOUNDING_PROBLEM_CORROBORATION: The maintainers attest the problem is live -- new domains keep producing coordination/extraction disputes. Outside the beneficiary set, rival framework proponents attest the problem is live but that this vocabulary relocates it into normative judgment rather than solving it, and classified operators attest that the categories bind them whatever their epistemic status. No independent party attests that the typology has resolved the problem it was built for.
narrative_ontology:disappearance_verdict(deferential_realism_ontology__rhetorical_scaffold_reading, world_rearranges).
narrative_ontology:founding_problem_status(deferential_realism_ontology__rhetorical_scaffold_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(deferential_realism_ontology__rhetorical_scaffold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(deferential_realism_ontology__rhetorical_scaffold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(deferential_realism_ontology__rhetorical_scaffold_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(deferential_realism_ontology__rhetorical_scaffold_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(deferential_realism_ontology__rhetorical_scaffold_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(deferential_realism_ontology__rhetorical_scaffold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metric choices. Extractiveness 0.48: the arrangement transfers persuasive authority to classifiers and imposes consequences on classified parties, but the vocabulary is easy to ignore, rivals are available, and no one is coerced into using it, so extraction is moderate rather than severe. Suppression 0.22: low -- no party is barred from arguing in another vocabulary; the constraint's power runs through uptake, not exclusion. Theater 0.42: the metric layer presents measurement while the operative classification turns on normative judgment, so a substantial performative share exists, but the vocabulary also does genuine comparative work by forcing beneficiary and victim identification, which keeps the ratio below half. Accessibility collapse 0.30: alternatives remain reachable once the structure is understood. Resistance 0.45: classified operators and rival frameworks contest it actively. Temporal series share one grid (t = 0, 6, 12, 18, 24, 30): extraction accumulates as the vocabulary's authority consolidates and theater rises as the metric apparatus grows; the end values equal the base scores. No cyclical pattern is authored. Claim and metrics are independent -- the tangled-rope claim rests on structural facts (coordination plus beneficiaries plus victims plus enforcement), while the metric profile could support a different computed type, and that divergence is the measurement of interest.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural, not stipulated. From the maintainers' and advocates' seats, power and exit make the vocabulary read as coordination: it disciplines argument, gives grievances a shareable form, and they can leave it if it fails. From the audiences' seat the same structure reads as extraction: normative conclusions arrive in a measurement grammar, and checking them costs more than accepting them. From the operators' seat, power in the world does not convert into power over the classification -- they are constrained targets of a declaration with no neutral appeal. From the communities' seat it is exclusion: they are the warrant of an argument they do not author. The engine computes each seat from role, power, and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low d: framework_maintainers administer the vocabulary and gain standing from its use; policy_advocates gain argumentative traction at the point of use. Victims get high d: classified_mechanism_operators bear the declaration's consequences with constrained exit, and policy_audiences carry verification costs they cannot cheaply discharge. Excluded parties are not coordinated by the constraint: affected_communities are powerless and constrained, so the description binds them without giving them a seat; rival_framework_proponents are organized and mobile, so exclusion costs them an audience but not their own vocabulary. No directionality overrides are authored -- the beneficiary/victim declarations plus exit options already separate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy here would be either mislabeling coordination as extraction or extraction as coordination. The first is guarded by requiring a coordination_function answer that names a real problem (shared comparative grammar) before any extraction is scored; the second is guarded by naming victims and a receipt surface rather than letting 'it is just advocacy' stand as benignity. The rhetorical reading makes the guard explicit: because classification is a normative declaration, the framework cannot vindicate itself by its own persuasion, so corroboration is sought outside the beneficiary set. The claim (tangled rope) is not tuned to the metrics; if the engine finds the arrangement closer to a piton (theatrical maintenance of an atrophied function) or a snare (capture with prohibitive fixing cost), that divergence is a finding about the framework, not an authoring error.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the deferential_realism_ontology kernel does the framework''s actual practice instantiate: this rhetorical-scaffold reading, the immutable-diagnostic reading, or the hybrid-pragmatic reading?',
    'Blind classification studies -- independent analysts code the same mechanisms from metric profiles alone and from normative premises alone; convergence patterns discriminate declaration from discovery, and stability across the fixed-core/contested-periphery boundary discriminates the hybrid.',
    'If the diagnostic reading holds, this story''s extractiveness is an underestimate and the framework''s suppression is higher than authored; if the hybrid holds, the low-suppression claim is true only of the contested periphery.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel contest: which reading the framework''s practice instantiates.').

omega_variable(
    epsilon_constructed_or_discovered,
    'Are the authored extractiveness values properties of constraints discovered by analysis, or normative judgments constructed by authors about who counts as a victim and how much their losses weigh?',
    'Inter-coder manipulation: give analysts the same mechanism under different beneficiary framings and test whether extractiveness moves; trace justification chains to see whether they terminate in empirical claims or normative premises.',
    'If constructed, comparisons of extractiveness across stories compare normative judgments, and the corpus should be read as an argument map rather than an instrument.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(epsilon_constructed_or_discovered, conceptual, 'Whether extractiveness is measured or judged.').

omega_variable(
    persuasion_or_coordination_function,
    'Is the typology''s value exhausted by persuasive power, or does it also coordinate inquiry by forcing mechanisms into comparable descriptions?',
    'Compare critiques with and without the vocabulary holding evidence fixed: do they reach different conclusions, and does the vocabulary discipline advocacy by requiring beneficiary and victim identification?',
    'If coordination is real, the tangled-rope claim holds; if persuasion alone, the extraction side dominates and the arrangement sits closer to a snare for its audiences.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(persuasion_or_coordination_function, conceptual, 'Whether the vocabulary persuades only or also coordinates.').

omega_variable(
    classifier_prior_dependence,
    'Do classifications track the classifier''s normative commitments, and who decides when a beneficiary is illegitimate?',
    'Compare classifications by analysts with opposed priors on the same mechanisms (platform fees, licensing boards, union rules, tenant protections) and test whether disagreement survives agreement on the underlying facts.',
    'If classifications track priors, the typology''s diagnostic content is undercut and its authority is purely rhetorical; if they converge, normative judgment is constrained by structure and the hybrid reading gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(classifier_prior_dependence, empirical, 'Whether extraction declarations depend on the classifier''s priors.').

omega_variable(
    field_level_suppression_of_rivals,
    'Does the vocabulary suppress rival frameworks (institutionalist, public-choice, Marxist) at the field level, or coexist with them?',
    'Bibliometric analysis of cross-framework citation and mixed-method policy work; interviews with rival-framework proponents about gatekeeping in publication and funding.',
    'If suppression is higher than authored, the constraint moves toward an exclusionary mechanism and the low-suppression reading fails; if lower, the coordination side strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(field_level_suppression_of_rivals, empirical, 'Field-level suppression of alternative frameworks.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(deferential_realism_ontology__rhetorical_scaffold_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(defe_tr_t0, deferential_realism_ontology__rhetorical_scaffold_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(defe_tr_t6, deferential_realism_ontology__rhetorical_scaffold_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(defe_tr_t12, deferential_realism_ontology__rhetorical_scaffold_reading, theater_ratio, 12, 0.29).
narrative_ontology:measurement(defe_tr_t18, deferential_realism_ontology__rhetorical_scaffold_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement(defe_tr_t24, deferential_realism_ontology__rhetorical_scaffold_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(defe_tr_t30, deferential_realism_ontology__rhetorical_scaffold_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(defe_be_t0, deferential_realism_ontology__rhetorical_scaffold_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(defe_be_t6, deferential_realism_ontology__rhetorical_scaffold_reading, base_extractiveness, 6, 0.33).
narrative_ontology:measurement(defe_be_t12, deferential_realism_ontology__rhetorical_scaffold_reading, base_extractiveness, 12, 0.37).
narrative_ontology:measurement(defe_be_t18, deferential_realism_ontology__rhetorical_scaffold_reading, base_extractiveness, 18, 0.41).
narrative_ontology:measurement(defe_be_t24, deferential_realism_ontology__rhetorical_scaffold_reading, base_extractiveness, 24, 0.45).
narrative_ontology:measurement(defe_be_t30, deferential_realism_ontology__rhetorical_scaffold_reading, base_extractiveness, 30, 0.48).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(deferential_realism_ontology__rhetorical_scaffold_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(deferential_realism_ontology__rhetorical_scaffold_reading, information_standard).
narrative_ontology:affects_constraint(deferential_realism_ontology__rhetorical_scaffold_reading, deferential_realism_ontology__immutable_diagnostic_reading).
narrative_ontology:affects_constraint(deferential_realism_ontology__rhetorical_scaffold_reading, deferential_realism_ontology__hybrid_pragmatic_reading).

% DUAL FORMULATION NOTE:
% Constraint family from the deferential_realism_ontology kernel. Each reading is a separate story with its own extractiveness, beneficiary structure, and type: this story reads classification as normative declaration, the immutable-diagnostic reading reads it as observation with fixed referents, and the hybrid-pragmatic reading splits the difference by region. The values differ by construction, not by measurement noise -- the rhetorical reading charges the arrangement's extraction to its persuasive function, the diagnostic reading charges it to mechanism costs. Edges run to both siblings because this reading changes how their claims are evaluated.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
