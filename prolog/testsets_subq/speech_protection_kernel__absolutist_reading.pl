% ============================================================================
% CONSTRAINT STORY: speech_protection_kernel__absolutist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_kernel__absolutist_reading, []).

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
 *   constraint_id: speech_protection_kernel__absolutist_reading
 *   human_readable: Near-Categorical Speech Protection (Absolutist Reading)
 *   domain: constitutional_law/speech_rights
 *
 * SUMMARY:
 *   This story is one reading of the speech_protection_kernel: the absolutist
 *   reading, on which protection is near-categorical and listener harm is not
 *   a ground for restriction. The standing arrangement under contest is the
 *   constitutional bar itself, administered by courts over a text that states
 *   no exceptions, with narrow categorical exclusions (incitement, true
 *   threats, fraud, obscenity, fighting words) surviving as the only
 *   acknowledged limits. Assessed by this reading's own lights, the bar is a
 *   genuine coordination achievement: it binds the enforcer in advance and
 *   makes the boundary predictable for everyone. The same structure also
 *   transfers the cost of harmful speech onto identifiable targets who have
 *   no remedy, and it does so asymmetrically, since the speakers who can
 *   impose the largest harms are the ones best able to use the shield. The
 *   authored claim is tangled_rope and the metrics are authored independently
 *   of it: moderate extraction, moderate suppression of the remedy
 *   alternative, substantial resistance from harm-based readings.
 *
 * KEY AGENTS:
 *   - constitutional_court: authoritative interpreter (institutional/constrained) â sets the boundary
 *   - platform_intermediaries: private boundary administrator (institutional/mobile) â holds the practical suppression power
 *   - mass_media_outlets: amplified speaker (institutional/mobile) â collects the shield at scale
 *   - organized_expression_groups: organized propagandist (organized/mobile) â collects the shield for coordinated campaigns
 *   - dissident_speakers: unarmed speaker (powerless/constrained) â genuinely subsidized by the bar
 *   - harassment_and_defamation_targets: bearer of cost (powerless/trapped) â pays, cannot exit, cannot sue
 *   - targeted_identity_groups: structurally targeted groups (moderate/constrained) â pays as a class, can litigate
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_kernel__absolutist_reading, 0.38).
domain_priors:suppression_score(speech_protection_kernel__absolutist_reading, 0.4).
domain_priors:theater_ratio(speech_protection_kernel__absolutist_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_kernel__absolutist_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(speech_protection_kernel__absolutist_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(speech_protection_kernel__absolutist_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_kernel__absolutist_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(speech_protection_kernel__absolutist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_kernel__absolutist_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_kernel__absolutist_reading, "Near-Categorical Speech Protection (Absolutist Reading)").
narrative_ontology:topic_domain(speech_protection_kernel__absolutist_reading, "constitutional_law/speech_rights").

domain_priors:requires_active_enforcement(speech_protection_kernel__absolutist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_kernel__absolutist_reading, 'f941af94-108c-411a-afd9-51ebf406c045').
narrative_ontology:cs_kernel_codification('f941af94-108c-411a-afd9-51ebf406c045', fixed_text).
narrative_ontology:cs_authority_grounding('f941af94-108c-411a-afd9-51ebf406c045', lineage).
narrative_ontology:cs_interpretation_layer_present('f941af94-108c-411a-afd9-51ebf406c045').
narrative_ontology:cs_reading_relation('f941af94-108c-411a-afd9-51ebf406c045', speech_protection_kernel__harm_threshold_reading, forecloses).
narrative_ontology:cs_reading_relation('f941af94-108c-411a-afd9-51ebf406c045', speech_protection_kernel__dignity_reading, forecloses).
narrative_ontology:cs_reading_relation('f941af94-108c-411a-afd9-51ebf406c045', speech_protection_kernel__marketplace_reading, influences).
narrative_ontology:cs_reading_relation('f941af94-108c-411a-afd9-51ebf406c045', speech_protection_kernel__democratic_participation_reading, coexists_with).
narrative_ontology:cs_axiom('f941af94-108c-411a-afd9-51ebf406c045', foundational, listener_harm_is_not_a_restriction_ground).
narrative_ontology:cs_axiom_status(listener_harm_is_not_a_restriction_ground, holdable).
narrative_ontology:cs_axiom_grounding('f941af94-108c-411a-afd9-51ebf406c045', listener_harm_is_not_a_restriction_ground, deontological).
narrative_ontology:cs_axiom('f941af94-108c-411a-afd9-51ebf406c045', secondary, narrow_categorical_exclusions_are_permissible_without_harm_balancing).
narrative_ontology:cs_axiom_status(narrow_categorical_exclusions_are_permissible_without_harm_balancing, holdable).
narrative_ontology:cs_axiom_grounding('f941af94-108c-411a-afd9-51ebf406c045', narrow_categorical_exclusions_are_permissible_without_harm_balancing, conventional).
narrative_ontology:cs_reference_frame('f941af94-108c-411a-afd9-51ebf406c045', categorical_speaker_autonomy).
narrative_ontology:cs_drift_state('f941af94-108c-411a-afd9-51ebf406c045', contemporary_platform_speech_environment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f941af94-108c-411a-afd9-51ebf406c045', '').
narrative_ontology:cs_kernel_id(speech_protection_kernel__absolutist_reading, speech_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_kernel__absolutist_reading, mass_media_outlets).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__absolutist_reading, organized_expression_groups).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__absolutist_reading, dissident_speakers).
narrative_ontology:constraint_victim(speech_protection_kernel__absolutist_reading, harassment_and_defamation_targets).
narrative_ontology:constraint_victim(speech_protection_kernel__absolutist_reading, targeted_identity_groups).
narrative_ontology:constraint_vindicates(speech_protection_kernel__absolutist_reading, anti_entrenchment_principle).
narrative_ontology:constraint_vindicates(speech_protection_kernel__absolutist_reading, speaker_autonomy_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authoritative interpreter: sets the boundary by deciding which categories fall outside it and whether a harm-based justification may be weighed at all. Administers a text that names no exceptions explicitly, so every boundary is its own construction. Its members are appointed through political processes and serve for long tenure; it can revise the boundary only by overruling itself.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__absolutist_reading, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).

% Private boundary administrator: because the rule runs only against state actors, the day-to-day suppression of speech has migrated to them. They write enforceable content rules, remove material at scale, and are shielded from liability both for removing and for hosting. They can change policy or jurisdiction; their users cannot.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__absolutist_reading, platform_intermediaries, agenda_setter,
    institutional, biographical, mobile, global).

% Amplified speaker: owns distribution at scale and receives the shield without bearing the cost of the harms it publishes. Can absorb litigation that would bankrupt an individual speaker, and chooses what to amplify. Mobile across jurisdictions and business models.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__absolutist_reading, mass_media_outlets, beneficiary,
    institutional, biographical, mobile, national).

% Organized propagandist: coordinates sustained campaigns, including campaigns aimed at identified groups, and relies on the near-categorical bar to avoid liability for foreseeable consequences. Funded and able to relocate or re-form. The bar is its principal structural asset.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__absolutist_reading, organized_expression_groups, beneficiary,
    organized, biographical, mobile, national).

% Unarmed speaker: criticizes governments and majorities and depends on the same bar for survival. Has no amplification and no legal budget, and is prosecuted under the narrow exception categories far more often than amplified speakers. Can speak; cannot leave the consequences.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__absolutist_reading, dissident_speakers, beneficiary,
    powerless, immediate, constrained, national).

% Bearer of cost: pursued by coordinated campaigns, defamatory falsehoods, and threats that fall just inside the protected categories. In most cases cannot sue, cannot get the state to intervene, and cannot exit being targeted. Their remedy options collapse as the boundary widens.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__absolutist_reading, harassment_and_defamation_targets, payer,
    powerless, immediate, trapped, local).

% Structurally targeted groups: the subject of subordination speech that the near-categorical bar shields. They can organize and litigate, and some members are themselves speakers. Moving jurisdiction is costly, and private moderation is their only practical remedy channel.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__absolutist_reading, targeted_identity_groups, payer,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_protection_kernel__absolutist_reading, organized_expression_groups).
narrative_ontology:fixing_cost_class(speech_protection_kernel__absolutist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the anti-entrenchment problem: whoever holds legislative or enforcement power cannot use it to silence opponents, and speakers can predict in advance what may be said without case-by-case official judgment. It also supplies a stable public boundary around which courts, legislators, and platform operators coordinate.
% TRANSFER_FUNCTION: Moves a liability shield to speakers at large, and with it moves the cost of harmful speech from speakers onto its targets and listeners. Adjudicative authority moves from legislatures to courts, and in practice from courts to platform intermediaries.
% ABSENT_VOICES: The targets of harassment and subordination speech, and listeners with no amplification of their own. They appear in litigation as amici and through advocacy organizations, but the structure gives them no seat: the harm they report is categorically inadmissible as a reason, so their testimony enters as narrative rather than as evidence. Also absent are unrepresented prisoners and non-citizens, whose speech conditions are governed by other regimes entirely.
% DISAPPEARANCE_RATIONALE: If the near-categorical bar vanished overnight, every legislature with an incumbent majority would move within one session to restrict the speech of its opponents; platform content rules would become the only operative boundary; the appellate docket, the media business model, and the civil-liberties bar would all reorganize around a new equilibrium. What would not change is the volume of harmful speech, which today is restrained mostly by private moderation rather than by law.
% FOUNDING_PROBLEM: Governments used licensing, sedition prosecutions, and contempt powers to silence critics and consolidate power. The founding problem was how to bind the enforcer in advance, given that the enforcer is the party the rule must bind.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the licensing and sedition eras, and comparative evidence from jurisdictions with narrower protection, corroborate the entrenchment problem from outside the benefiting parties. No one outside the benefiting parties attests the extension that harm to listeners is never a ground: victims' organizations, courts in jurisdictions that permit dignity-based or harm-based restriction, and empirical work on counterspeech availability all dispute it. The absolutist reading's central premise is corroborated only by its own defenders.
narrative_ontology:disappearance_verdict(speech_protection_kernel__absolutist_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_kernel__absolutist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_kernel__absolutist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_kernel__absolutist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_kernel__absolutist_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_kernel__absolutist_reading_tests).
:- end_tests(speech_protection_kernel__absolutist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.38: substantial enough to register as real cost transferred to targets, low enough to reflect that the bar genuinely protects weak speakers as well as strong ones. Suppression is 0.40 because the arrangement suppresses an alternative (harm-based remedy) rather than speakers: the exception categories are coercively enforced, and the doctrinal structure makes listener-harm justification nearly unreachable. Accessibility collapse is 0.58, not higher, because alternatives persist outside the court (private moderation, tort, other jurisdictions). Resistance is 0.55, reflecting the live contest among the sibling readings. Theater is 0.30: the protection is functionally real, but the counterspeech and truth-discovery justifications used to defend the bar are increasingly performative where amplification is unequal. The temporal series runs on a single shared grid (0, 12, 24, 36, 48, 60, a normalized index of doctrinal development, not calendar years); extraction and theater rise as protection widens and as the practical boundary migrates to private actors, and the suppression requirement rises with the enforcement apparatus of the exception categories. All three metrics are authored at every point on that grid.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat the arrangement is a principled boundary-maintenance problem: each exception must be narrowed without swallowing the rule. From the media and organized-speaker seats it is a costless license to impose harms that others absorb. From the target seats the same structure is an enforced refusal of remedy, where the state's non-intervention is itself the coercive fact. From the platform seat the constitutional rule is largely beside the point, since the actual suppression happens below it. The engine computes these divergences from the declared power and exit data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: mass media outlets and organized expression groups collect the shield's surplus and are unharmed by the harms they impose (low directionality); dissident speakers are also beneficiaries but powerless and constrained, so the same bar genuinely subsidizes them. Victims: harassment and defamation targets are powerless and trapped (highest directionality, full target); targeted identity groups are moderate with constrained exit (high but below the trapped targets). The court administers without collecting, and platform intermediaries collect de facto enforcement authority while formally being neither. The asymmetry that matters is not beneficiary versus victim in the abstract but amplification: the same rule distributes protection in proportion to the capacity to be heard.
 *
 * MANDATROPHY ANALYSIS:
 *   The tangled_rope classification prevents two symmetric misreadings. Read as pure coordination, the bar looks like a public good with no losers, which the target seats falsify. Read as pure extraction, the bar looks like a shield for the powerful, which the dissident-speaker seat falsifies: the powerless speaker's protection is not incidental. The R5 genealogy is authored as contested rather than dead: the entrenchment problem the rule was built for is still live and externally corroborated, while the extension to 'harm is never a ground' is attested only by the reading's own defenders. That mismatch (contested status, world_rearranges verdict) is recorded rather than resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_boundary_location,
    'Where does the speech_protection_kernel place the boundary of protection, given that sibling readings locate it in harm, dignity, truth-discovery, or democratic participation?',
    'Compare the readings'' structural outputs as separate constraint stories: each has its own extractiveness, beneficiary/victim set, and computed type. The disagreement is located in whether harm to listeners can justify restriction and whether protection is conditional at all.',
    'If the boundary is located in harm (harm_threshold_reading), the victims become beneficiaries of the rule and the structure reclassifies toward a conditional regime; if located in autonomy (this reading), the victims bear the cost and the rule stays unconditional.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_boundary_location, conceptual, 'Committer structure: this is one reading of the speech_protection_kernel; the readings differ on the location of the protective boundary.').

omega_variable(
    counterspeech_and_remedy_availability,
    'Are the non-restrictive remedies this reading relies on (counterspeech, tort suits, platform moderation, education) actually available to those harmed by protected speech?',
    'Measure amplification asymmetry, the cost of defamation litigation, and the fraction of reported harassment that any remedy reaches; replicate across jurisdictions with and without harm-based restriction.',
    'If remedies are unavailable to most targets, the ''harm is not grounds'' rule is not costless in the way the reading asserts and the measured extraction understates the transfer; if remedies are broadly available, the extraction is better read as coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(counterspeech_and_remedy_availability, empirical, 'Whether the alternatives to restriction that the reading relies on are real or performative.').

omega_variable(
    selective_enforcement_of_exceptions,
    'Are the narrow categorical exclusions (incitement, true threats, fighting words, obscenity) applied without regard to the speaker''s power or viewpoint?',
    'Audit prosecution and sentencing data in the exception categories against the speaker''s resources, ideology, and group membership, and compare with the amplification of the speech that goes unremedied.',
    'If enforcement is selective, the effective protection is not near-categorical but contingent on power, and the reading''s premise holds only nominally; the constraint would then compute as extractive for powerless speakers as well.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selective_enforcement_of_exceptions, empirical, 'Whether the exception categories distribute protection neutrally.').

omega_variable(
    private_moderation_displacement,
    'Has the practical boundary of speech protection migrated to platform intermediaries, leaving the constitutional rule governing a shrinking share of actual suppression?',
    'Compare the volume of state-imposed speech restrictions with private removals, and examine whether platform policy tracks the constitutional categories or replaces them.',
    'If most suppression is private, the reading describes the state''s relationship to speech accurately but not the speaker''s actual condition, and the effective beneficiaries shift from speakers to intermediaries.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(private_moderation_displacement, empirical, 'Whether the state-action boundary makes the protection nominal in practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_kernel__absolutist_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_kernel__absolutist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(spee_tr_t12, speech_protection_kernel__absolutist_reading, theater_ratio, 12, 0.17).
narrative_ontology:measurement(spee_tr_t24, speech_protection_kernel__absolutist_reading, theater_ratio, 24, 0.21).
narrative_ontology:measurement(spee_tr_t36, speech_protection_kernel__absolutist_reading, theater_ratio, 36, 0.25).
narrative_ontology:measurement(spee_tr_t48, speech_protection_kernel__absolutist_reading, theater_ratio, 48, 0.28).
narrative_ontology:measurement(spee_tr_t60, speech_protection_kernel__absolutist_reading, theater_ratio, 60, 0.3).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_kernel__absolutist_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(spee_be_t12, speech_protection_kernel__absolutist_reading, base_extractiveness, 12, 0.26).
narrative_ontology:measurement(spee_be_t24, speech_protection_kernel__absolutist_reading, base_extractiveness, 24, 0.29).
narrative_ontology:measurement(spee_be_t36, speech_protection_kernel__absolutist_reading, base_extractiveness, 36, 0.32).
narrative_ontology:measurement(spee_be_t48, speech_protection_kernel__absolutist_reading, base_extractiveness, 48, 0.35).
narrative_ontology:measurement(spee_be_t60, speech_protection_kernel__absolutist_reading, base_extractiveness, 60, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(spee_su_t0, speech_protection_kernel__absolutist_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(spee_su_t12, speech_protection_kernel__absolutist_reading, suppression_requirement, 12, 0.33).
narrative_ontology:measurement(spee_su_t24, speech_protection_kernel__absolutist_reading, suppression_requirement, 24, 0.35).
narrative_ontology:measurement(spee_su_t36, speech_protection_kernel__absolutist_reading, suppression_requirement, 36, 0.37).
narrative_ontology:measurement(spee_su_t48, speech_protection_kernel__absolutist_reading, suppression_requirement, 48, 0.4).
narrative_ontology:measurement(spee_su_t60, speech_protection_kernel__absolutist_reading, suppression_requirement, 60, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_kernel__absolutist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_kernel__absolutist_reading, speech_protection_kernel__harm_threshold_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__absolutist_reading, speech_protection_kernel__dignity_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__absolutist_reading, speech_protection_kernel__marketplace_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__absolutist_reading, speech_protection_kernel__democratic_participation_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the label 'speech protection' conflates structurally distinct claims whose extractiveness differs by a wide margin, so the kernel is decomposed into five readings. This reading (absolutist) locates the boundary in speaker autonomy and treats listener harm as categorically inadmissible. The harm_threshold and dignity readings make protection conditional on exactly what this reading refuses to weigh. The marketplace and democratic_participation readings are justifying theories that this reading renders unavailable as grounds for restriction. Each is a separate constraint with its own extractiveness, beneficiary/victim set, and type; they are linked rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
