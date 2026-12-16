% ============================================================================
% CONSTRAINT STORY: speech_protection_kernel__dignity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_kernel__dignity_reading, []).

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
 *   constraint_id: speech_protection_kernel__dignity_reading
 *   human_readable: Speech Protection Conditioned on Equal Dignity (Dignity Reading)
 *   domain: constitutional_law/political_philosophy/communication_rights
 *
 * SUMMARY:
 *   This story is the dignity reading of speech protection: expression is
 *   protected by default, but protection is withdrawn where the expression
 *   functions as structural subordination of a target group. The reading
 *   treats group harm as distinct from individual offense, leaves hate speech
 *   and group libel outside the protected category, and makes protection
 *   conditional on the maintenance of equal dignity. The constraint is
 *   authored as one clean reading with one extraction value and one
 *   beneficiary/victim structure; the kernel contest is routed to omega
 *   variables and to reading relations rather than folded into the
 *   classification. The claimed type is tangled_rope: the dignity condition
 *   does real coordination work (a shared public standard for equal standing
 *   in discourse) while imposing asymmetric costs (speakers restricted,
 *   platforms conscripted as enforcers, adjudicators empowered to define
 *   'subordination'). Metrics are authored independently of the claim:
 *   extraction and suppression are substantial rather than negligible, and
 *   the measurement series tracks the doctrine's expansion from courtroom
 *   enforcement into platform moderation.
 *
 * KEY AGENTS:
 *   - constitutional_courts: agenda setter (institutional/constrained) â interprets and applies the dignity condition
 *   - subordinated_minority_groups: declared beneficiary (moderate/constrained) â protected from group subordination
 *   - majority_faith_communities: beneficiary in operation (powerful/arbitrage) â the same vocabulary shields dominant sensibilities
 *   - sanctioned_speakers: payer (moderate/constrained) â bear prosecution, fines, injunctions, removal
 *   - platforms_and_publishers: payer (institutional/constrained) â convert an open legal standard into moderation at scale
 *   - counterpublic_dissident_speakers: payer with beneficiary exposure (powerless/trapped) â protected as group members, prosecuted as speakers
 *   - listening_public: excluded (moderate/constrained) â the audience whose access is decided for it
 *   - international_human_rights_bodies: analytical observer (institutional/analytical) â treaty monitoring of necessity and proportionality
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_kernel__dignity_reading, 0.58).
domain_priors:suppression_score(speech_protection_kernel__dignity_reading, 0.62).
domain_priors:theater_ratio(speech_protection_kernel__dignity_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_kernel__dignity_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(speech_protection_kernel__dignity_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(speech_protection_kernel__dignity_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_kernel__dignity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(speech_protection_kernel__dignity_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_kernel__dignity_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_kernel__dignity_reading, "Speech Protection Conditioned on Equal Dignity (Dignity Reading)").
narrative_ontology:topic_domain(speech_protection_kernel__dignity_reading, "constitutional_law/political_philosophy/communication_rights").

domain_priors:requires_active_enforcement(speech_protection_kernel__dignity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_kernel__dignity_reading, '51b5dd7c-d2e8-4800-9800-b614c581dbe3').
narrative_ontology:cs_kernel_codification('51b5dd7c-d2e8-4800-9800-b614c581dbe3', fixed_text).
narrative_ontology:cs_authority_grounding('51b5dd7c-d2e8-4800-9800-b614c581dbe3', lineage).
narrative_ontology:cs_interpretation_layer_present('51b5dd7c-d2e8-4800-9800-b614c581dbe3').
narrative_ontology:cs_reading_relation('51b5dd7c-d2e8-4800-9800-b614c581dbe3', speech_protection_kernel__absolutist_reading, forecloses).
narrative_ontology:cs_reading_relation('51b5dd7c-d2e8-4800-9800-b614c581dbe3', speech_protection_kernel__harm_threshold_reading, influences).
narrative_ontology:cs_reading_relation('51b5dd7c-d2e8-4800-9800-b614c581dbe3', speech_protection_kernel__marketplace_reading, coexists_with).
narrative_ontology:cs_reading_relation('51b5dd7c-d2e8-4800-9800-b614c581dbe3', speech_protection_kernel__democratic_participation_reading, influences).
narrative_ontology:cs_axiom('51b5dd7c-d2e8-4800-9800-b614c581dbe3', foundational, equal_dignity_conditions_expression_protection).
narrative_ontology:cs_axiom_status(equal_dignity_conditions_expression_protection, holdable).
narrative_ontology:cs_axiom_grounding('51b5dd7c-d2e8-4800-9800-b614c581dbe3', equal_dignity_conditions_expression_protection, deontological).
narrative_ontology:cs_axiom('51b5dd7c-d2e8-4800-9800-b614c581dbe3', foundational, group_subordination_is_structural_harm).
narrative_ontology:cs_axiom_status(group_subordination_is_structural_harm, holdable).
narrative_ontology:cs_axiom_grounding('51b5dd7c-d2e8-4800-9800-b614c581dbe3', group_subordination_is_structural_harm, empirically_contingent).
narrative_ontology:cs_reference_frame('51b5dd7c-d2e8-4800-9800-b614c581dbe3', equal_dignity_constitutional_order).
narrative_ontology:cs_drift_state('51b5dd7c-d2e8-4800-9800-b614c581dbe3', platform_era_discourse, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('51b5dd7c-d2e8-4800-9800-b614c581dbe3', '').
narrative_ontology:cs_kernel_id(speech_protection_kernel__dignity_reading, speech_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_kernel__dignity_reading, subordinated_minority_groups).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__dignity_reading, majority_faith_communities).
narrative_ontology:constraint_victim(speech_protection_kernel__dignity_reading, sanctioned_speakers).
narrative_ontology:constraint_victim(speech_protection_kernel__dignity_reading, platforms_and_publishers).
narrative_ontology:constraint_victim(speech_protection_kernel__dignity_reading, counterpublic_dissident_speakers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__dignity_reading, counterpublic_dissident_speakers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret and apply the dignity condition in speech cases: they decide whether an expression stays protected or falls outside protection because it functions as subordination. They are bound by constitutional text and prior doctrine, but they hold effective discretion over the operative meaning of 'subordination' and 'dignity'. Their decisions set the risk faced by speakers, platforms, and target groups alike, and their institutional authority grows with each definitional move.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% The declared objects of protection: groups whose members are targets of group libel, dehumanizing propaganda, and status attacks. They can invoke the doctrine as complainants, civil parties, or through advocacy organizations, and they gain when subordinating expression is removed from public circulation. They cannot exit the public sphere in which the subordination occurs, and they depend on courts and platforms to give the protection effect.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, subordinated_minority_groups, beneficiary,
    moderate, biographical, constrained, national).

% Dominant religious and cultural constituencies whose sensibilities are also shielded by the dignity vocabulary: blasphemy, insult-to-religion, and decency enforcement ride the same constitutional language that protects minorities. They do not administer the doctrine, but they have political access to legislatures and courts that minorities lack, and they can shift the operative meaning of 'dignity' toward offense to their own traditions. They benefit without bearing enforcement costs.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, majority_faith_communities, beneficiary,
    powerful, generational, arbitrage, national).

% Individuals and small organizations prosecuted or sued for expression found to subordinate a group: they face fines, injunctions, criminal liability, and platform removal. They can contest the finding and sometimes win, speak less, or move the speech to less visible channels, but they cannot both keep the speech and keep the protection. The costs fall on them, while the definition of their offense is supplied by institutions they did not choose.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, sanctioned_speakers, payer,
    moderate, biographical, constrained, national).

% Carry the dignity standard into day-to-day moderation: they must decide, at scale and before any court does, which posts subordinate a group, and they face liability, advertiser pressure, and regulatory action if they get it wrong in either direction. They gain legal certainty from the standard but bear its compliance costs and internalize its indeterminacy as moderation labor spread unevenly across languages and communities.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, platforms_and_publishers, payer,
    institutional, biographical, constrained, global).

% Queer, anti-racist, atheist, and anti-majoritarian speakers who are simultaneously members of protected groups and recurring defendants under dignity, blasphemy, and decency enforcement. They are protected in principle as targets of subordination and restricted in practice when their speech offends sensibilities the same vocabulary shields. They cannot exit the public sphere and usually lack the resources to litigate, so they adjust what they say.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, counterpublic_dissident_speakers, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(speech_protection_kernel__dignity_reading, counterpublic_dissident_speakers, beneficiary).

% The audience whose access to ideas is narrowed when expression is removed. It is not a party to the adjudication, is represented at best by the state, and is told by the doctrine what it may hear for its own protection. It would have an interest to assert in hearing the speech before it is suppressed, but it has no seat where subordination is defined.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, listening_public, excluded,
    moderate, biographical, constrained, national).

% Treaty bodies and rapporteurs monitoring whether speech restrictions are necessary and proportionate. They issue general comments and country reviews, take no direct part in domestic enforcement, and hold no stake beyond their analytical mandate. Their assessments feed back into how courts justify the dignity condition.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__dignity_reading, international_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_protection_kernel__dignity_reading, diffuse).
narrative_ontology:fixing_cost_class(speech_protection_kernel__dignity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies one public standard for when expression loses protection, so that speakers, platforms, courts, and audiences do not each adjudicate offensiveness privately. It addresses the collective problem of sustaining a public sphere in which members of all groups can participate without being driven out by status attacks.
% TRANSFER_FUNCTION: Moves expressive opportunity and legal risk: speech and legal exposure from sanctioned and chilled speakers to the state and to courts (fines, injunctions, removal), protection and status recognition to target groups, definitional authority to adjudicators, and compliance labor to platforms.
% ABSENT_VOICES: The listening public, whose access to ideas is narrowed, is not a party. Members of target groups who oppose the protection are not represented when 'the target group' is heard. Counterpublic speakers who will be caught by the doctrine's over-breadth are usually absent from the cases that define it. The absolutist objection is argued mainly in scholarship and dissent.
% DISAPPEARANCE_RATIONALE: If the dignity condition vanished overnight, courts would fall back to harm-threshold or marketplace tests, platforms would lose the legal signal that shapes moderation, target groups would lose standing-based protection, and the majority constituencies that use the dignity vocabulary would lose their principal constitutional vehicle. The speech environment would reorganize around different limiting conditions within months.
% FOUNDING_PROBLEM: Constitutional orders after the mid-twentieth century faced the problem that formal free-expression guarantees coexisted with group defamation and dehumanizing propaganda that had been instrumental in exclusion and genocide. The dignity condition was meant to reconcile equal citizenship with expressive freedom by withdrawing protection from expression that subordinates.
% FOUNDING_PROBLEM_CORROBORATION: Courts and organized target groups attest the problem is live, citing antisemitic, anti-Muslim, and anti-queer harassment and genocidal propaganda in digital distribution. Speech-advocacy scholars and platform operators attest that the problem is substantially addressed by counterspeech and that the dignity condition now serves other interests (blasphemy protection, incumbent legitimacy). Comparative prosecution data from outside the benefiting parties supplies the strongest evidence either way: in several dignity jurisdictions a large share of enforcement falls on minorities and dissidents rather than on majoritarian hate.
narrative_ontology:disappearance_verdict(speech_protection_kernel__dignity_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_kernel__dignity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_kernel__dignity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_kernel__dignity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_kernel__dignity_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_kernel__dignity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(speech_protection_kernel__dignity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(speech_protection_kernel__dignity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extraction (0.58) is substantial rather than negligible: the dignity condition withdraws protection, imposes sanctions, and conscripts platforms, and its central term ('subordination') is indeterminate enough that costs fall unevenly on speakers who cannot afford to contest findings. Suppression (0.62) is higher than extraction because persistence depends on coercive enforcement (criminal and civil liability, removal) rather than on participants' preference. Theater (0.35) is moderate: a meaningful share of enforcement vindicates majoritarian sensibilities (blasphemy, decency, insult) rather than the subordination of the powerless, but the protective function is not mostly performative. Accessibility collapse (0.45) is moderate because alternatives persist: other readings of the same text, other jurisdictions, private communication, and counterspeech. Resistance (0.70) is high: speech advocates, defendants, and platforms actively contest the doctrine, and comparative variation shows it is not a natural limit. The measurement series share one time grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every sampled point; the rising trajectories track enforcement capacity moving from courtroom-only application into platform moderation, with suppression hardening slightly faster than extraction as procedural enforcement expands.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the constitutional court's seat the doctrine is a balancing structure it administers and that confers definitional authority. From the target group's seat it is an incomplete shield whose effect depends on which adjudicator hears the case. From the defendant's seat it is a speech trap: the finding of subordination is made after the speech and by the institution the speaker is accused of offending. From the platform's seat it is an unfunded mandate converting an open standard into moderation decisions at scale. From the majority faith community's seat the same vocabulary protects its own sensibilities. From the counterpublic speaker's seat the doctrine is double-edged: protection as a group member, exposure as a speaker. The engine computes each seat's classification from the structural data; the readings are not averaged.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary/victim declarations drive directionality. Subordinated minority groups and majority faith communities are declared beneficiaries, so they sit toward the beneficiary end even though their power differs sharply: the minority group's benefit is conditional on adjudication it does not control, while the majority's is available through ordinary political channels. Sanctioned speakers and platforms are declared victims (payers), so they sit toward the target end: they bear sanctions and compliance costs. Counterpublic dissident speakers are declared victims but are also members of protected groups; derivation from victim status alone would place them near full target, overstating it, so the powerless atom is overridden to 0.65 to reflect the double exposure. Courts are agenda setters, neither declared beneficiary nor victim: they do not collect the extraction, but they accrue definitional authority, which the commentary records without folding it into the base metric.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the dignity condition is coordination with extraction riding on it, or extraction with a coordination story as cover. It is neither pure form: the standard does coordinate (it gives speakers, platforms, and courts one test instead of many private ones, and it protects equal standing in the public sphere), and it does extract asymmetrically (speakers bear sanctions, platforms bear compliance labor, adjudicators gain discretion, and the indeterminacy of 'subordination' lets the vocabulary be turned against the groups it names). The claimed type is tangled_rope for that reason. The R5 genealogy is deliberately not the zombie pattern: the founding problem is contested, not dead, and the disappearance verdict is world_rearranges, so the dead-plus-rearranges mismatch does not apply. The mandate has not outlived its function; the dispute is whether the function is still served by this instrument.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the dignity reading and its sibling readings located structurally?',
    'Compile the sibling readings of speech_protection_kernel and compare their beneficiary/victim sets and conditionality structure against this story''s; the disagreement localizes to whether protection is conditional and which harm counts as cognizable.',
    'If the readings differ only in stated justification while sharing the same beneficiary/victim structure, the kernel contest is rhetorical rather than structural and the readings should not be treated as distinct constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of speech_protection_kernel; the location of inter-reading disagreement is not settled by this file alone.').

omega_variable(
    group_harm_measurability,
    'Can structural subordination of a group be measured independently of the adjudicator''s cultural standpoint?',
    'Comparative analysis of dignity-prosecution outcomes across groups and jurisdictions holding the statutory text constant; inter-coder study of judicial subordination findings.',
    'If subordination cannot be assessed independently, the condition is an indeterminacy engine whose extraction falls on whichever speakers the adjudicator disfavors, and the effective beneficiary set inverts away from subordinated groups.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(group_harm_measurability, empirical, 'Indeterminacy of the subordination test.').

omega_variable(
    dignity_vocabulary_capture,
    'In operation, does the dignity vocabulary protect subordinated groups or dominant sensibilities?',
    'Prosecution and takedown statistics by defendant group and complainant group across dignity jurisdictions, including blasphemy and lese-majeste enforcement records.',
    'If dominant sensibilities capture the vocabulary, the declared beneficiary structure is inverted in practice and the constraint''s effective extraction from powerless speakers is much higher than the base metric shows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dignity_vocabulary_capture, empirical, 'Capture risk in the application of dignity norms.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_kernel__dignity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_kernel__dignity_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(spee_tr_t6, speech_protection_kernel__dignity_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(spee_tr_t12, speech_protection_kernel__dignity_reading, theater_ratio, 12, 0.27).
narrative_ontology:measurement(spee_tr_t18, speech_protection_kernel__dignity_reading, theater_ratio, 18, 0.3).
narrative_ontology:measurement(spee_tr_t24, speech_protection_kernel__dignity_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(spee_tr_t30, speech_protection_kernel__dignity_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_kernel__dignity_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(spee_be_t6, speech_protection_kernel__dignity_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(spee_be_t12, speech_protection_kernel__dignity_reading, base_extractiveness, 12, 0.48).
narrative_ontology:measurement(spee_be_t18, speech_protection_kernel__dignity_reading, base_extractiveness, 18, 0.52).
narrative_ontology:measurement(spee_be_t24, speech_protection_kernel__dignity_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(spee_be_t30, speech_protection_kernel__dignity_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(spee_su_t0, speech_protection_kernel__dignity_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(spee_su_t6, speech_protection_kernel__dignity_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(spee_su_t12, speech_protection_kernel__dignity_reading, suppression_requirement, 12, 0.53).
narrative_ontology:measurement(spee_su_t18, speech_protection_kernel__dignity_reading, suppression_requirement, 18, 0.57).
narrative_ontology:measurement(spee_su_t24, speech_protection_kernel__dignity_reading, suppression_requirement, 24, 0.6).
narrative_ontology:measurement(spee_su_t30, speech_protection_kernel__dignity_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_kernel__dignity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_kernel__dignity_reading, speech_protection_kernel__harm_threshold_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__dignity_reading, speech_protection_kernel__democratic_participation_reading).

% DUAL FORMULATION NOTE:
% The speech_protection_kernel decomposes into readings that share a kernel (expression is protected) but differ in the limiting condition. This dignity reading influences the harm_threshold reading by pushing harm from individual victims to group status, and influences the democratic_participation reading by contesting what counts as participatory speech. It forecloses the absolutist reading, which denies any listener-harm basis for restriction.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(speech_protection_kernel__dignity_reading, powerless, 0.65).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
