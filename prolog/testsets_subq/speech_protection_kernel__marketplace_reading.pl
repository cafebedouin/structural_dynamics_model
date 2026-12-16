% ============================================================================
% CONSTRAINT STORY: speech_protection_kernel__marketplace_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_kernel__marketplace_reading, []).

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
 *   constraint_id: speech_protection_kernel__marketplace_reading
 *   human_readable: Speech Protection as Epistemic Marketplace (Marketplace-of-Ideas Reading)
 *   domain: constitutional_law/political_philosophy/communication_rights
 *
 * SUMMARY:
 *   The marketplace reading holds that expression is protected because open
 *   contestation is the most reliable process for discovering truth: false or
 *   harmful speech is answered with more speech, and content-based
 *   restriction is rejected because it substitutes the state's judgment for
 *   the epistemic process. The standing arrangement the story is about is the
 *   constitutional speech-protection regime as it actually operates - courts
 *   reciting the marketplace justification while drawing categorical
 *   exceptions, assuming counter-speech is available, and leaving the
 *   amplification infrastructure that determines who is actually heard in
 *   private hands outside the doctrine's reach. Assessed by this reading's
 *   own lights, the arrangement performs genuine epistemic coordination and
 *   also distributes its costs asymmetrically: the people who bear the harm
 *   are rarely the people who can mount the answering speech. The authored
 *   metrics record that asymmetry without importing the conclusion that
 *   restriction would be better; the reading's own remedy is more speech, and
 *   the story measures how available that remedy actually is.
 *
 * KEY AGENTS:
 *   - courts_and_constitutional_interpreters: agenda setter (institutional/constrained) - administers the doctrine and is bound by it
 *   - platform_amplification_intermediaries: agenda setter and beneficiary (institutional/mobile) - controls actual distribution and collects its attention
 *   - well_resourced_speakers: beneficiary (powerful/arbitrage) - reach and litigation capacity available
 *   - listening_public: beneficiary (organized/constrained) - receives diffuse epistemic benefit and diffuse cost
 *   - marginalized_speakers: payer (powerless/constrained) - formally protected, practically unheard
 *   - targets_of_harmful_speech: payer (powerless/trapped) - bears the harm and cannot mount the remedy
 *   - deplatformed_speakers: excluded (moderate/constrained) - removed outside the constitutional frame
 *   - content_regulating_legislatures: agenda setter (institutional/constrained) - enacts restrictions the courts reverse
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_kernel__marketplace_reading, 0.42).
domain_priors:suppression_score(speech_protection_kernel__marketplace_reading, 0.28).
domain_priors:theater_ratio(speech_protection_kernel__marketplace_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_kernel__marketplace_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(speech_protection_kernel__marketplace_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(speech_protection_kernel__marketplace_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_kernel__marketplace_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(speech_protection_kernel__marketplace_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_kernel__marketplace_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_kernel__marketplace_reading, "Speech Protection as Epistemic Marketplace (Marketplace-of-Ideas Reading)").
narrative_ontology:topic_domain(speech_protection_kernel__marketplace_reading, "constitutional_law/political_philosophy/communication_rights").

domain_priors:requires_active_enforcement(speech_protection_kernel__marketplace_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_kernel__marketplace_reading, '7c5ba779-d2ac-4b37-b9e3-688ecc98c086').
narrative_ontology:cs_kernel_codification('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', fixed_text).
narrative_ontology:cs_authority_grounding('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', lineage).
narrative_ontology:cs_interpretation_layer_present('7c5ba779-d2ac-4b37-b9e3-688ecc98c086').
narrative_ontology:cs_reading_relation('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', speech_protection_kernel__absolutist_reading, coexists_with).
narrative_ontology:cs_reading_relation('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', speech_protection_kernel__democratic_participation_reading, coexists_with).
narrative_ontology:cs_reading_relation('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', speech_protection_kernel__dignity_reading, coexists_with).
narrative_ontology:cs_reading_relation('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', speech_protection_kernel__harm_threshold_reading, influences).
narrative_ontology:cs_axiom('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', foundational, truth_emerges_from_open_contestation).
narrative_ontology:cs_axiom_status(truth_emerges_from_open_contestation, holdable).
narrative_ontology:cs_axiom_grounding('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', truth_emerges_from_open_contestation, instrumental).
narrative_ontology:cs_axiom('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', secondary, content_based_restriction_distorts_truth_discovery).
narrative_ontology:cs_axiom_status(content_based_restriction_distorts_truth_discovery, holdable).
narrative_ontology:cs_axiom_grounding('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', content_based_restriction_distorts_truth_discovery, empirically_contingent).
narrative_ontology:cs_reference_frame('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', open_epistemic_contestation).
narrative_ontology:cs_drift_state('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', platform_amplification_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7c5ba779-d2ac-4b37-b9e3-688ecc98c086', '').
narrative_ontology:cs_kernel_id(speech_protection_kernel__marketplace_reading, speech_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_kernel__marketplace_reading, well_resourced_speakers).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__marketplace_reading, listening_public).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__marketplace_reading, platform_amplification_intermediaries).
narrative_ontology:constraint_victim(speech_protection_kernel__marketplace_reading, marginalized_speakers).
narrative_ontology:constraint_victim(speech_protection_kernel__marketplace_reading, targets_of_harmful_speech).
narrative_ontology:constraint_vindicates(speech_protection_kernel__marketplace_reading, marketplace_of_ideas_doctrine).
narrative_ontology:constraint_vindicates(speech_protection_kernel__marketplace_reading, counter_speech_remedy_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Apply the inherited text and its doctrinal gloss to every challenge: they decide which expression is protected, which categories are exempt, and how readily counter-speech may be assumed available. Their authority depends on continuity with the founding text, so they recite the marketplace justification even as the exceptions accumulate. They can reshape the doctrine only incrementally and within what a majority will accept; the text and the precedent bind them as much as they bind others.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, courts_and_constitutional_interpreters, agenda_setter,
    institutional, generational, constrained, national).

% Operate the actual distribution channels through which nearly all expression reaches an audience: ranking, recommending, and moderating at a scale no court reviews. Constitutional speech protection does not bind them as private actors, so they hold the amplification decisions the doctrine treats as neutral. They collect the attention that open expression generates, including the attention generated by harmful expression, and can relocate jurisdictionally when a rule becomes costly.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, platform_amplification_intermediaries, agenda_setter,
    institutional, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(speech_protection_kernel__marketplace_reading, platform_amplification_intermediaries, beneficiary).

% Media organizations, wealthy individuals, and institutional communicators who reach large audiences and can litigate to defend that reach. The open regime gives them access to the public at a scale unavailable to others; they are also the parties most often defending against liability when their expression harms someone, which they can absorb or contest in court. Exit is easy: they can change forum, hire counsel, or buy distribution.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, well_resourced_speakers, beneficiary,
    powerful, biographical, arbitrage, national).

% Receives the collective epistemic good the reading promises: open claims, public contestation, and the possibility of correcting error without asking the state's permission. Also absorbs the noise, manipulation, and misinformation that the same openness admits, without a practical exit from the information environment. Its benefit is real and diffuse; its costs are equally diffuse.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, listening_public, beneficiary,
    organized, biographical, constrained, national).

% Hold formal protection equal to anyone's but reach audiences only marginally. Their expression is drowned out in the same open field that protects it, and they bear the costs of concentrated amplification without sharing its benefits. Exit means speaking into an ever smaller space or not speaking publicly at all.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, marginalized_speakers, payer,
    powerless, biographical, constrained, national).

% Bear harassment, defamation, group vilification, and the spillover of coordinated campaigns. They are told the remedy is more speech, although they lack the amplification to mount it. Their practical options are withdrawal from public life, individual litigation at their own expense, or endurance; the harm follows them out of the public square.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, targets_of_harmful_speech, payer,
    powerless, biographical, trapped, local).

% Removed or throttled by private intermediaries rather than by the state. Because the constitutional protection runs only to state action, their exclusion never enters the doctrinal conversation. They would argue that the open forum is now privately administered, but they have no seat in the court's frame and no standing to raise it there.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, deplatformed_speakers, excluded,
    moderate, biographical, constrained, global).

% Enact speech restrictions for stated public interests - defamation, incitement, child protection, election integrity - and are repeatedly reversed by courts applying the presumption against content discrimination. They experience the doctrine as a limit on democratic authority; the courts experience their statutes as the recurring test of whether the protection holds. They can legislate again after each reversal, but cannot bind the courts.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__marketplace_reading, content_regulating_legislatures, agenda_setter,
    institutional, generational, constrained, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared epistemic process: claims are publicly testable rather than settled by the state's declaration, so error can be corrected without making the sovereign the arbiter of truth.
% TRANSFER_FUNCTION: Transfers the burden of justification from speaker to state - the government must justify restriction rather than the speaker justify expression. Indirectly transfers audience attention and credibility toward those with the resources to be heard, and transfers the costs of harmful expression onto its targets.
% ABSENT_VOICES: Deplatformed speakers, removed by private intermediaries outside the constitutional frame, and the targets of harmful speech whose practical inability to answer is not represented in the doctrinal assumption that counter-speech is available.
% DISAPPEARANCE_RATIONALE: With the protection gone, publication would require the state's leave; courts, legislators, platforms, and speakers would reorganize around licensing and prior restraint, and the epistemic process the reading names would be replaced by the state's say-so. The private amplification structure would survive and probably grow more important, so the rearrangement would not be a return to an imagined open square.
% FOUNDING_PROBLEM: The state claimed authority to determine which expression was true or permissible; censorship made error uncorrectable and dissent punishable.
% FOUNDING_PROBLEM_CORROBORATION: Content-regulating legislatures corroborate liveness from outside the beneficiary set by continuing to enact restrictions (defamation, incitement, child protection, election integrity) that courts must then reverse. Platform-era critics and the deplatformed corroborate the rival view that the operative gatekeeping has migrated to private infrastructure the doctrine does not reach. No beneficiary attests that the founding problem is dead; the dispute is over where it now lives.
narrative_ontology:disappearance_verdict(speech_protection_kernel__marketplace_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_kernel__marketplace_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_kernel__marketplace_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_kernel__marketplace_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_kernel__marketplace_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_kernel__marketplace_reading_tests).
:- end_tests(speech_protection_kernel__marketplace_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) rather than low: the arrangement is not primarily a rent scheme - it coordinates - but the costs of open speech fall on parties who cannot answer them, and the benefit accrues disproportionately to those with amplification. Suppression is low (0.28): the constraint is itself anti-suppressive, and what coercive force remains is content-neutral time/place/manner enforcement plus private moderation outside the doctrine. Theater is 0.35: the marketplace justification is recited more consistently than it is operationalized, since the categorical exceptions (incitement, obscenity, fraud, defamation) and the equal-counter-speech assumption are doctrinal constructions that have accumulated over the interval. Accessibility collapse is 0.45 - speakers can exit the public sphere or speak to smaller audiences, but effective contestation collapses once the amplification structure is understood. Resistance is 0.52 - the doctrine is contested from both directions, by harm-based regulators and by absolutists. Both tracked metrics run on one shared grid (0, 10, ..., 60) so no metric's end-state value is substituted at earlier time points; the trajectory shows gradual extraction accumulation as the public square migrated onto privately governed infrastructure. The claimed type and the metrics are authored independently: tangled_rope is the structural claim (genuine coordination plus asymmetric extraction requiring active enforcement), and the metric values are what I believe descriptively true regardless of which type the engine computes.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' seat the arrangement is epistemic coordination that must be defended against both state and private encroachment; from the platforms' seat it is an open field whose attention they monetize; from the targets' seat it is enforced exposure with a remedy they cannot reach; from the deplatformed seat it is a protection that does not run to their case at all. The engine computes these per-seat classifications from role, power, and exit; the authored claim does not adjudicate the divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   Courts hold the agenda-setter seat but are constrained by text and precedent, so their directionality is near symmetric: they administer the doctrine and are administered by it. Platforms also hold agenda power over actual distribution, but they collect the attention the open field generates and can relocate jurisdictionally - directionality toward the beneficiary end despite the agenda role. Well-resourced speakers are full beneficiaries: amplification is available and exit is arbitrage-grade. The listening public is a beneficiary carrying diffuse costs. Marginalized speakers and targets of harmful speech are the targets: they pay without the means to answer, and targets are more trapped than marginalized speakers because the harm follows them out of public life. Deplatformed speakers are excluded rather than targeted - the protection does not reach their exclusion, which is why the seat is structurally silent rather than opposed.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - the state's monopoly on deciding what may be said - has not died: legislatures continue to enact restrictions and courts continue to reverse them. What has attenuated is the marketplace's implicit premise that reach is roughly equal, since the operative gatekeeping has migrated to private intermediaries. This is not a resolved mandate: the coordination function persists and is actively maintained. It is a partial displacement of the function's locus, which is why the founding-problem status is authored as contested rather than dead, and why the disappearance verdict remains world_rearranges: the protection is load-bearing even where its remedy is unequal.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of speech_protection_kernel: where exactly do the declared readings disagree, and what would change if the kernel were read otherwise?',
    'Compare the readings'' structural outputs on the same standing arrangement: the marketplace_reading grounds protection in collective epistemic benefit and rejects content-based restriction; the absolutist_reading treats protection as near-categorical and denies listener harm as grounds; the democratic_participation_reading grounds it in self-governance; the dignity_reading conditions it on non-subordination; the harm_threshold_reading conditions it on demonstrable absence of harm. The disagreement is located at the ground of protection and the admissibility of harm as a restriction basis.',
    'If the kernel is better read by the harm_threshold or dignity reading, the same standing arrangement authors a higher extractiveness (the costs borne by targets count as extraction rather than as self-correcting noise) and a different victim set. Under the marketplace reading those costs are real but remediable by more speech.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: ground of protection and admissibility of harm.').

omega_variable(
    marketplace_correction_efficacy,
    'Does more speech actually correct false or harmful speech, or does repetition strengthen it?',
    'Field and laboratory evidence on counter-speech and correction: continued-influence effects, backfire conditions, debunking efficacy, and platform-level natural experiments.',
    'If correction systematically fails, the reading''s foundational empirical premise weakens and the epistemic justification for rejecting content-based restriction loses force - the arrangement would drift toward the harm_threshold reading''s structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marketplace_correction_efficacy, empirical, 'Whether counter-speech is an effective remedy.').

omega_variable(
    amplification_asymmetry,
    'Is the counter-speech remedy equally available to all speakers, or does unequal amplification make ''more speech'' illusory for the powerless?',
    'Measure audience reach as a function of speaker resources; compare the reach of targets'' rebuttals to the reach of the original harmful speech.',
    'If the remedy is asymmetric, the cost borne by marginalized speakers and targets is higher than the reading acknowledges, moving those seats toward full target and supporting a tangled_rope rather than rope classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amplification_asymmetry, empirical, 'Whether amplification inequality defeats the counter-speech remedy.').

omega_variable(
    gain_capture_ambiguity,
    'Who collects the surplus generated by open speech - the amplification intermediaries who monetize attention, dominant speakers who take audience share, or no one (genuinely diffuse epistemic benefit)?',
    'Trace attention and revenue flows through the distribution chain from speaker to audience; compare intermediary margins on engagement against the diffuse epistemic benefits to listeners.',
    'If a seat collects the surplus, the arrangement is a capture structure and the receipt surface would name that seat; if not, the benefit is diffuse and the receipt surface records no capturer. The receipt surface is deliberately left unauthored here rather than asserted.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_ambiguity, conceptual, 'Whether the marketplace surplus is collected or diffuse.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_kernel__marketplace_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_kernel__marketplace_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(spee_tr_t10, speech_protection_kernel__marketplace_reading, theater_ratio, 10, 0.14).
narrative_ontology:measurement(spee_tr_t20, speech_protection_kernel__marketplace_reading, theater_ratio, 20, 0.19).
narrative_ontology:measurement(spee_tr_t30, speech_protection_kernel__marketplace_reading, theater_ratio, 30, 0.23).
narrative_ontology:measurement(spee_tr_t40, speech_protection_kernel__marketplace_reading, theater_ratio, 40, 0.27).
narrative_ontology:measurement(spee_tr_t50, speech_protection_kernel__marketplace_reading, theater_ratio, 50, 0.31).
narrative_ontology:measurement(spee_tr_t60, speech_protection_kernel__marketplace_reading, theater_ratio, 60, 0.35).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_kernel__marketplace_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(spee_be_t10, speech_protection_kernel__marketplace_reading, base_extractiveness, 10, 0.22).
narrative_ontology:measurement(spee_be_t20, speech_protection_kernel__marketplace_reading, base_extractiveness, 20, 0.27).
narrative_ontology:measurement(spee_be_t30, speech_protection_kernel__marketplace_reading, base_extractiveness, 30, 0.31).
narrative_ontology:measurement(spee_be_t40, speech_protection_kernel__marketplace_reading, base_extractiveness, 40, 0.35).
narrative_ontology:measurement(spee_be_t50, speech_protection_kernel__marketplace_reading, base_extractiveness, 50, 0.39).
narrative_ontology:measurement(spee_be_t60, speech_protection_kernel__marketplace_reading, base_extractiveness, 60, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(speech_protection_kernel__marketplace_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_kernel__marketplace_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_kernel__marketplace_reading, speech_protection_kernel__absolutist_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__marketplace_reading, speech_protection_kernel__democratic_participation_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__marketplace_reading, speech_protection_kernel__dignity_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__marketplace_reading, speech_protection_kernel__harm_threshold_reading).

% DUAL FORMULATION NOTE:
% Kernel family decomposition: speech_protection_kernel is one persisting commitment (expression protected against state restriction) that different parties read differently. Each declared reading instantiates a distinct constraint with its own extractiveness, beneficiary/victim structure, and type; this story is the marketplace reading only and does not average over its siblings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
