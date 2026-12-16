% ============================================================================
% CONSTRAINT STORY: speech_protection_kernel__harm_threshold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_kernel__harm_threshold_reading, []).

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
 *   constraint_id: speech_protection_kernel__harm_threshold_reading
 *   human_readable: Harm-Threshold Speech Protection
 *   domain: constitutional_law/political_philosophy/communication_rights
 *
 * SUMMARY:
 *   A constitutional order in which expression is presumptively protected
 *   only while it causes no demonstrable harm to victims. The protection
 *   boundary is drawn by statutory categories (incitement, threats,
 *   harassment, defamation, obscenity) and moved case by case by courts
 *   asking whether an injury is real, attributable, and serious enough to
 *   outweigh the speaker's interest. The reading treats the target's injury
 *   as the operative fact: where harm is shown, the speaker's autonomy claim
 *   yields and the category of protected expression narrows accordingly.
 *
 * KEY AGENTS:
 *   - harm_targets: protected seat (moderate/constrained) â receives the determination's remedy
 *   - speakers_under_harm_determination: primary target seat (moderate/constrained) â bears defense costs and liability
 *   - marginalized_speakers: target seat on both sides (powerless/trapped) â most policed, least legible as victims
 *   - reputational_plaintiffs: beneficiary seat (powerful/arbitrage) â converts the threshold into settlements and silence
 *   - speech_regulating_legislatures: agenda-setter seat (institutional/mobile) â defines the categories and collects the political benefit
 *   - adjudicating_courts: agenda-setter seat (institutional/constrained) â fixes the operative meaning of harm and carries legitimacy cost
 *   - audiences_deprived_of_expression: target seat (moderate/constrained) â bears the loss without standing
 *   - unrecognized_harm_claimants: excluded seat (powerless/trapped) â injured outside the recognized categories
 *   - comparative_constitutional_scholars: analytical seat (analytical/analytical) â codes how jurisdictions draw the boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_kernel__harm_threshold_reading, 0.55).
domain_priors:suppression_score(speech_protection_kernel__harm_threshold_reading, 0.6).
domain_priors:theater_ratio(speech_protection_kernel__harm_threshold_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_kernel__harm_threshold_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(speech_protection_kernel__harm_threshold_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(speech_protection_kernel__harm_threshold_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_kernel__harm_threshold_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(speech_protection_kernel__harm_threshold_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_kernel__harm_threshold_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_kernel__harm_threshold_reading, "Harm-Threshold Speech Protection").
narrative_ontology:topic_domain(speech_protection_kernel__harm_threshold_reading, "constitutional_law/political_philosophy/communication_rights").

domain_priors:requires_active_enforcement(speech_protection_kernel__harm_threshold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_kernel__harm_threshold_reading, 'c713ce59-7d02-4f51-82c2-8f72acb57938').
narrative_ontology:cs_kernel_codification('c713ce59-7d02-4f51-82c2-8f72acb57938', fixed_text).
narrative_ontology:cs_authority_grounding('c713ce59-7d02-4f51-82c2-8f72acb57938', lineage).
narrative_ontology:cs_interpretation_layer_present('c713ce59-7d02-4f51-82c2-8f72acb57938').
narrative_ontology:cs_reading_relation('c713ce59-7d02-4f51-82c2-8f72acb57938', speech_protection_kernel__absolutist_reading, forecloses).
narrative_ontology:cs_reading_relation('c713ce59-7d02-4f51-82c2-8f72acb57938', speech_protection_kernel__marketplace_reading, influences).
narrative_ontology:cs_reading_relation('c713ce59-7d02-4f51-82c2-8f72acb57938', speech_protection_kernel__dignity_reading, coexists_with).
narrative_ontology:cs_reading_relation('c713ce59-7d02-4f51-82c2-8f72acb57938', speech_protection_kernel__democratic_participation_reading, coexists_with).
narrative_ontology:cs_axiom('c713ce59-7d02-4f51-82c2-8f72acb57938', foundational, demonstrable_victim_harm_overrides_speaker_autonomy).
narrative_ontology:cs_axiom_status(demonstrable_victim_harm_overrides_speaker_autonomy, holdable).
narrative_ontology:cs_axiom_grounding('c713ce59-7d02-4f51-82c2-8f72acb57938', demonstrable_victim_harm_overrides_speaker_autonomy, empirically_contingent).
narrative_ontology:cs_axiom('c713ce59-7d02-4f51-82c2-8f72acb57938', secondary, harm_threshold_requires_attributable_victim_injury).
narrative_ontology:cs_axiom_status(harm_threshold_requires_attributable_victim_injury, holdable).
narrative_ontology:cs_axiom_grounding('c713ce59-7d02-4f51-82c2-8f72acb57938', harm_threshold_requires_attributable_victim_injury, deontological).
narrative_ontology:cs_reference_frame('c713ce59-7d02-4f51-82c2-8f72acb57938', demonstrable_injury_boundary).
narrative_ontology:cs_drift_state('c713ce59-7d02-4f51-82c2-8f72acb57938', platform_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c713ce59-7d02-4f51-82c2-8f72acb57938', '').
narrative_ontology:cs_kernel_id(speech_protection_kernel__harm_threshold_reading, speech_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_kernel__harm_threshold_reading, harm_targets).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__harm_threshold_reading, reputational_plaintiffs).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__harm_threshold_reading, speech_regulating_legislatures).
narrative_ontology:constraint_victim(speech_protection_kernel__harm_threshold_reading, speakers_under_harm_determination).
narrative_ontology:constraint_victim(speech_protection_kernel__harm_threshold_reading, marginalized_speakers).
narrative_ontology:constraint_victim(speech_protection_kernel__harm_threshold_reading, audiences_deprived_of_expression).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% People who are the object of threats, defamation, targeted harassment, or incitement. They can petition courts and regulators for protection, and a finding in their favor stops the expression, awards damages, or imposes a penalty. Their protection depends on whether the injury fits a recognized category and whether they can afford to litigate; many never reach a forum at all.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, harm_targets, beneficiary,
    moderate, biographical, constrained, national).

% Wealthy individuals and firms who sue for defamation, commercial disparagement, or harassment. They choose the forum and the claim framing, can sustain years of litigation, and often obtain retractions or settlements before any finding is made. The same machinery that protects ordinary targets gives them an instrument for silencing critics, and they bear little of the cost they impose on the other side.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, reputational_plaintiffs, beneficiary,
    powerful, biographical, arbitrage, national).

% Define the statutory categories of unprotected expression (incitement, threats, harassment, obscenity, defamation) and set the penalties attached to them. They answer to electorates that favor visible protection of victims, and they rarely bear the litigation or enforcement costs their statutes generate. Their authority over the categories is the main lever that moves the protection boundary.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, speech_regulating_legislatures, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(speech_protection_kernel__harm_threshold_reading, speech_regulating_legislatures, beneficiary).

% Apply the categories case by case, deciding whether a claimed injury is demonstrable and whether it outweighs the speaker's interest. They are bound by text and precedent, reverse each other, and their doctrinal formulations become the operative threshold. They carry the legitimacy cost of every determination, and their dockets are dominated by litigants who can afford to appear.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, adjudicating_courts, agenda_setter,
    institutional, generational, constrained, national).

% Journalists, authors, activists, and ordinary people who are defendants in harm-based actions. They must show that their expression was protected or that the claimed injury is not attributable to them, usually at their own expense. Most settle or withdraw rather than litigate to judgment, and the expected cost shapes what they publish before any claim is filed.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, speakers_under_harm_determination, payer,
    moderate, biographical, constrained, national).

% People with the least access to counsel, the fewest alternative channels, and the most exposure to enforcement. Their expression is policed in more settings (streets, schools, workplaces, custody), and their injury claims are least legible when they are the target. They sit on both sides of the machinery and are served least by either side of it.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, marginalized_speakers, payer,
    powerless, biographical, trapped, national).

% The readers, viewers, and listeners who would have received restricted expression. They have no standing to contest most restrictions, and their loss is not weighed in the harm determination, which balances only the target's injury against the speaker's interest.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, audiences_deprived_of_expression, payer,
    moderate, biographical, constrained, national).

% People injured by expression in ways the threshold does not recognize: diffuse group defamation, cumulative exposure, structural denigration. They have injury but no category, and often no counsel. Their claims are not part of the doctrinal conversation, which makes the operative concept of harm look more determinate than it is.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, unrecognized_harm_claimants, excluded,
    powerless, biographical, trapped, national).

% Analyze how different jurisdictions draw the harm boundary and how the same text sustains different thresholds. They litigate nothing, but their codings of what courts count as injury feed the parties' arguments and the record on which the boundary moves.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__harm_threshold_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_protection_kernel__harm_threshold_reading, diffuse).
narrative_ontology:fixing_cost_class(speech_protection_kernel__harm_threshold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicates between two claims on the same act of expression: a speaker's interest in communicating and a target's interest in not being injured. It supplies a shared threshold for deciding when the second overrides the first, and replaces private retaliation with a public forum that must produce a reasoned determination.
% TRANSFER_FUNCTION: Moves the burden of expression from targets to speakers. Targets and their lawyers receive injunctions, damages, retractions, and removal of the expression; speakers pay defense costs, damages, and the pre-publication cost of anticipated liability. Administrators receive authority over the boundary and the caseload that comes with it.
% ABSENT_VOICES: Unrecognized harm claimants, whose injuries do not fit the recognized categories, and speakers who never litigate because the expected cost settles the matter before a claim exists. Audiences are absent as well: they have no standing in the harm determination, which weighs only target and speaker.
% DISAPPEARANCE_RATIONALE: If the harm threshold vanished overnight, defamation, harassment, threat, and incitement actions would have no operative standard. Targets would lose the public forum for redress and face private retaliation or nothing; platforms and employers would adjudicate injury themselves without a legal benchmark; speakers would gain expression but lose the boundary that tells them where liability begins. The injury-redress architecture around expression would reorganize around some other criterion or none.
% FOUNDING_PROBLEM: Private injury from expression with no public remedy: targets of defamation, threats, and incitement had only self-help or violence, and speakers had no articulated boundary between expression and injury.
% FOUNDING_PROBLEM_CORROBORATION: Harm targets and victims' advocates attest the problem is still live and under-served. From outside the beneficiary set, civil-liberties litigators, comparative speech scholars, and empirical studies of chilling effects attest that the threshold now also protects powerful complainants and that the problem it solves has partly become the problem it creates. No single source settles the status; the two corroborating communities are reading different parts of the same record.
narrative_ontology:disappearance_verdict(speech_protection_kernel__harm_threshold_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_kernel__harm_threshold_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_kernel__harm_threshold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_kernel__harm_threshold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_kernel__harm_threshold_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_kernel__harm_threshold_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(speech_protection_kernel__harm_threshold_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(speech_protection_kernel__harm_threshold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.55 because the harm determination shifts the cost of expression onto speakers through defense costs, damages, and expected liability while the target receives the remedy. Suppression is 0.60 because compliance is backed by coercive remedies (injunctions, damages, criminal penalties, platform removal), not by preference alone. Theater is 0.30: injury findings do real work, but a visible share of harm discourse is expressive legislation and moral disapproval dressed as empirical finding. Accessibility collapse is 0.45 because appeals, counterspeech, and alternative fora remain available; resistance is 0.45 because the regime is broadly popular while a well-organized free-expression bar contests it. The claimed type is tangled rope: the constraint has a genuine coordination function (public adjudication of injury instead of private retaliation) and an asymmetric extraction channel (an elastic harm determination falls hardest on speakers with the least litigation capacity and is most usable by the most resourced claimants). Measurements share one six-point grid; suppression requirement dips at the midpoint during a retrenchment episode in which several categories were narrowed, then rises again as platform-mediated enforcement expanded.
 *
 * PERSPECTIVAL GAP:
 *   From the harm target's seat the constraint is protective coordination: the only public mechanism that converts an injury into a remedy, and its expansion reads as responsiveness. From the speaker's seat the same machinery is an enforced cost: the harm concept is elastic, the burden is asymmetric, and expected cost suppresses expression before any finding. From the reputational plaintiff's seat it is an available instrument; from the marginalized speaker's seat it is a net drain in both directions, since their injury claims are less legible and their expression more policed. The engine computes these divergences from the structural data; this story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are harm targets (protected by the determination), reputational plaintiffs (who convert the threshold into injunctions and settlements), and the legislatures that define the categories and collect the political benefit of visible victim protection. Declared victims are speakers under harm determinations (who bear defense costs and liability), marginalized speakers (who bear both enforcement exposure and unrecognized injury), and audiences deprived of restricted expression (whose loss has no standing in the determination). Beneficiaries derive low d; victims derive high d; the institutional seats sit nearer the middle because they carry legitimacy and reversal costs alongside the authority they gain.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the harm threshold is coordination (a shared standard solving a real problem) or extraction (an elastic instrument serving the parties who administer and invoke it). Claiming rope would misread the asymmetry: the burden is not shared, and the harm concept moves with the resources of the claimant. Claiming snare would misread the protective function: real injuries are redressed, and the alternative to the threshold is not freedom but private retaliation and platform discretion. Tangled rope records both, since the coordination is genuine and the extraction runs through the same structure. Inertia is not the persistence mechanism: enforcement is active and expanding, even though the receipt surface shows diffuse gains and prohibitive fixing costs.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located, and would a sibling reading change the constraint''s structure or only its protection boundary?',
    'Read the sibling constraints (absolutist_reading, marketplace_reading, dignity_reading, democratic_participation_reading) as separate epsilon-invariant stories and compare their beneficiary and victim sets against this one. Each reading is a distinct constraint, not a parameter of this one.',
    'If the disagreement is only at the boundary (how much harm justifies restriction), the readings can coexist within one framework. If it is foundational (whether harm is a legitimate ground at all), the absolutist reading forecloses this one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this story is one reading of speech_protection_kernel; sibling readings move the protection boundary, not the enforcement machinery.').

omega_variable(
    harm_determinacy,
    'Is demonstrable harm an empirical threshold, or a normative construction administered by the same institutions that benefit from its expansion?',
    'Comparative coding of harm findings across jurisdictions and claimant types: does the success rate of harm claims track measured injury, or the resources and standing of the claimant?',
    'If determinations track claimant resources rather than injury, effective extraction is higher than the authored base and the victim-protection function is partly cover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(harm_determinacy, empirical, 'Whether the harm threshold is measured or administered.').

omega_variable(
    chilling_effect_magnitude,
    'How much expression is suppressed before any adjudication, by the expected cost of defending a harm claim?',
    'Survey and docket studies of unlitigated withdrawal, pre-publication self-censorship, and settlement rates, compared against jurisdictions with cost-shifting or early-dismissal protections.',
    'If the pre-adjudication effect dominates, suppression is higher than the enforcement record shows and the theater ratio is lower than the visible docket suggests, since the machinery works largely off-stage.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(chilling_effect_magnitude, empirical, 'The unmeasured share of suppression that occurs before adjudication.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_kernel__harm_threshold_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_kernel__harm_threshold_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(spee_tr_t10, speech_protection_kernel__harm_threshold_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(spee_tr_t20, speech_protection_kernel__harm_threshold_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(spee_tr_t30, speech_protection_kernel__harm_threshold_reading, theater_ratio, 30, 0.26).
narrative_ontology:measurement(spee_tr_t40, speech_protection_kernel__harm_threshold_reading, theater_ratio, 40, 0.28).
narrative_ontology:measurement(spee_tr_t50, speech_protection_kernel__harm_threshold_reading, theater_ratio, 50, 0.3).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_kernel__harm_threshold_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(spee_be_t10, speech_protection_kernel__harm_threshold_reading, base_extractiveness, 10, 0.42).
narrative_ontology:measurement(spee_be_t20, speech_protection_kernel__harm_threshold_reading, base_extractiveness, 20, 0.46).
narrative_ontology:measurement(spee_be_t30, speech_protection_kernel__harm_threshold_reading, base_extractiveness, 30, 0.48).
narrative_ontology:measurement(spee_be_t40, speech_protection_kernel__harm_threshold_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(spee_be_t50, speech_protection_kernel__harm_threshold_reading, base_extractiveness, 50, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(spee_su_t0, speech_protection_kernel__harm_threshold_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(spee_su_t10, speech_protection_kernel__harm_threshold_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(spee_su_t20, speech_protection_kernel__harm_threshold_reading, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(spee_su_t30, speech_protection_kernel__harm_threshold_reading, suppression_requirement, 30, 0.54).
narrative_ontology:measurement(spee_su_t40, speech_protection_kernel__harm_threshold_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(spee_su_t50, speech_protection_kernel__harm_threshold_reading, suppression_requirement, 50, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_kernel__harm_threshold_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_kernel__harm_threshold_reading, speech_protection_kernel__absolutist_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__harm_threshold_reading, speech_protection_kernel__marketplace_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__harm_threshold_reading, speech_protection_kernel__dignity_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__harm_threshold_reading, speech_protection_kernel__democratic_participation_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the speech_protection_kernel family. The family decomposes one colloquial label into structurally distinct constraints because the readings carry different epsilons, beneficiary and victim sets, and classifications: the absolutist reading (no harm exception), the marketplace reading (truth-discovery justification), the dignity reading (structural subordination test), the democratic-participation reading (function-based tiering), and this harm-threshold reading (protection conditional on absence of demonstrable harm). Members are linked rather than merged, since a single story spanning them would have to hedge epsilon across readings and could not be classified.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
