% ============================================================================
% CONSTRAINT STORY: speech_protection_boundary__harm_limited_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_boundary__harm_limited_reading, []).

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
 *   constraint_id: speech_protection_boundary__harm_limited_reading
 *   human_readable: Harm-Limited Speech Protection: Dignity, Equality, and Freedom from Harassment
 *   domain: constitutional_law/speech_regulation
 *
 * SUMMARY:
 *   This constraint is the harm_limited_reading of the
 *   speech_protection_boundary kernel: expression is protected only insofar
 *   as it does not inflict significant harm on dignity, equality, or freedom
 *   from harassment. Operationally it is a legal standard administered by
 *   prosecutors, human rights commissions, and tribunals who must decide
 *   whether a statement is hate speech, harassment, or a coded dog whistle,
 *   and who therefore hold the practical pen on where the protected set ends.
 *   The expected structural delta for this reading is that the protected set
 *   narrows, the unprotected set comes to include hate speech, harassment,
 *   and coded dog whistles, and the state becomes a gatekeeper with attendant
 *   abuse risk. It is claimed here as a tangled rope: it performs a real
 *   coordination function (protecting participation in public discourse) and
 *   imposes asymmetric, actively enforced burdens through the same structure.
 *   The claim and the metrics are authored independently; the engine computes
 *   the type from the structural data.
 *
 * KEY AGENTS:
 *   - statutory_speech_enforcement_authorities: agenda setter (institutional/constrained) - screens and pursues complaints, holds dog-whistle discretion
 *   - adjudicating_courts_and_tribunals: agenda setter (institutional/constrained) - accumulates the operative doctrine
 *   - targets_of_identity_based_harassment: primary beneficiary (powerless/constrained) - receives protection contingent on enforcement
 *   - equality_advocacy_claimants: organized beneficiary (organized/mobile) - selects test cases and shapes doctrine
 *   - fringe_and_dissident_speakers: primary payer (powerless/constrained) - bears prosecution, damages, and anticipatory silence
 *   - satirists_and_journalists: payer (moderate/constrained) - line-adjacent work with defense costs
 *   - religious_and_cultural_conservatives: payer and complainant (organized/constrained) - both sides of the machinery
 *   - self_silenced_speakers: excluded (powerless/trapped) - never appears in the record
 *   - international_human_rights_bodies: analytical observer (analytical/analytical) - supplies legitimacy vocabulary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_boundary__harm_limited_reading, 0.55).
domain_priors:suppression_score(speech_protection_boundary__harm_limited_reading, 0.65).
domain_priors:theater_ratio(speech_protection_boundary__harm_limited_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_boundary__harm_limited_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(speech_protection_boundary__harm_limited_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(speech_protection_boundary__harm_limited_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_boundary__harm_limited_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(speech_protection_boundary__harm_limited_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_boundary__harm_limited_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_boundary__harm_limited_reading, "Harm-Limited Speech Protection: Dignity, Equality, and Freedom from Harassment").
narrative_ontology:topic_domain(speech_protection_boundary__harm_limited_reading, "constitutional_law/speech_regulation").

domain_priors:requires_active_enforcement(speech_protection_boundary__harm_limited_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_boundary__harm_limited_reading, 'd01f3178-2e0f-4258-aab3-b6776c81a826').
narrative_ontology:cs_kernel_codification('d01f3178-2e0f-4258-aab3-b6776c81a826', fixed_text).
narrative_ontology:cs_authority_grounding('d01f3178-2e0f-4258-aab3-b6776c81a826', lineage).
narrative_ontology:cs_interpretation_layer_present('d01f3178-2e0f-4258-aab3-b6776c81a826').
narrative_ontology:cs_reading_relation('d01f3178-2e0f-4258-aab3-b6776c81a826', speech_protection_boundary__absolutist_reading, forecloses).
narrative_ontology:cs_reading_relation('d01f3178-2e0f-4258-aab3-b6776c81a826', speech_protection_boundary__balancing_reading, coexists_with).
narrative_ontology:cs_axiom('d01f3178-2e0f-4258-aab3-b6776c81a826', foundational, dignitary_harm_defeats_speech_presumption).
narrative_ontology:cs_axiom_status(dignitary_harm_defeats_speech_presumption, holdable).
narrative_ontology:cs_axiom_grounding('d01f3178-2e0f-4258-aab3-b6776c81a826', dignitary_harm_defeats_speech_presumption, deontological).
narrative_ontology:cs_axiom('d01f3178-2e0f-4258-aab3-b6776c81a826', foundational, state_is_authoritative_judge_of_dignitary_harm).
narrative_ontology:cs_axiom_status(state_is_authoritative_judge_of_dignitary_harm, holdable).
narrative_ontology:cs_axiom_grounding('d01f3178-2e0f-4258-aab3-b6776c81a826', state_is_authoritative_judge_of_dignitary_harm, conventional).
narrative_ontology:cs_reference_frame('d01f3178-2e0f-4258-aab3-b6776c81a826', equal_dignity_speech_order).
narrative_ontology:cs_drift_state('d01f3178-2e0f-4258-aab3-b6776c81a826', contemporary_platform_discourse, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d01f3178-2e0f-4258-aab3-b6776c81a826', '').
narrative_ontology:cs_kernel_id(speech_protection_boundary__harm_limited_reading, speech_protection_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_boundary__harm_limited_reading, targets_of_identity_based_harassment).
narrative_ontology:constraint_beneficiary(speech_protection_boundary__harm_limited_reading, equality_advocacy_claimants).
narrative_ontology:constraint_victim(speech_protection_boundary__harm_limited_reading, fringe_and_dissident_speakers).
narrative_ontology:constraint_victim(speech_protection_boundary__harm_limited_reading, satirists_and_journalists).
narrative_ontology:constraint_victim(speech_protection_boundary__harm_limited_reading, religious_and_cultural_conservatives).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Police, prosecutors, and human rights commissions receive complaints, screen them, and decide which to pursue. They hold the discretion to characterize a statement as hate speech, as harassment, or as a coded dog whistle, and their caseload capacity decides which complaints move. They administer the boundary, and their legitimacy depends on being seen to protect both expression and equal dignity.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, statutory_speech_enforcement_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Set the operative line case by case: whether the harm is significant, whether the statement is expression or an act of harassment, whether a less restrictive means exists. Their doctrines accumulate, so the practical scope of protection is close to what they say it is. They are bound by text and precedent while also making the standard.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, adjudicating_courts_and_tribunals, agenda_setter,
    institutional, generational, constrained, national).

% Experience sustained campaigns of abuse that push them out of public participation. The standard gives them a formal channel to complain and a promise that the state will treat the harm as real. What flows to them is a less hostile discursive environment, contingent on enforcement decisions they do not control and on burdens of proof they must carry; their alternative to using the channel is withdrawal.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, targets_of_identity_based_harassment, beneficiary,
    powerless, biographical, constrained, national).

% Organizations that bring complaints and litigate test cases, select which harms are represented, and shape what dignity comes to mean in doctrine. They gain agenda power over the boundary and standing in the forum; the speakers they target bear the defense costs and the uncertainty of the standard.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, equality_advocacy_claimants, beneficiary,
    organized, generational, mobile, national).

% Bear the enforcement burden: investigation, prosecution, civil damages, and the anticipatory self-censorship that comes from not knowing whether a statement will be read as a dog whistle. Their speech is the substrate the standard operates on. Exit is silence, relocation, or an expensive legal defense; they are rarely able to shape the doctrine that judges them.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, fringe_and_dissident_speakers, payer,
    powerless, biographical, constrained, national).

% Their work sits near the line: comedy, religious satire, and reporting on identity politics are frequent complaint targets. They carry legal defense costs and editorial risk, and their employers' risk aversion amplifies the chilling effect well beyond what the formal standard requires.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, satirists_and_journalists, payer,
    moderate, biographical, constrained, national).

% Orthodox religious speech on sexuality and gender is a frequent complaint target, so they experience the boundary as administered by a moral culture they dissent from. They are also complainants in other cases, which means the same machinery protects and burdens them depending on who is running it.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, religious_and_cultural_conservatives, payer,
    organized, generational, constrained, national).

% Never file a case and never appear in the record. They self-censor when the boundary is unpredictable, so the case law looks less restrictive than the standard is in practice. Their objection never enters the forum that decides the rule.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, self_silenced_speakers, excluded,
    powerless, biographical, trapped, local).

% Interpret the treaty articles on expression and incitement and issue general comments. They supply the legitimacy vocabulary that enforcers and claimants both cite, without enforcing anything themselves.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__harm_limited_reading, international_human_rights_bodies, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_protection_boundary__harm_limited_reading, diffuse).
narrative_ontology:fixing_cost_class(speech_protection_boundary__harm_limited_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared discursive space in which members of stigmatized groups can participate without being driven out by sustained abuse, and gives disputes over insult and harassment a public forum with reasons rather than private retaliation.
% TRANSFER_FUNCTION: Moves the burden of restraint and the cost of legal defense from the targets of harassment onto speakers and publishers, who must predict in advance how their words will be classified; moves line-drawing authority to enforcement authorities and tribunals; moves damages, apologies, and takedown orders from defendants to complainants.
% ABSENT_VOICES: Speakers who self-censor never enter the record: they file no case and produce no defendant, so the case law understates the standard's reach. The audience that would hear the suppressed speech is also absent from the proceedings. Their objection is registered only indirectly, in the excluded seat and in repeal campaigns.
% DISAPPEARANCE_RATIONALE: Enforcement dockets, human rights commissions, and platform policies are built on this standard. If it vanished overnight, harassment targets would lose their public remedy and revert to civil claims, social sanction, or withdrawal, and speakers who currently shape their words around it would speak differently. The discourse would not stay the same.
% FOUNDING_PROBLEM: Public discourse in the mid-twentieth century tolerated campaigns of insult and harassment against racial, religious, and political minorities that effectively excluded them from the public sphere, with no forum to address the harm short of violence.
% FOUNDING_PROBLEM_CORROBORATION: Enactment history and international human rights instruments attest the founding concern from outside any single beneficiary. Its status is contested: independent social-science research on harassment-driven withdrawal supports the continuing problem, while repeal campaigns, comparative constitutional scholarship, and the record of prosecutions against minorities and dissidents attest that the standard's operation has shifted beyond the founding concern. No beneficiary-only account is relied on.
narrative_ontology:disappearance_verdict(speech_protection_boundary__harm_limited_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_boundary__harm_limited_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_boundary__harm_limited_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_boundary__harm_limited_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_boundary__harm_limited_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_boundary__harm_limited_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(speech_protection_boundary__harm_limited_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(speech_protection_boundary__harm_limited_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.55: the standard imposes criminal, civil, and platform-level costs on speakers, and its categories are broad enough that cost is borne in anticipation as well as in adjudication. Suppression 0.65: it is backed by state enforcement machinery, including criminal penalties, damages, and takedown orders. Theater 0.30: a substantial share of enforcement is declaratory (commission findings, apologies, education orders) while the chilling effect does the substantive work off the docket. Accessibility collapse 0.50: alternatives do not fully close (speakers can litigate, relocate, or withdraw) but self-censorship is the dominant adaptation. Resistance 0.60: organized opposition from civil libertarians, dissidents, and religious groups, plus substantial jurisdictional variation. The measurement series share one time grid so every tracked metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the tribunal seat the standard is a difficult constitutional balance administered in good faith. From the harassment target seat it is incomplete protection that requires her to re-litigate her experience. From the dissident speaker seat the same structure is discretionary extraction: the dog-whistle category has no falsifiable boundary and enforcement tends to track who is already disfavored. From the organized claimant seat it is agenda power. These gaps are structural rather than attitudinal: they follow from each seat's position relative to the enforcement machinery, not from what any seat believes about speech in the abstract.
 *
 * DIRECTIONALITY LOGIC:
 *   Harassment targets and claimant organizations sit near the beneficiary end: the constraint's enforcement subsidizes their participation and, for the claimants, their institutional standing. Dissident speakers, satirists, and religious conservatives sit near the target end: they bear defense costs and are the empirical objects of the enforcement categories, and their exit is silence or withdrawal rather than mobility. The state seats sit near the middle: they administer the standard and are constrained by it. No directionality override is authored because the beneficiary/victim declarations plus exit options already place each seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (harassment excluding stigmatized groups from public life) is contested as to whether it is still live. The tangled-rope classification prevents two misreadings: treating the standard as pure coordination would ignore that the burden falls asymmetrically on disfavored speakers and that the threshold is discretionary; treating it as pure extraction would ignore the documented participation benefit that harassment targets obtain. The receipt surface is authored as diffuse after checking each seat: the state gets discretion, claimants get standing, targets get protection, and each of those seats is also burdened, so no single seat captures the proceeds. Fixing cost is prohibitive because removal would sacrifice the coordination component, not merely the extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_displacement,
    'This constraint is the harm_limited_reading of the speech_protection_boundary kernel; what changes structurally under the sibling readings?',
    'Cross-reading comparison within the kernel corpus: compare the protected/unprotected sets and the enforcement seats under absolutist_reading (imminent-lawless-action only) and balancing_reading (case-by-case weighing).',
    'Under absolutist_reading the dog-whistle and harassment categories leave the unprotected set and the state loses gatekeeping authority, dropping extraction sharply; under balancing_reading extraction is intermediate but less predictable because harm must be demonstrated case by case. The classification here is indexed to this reading only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_displacement, conceptual, 'Reading-indexed scope: what a sibling reading of the same kernel would change.').

omega_variable(
    dignitary_harm_threshold_indeterminacy,
    'Is significant harm to dignity, equality, or freedom from harassment operationalizable without relying on the enforcer''s own moral judgment?',
    'Code tribunal decisions for inter-rater reliability: do independent observers agree on which statements cross the threshold? Compare outcomes across tribunals with different composition.',
    'High indeterminacy converts the formal standard into discretionary gatekeeping; effective suppression and the extraction from disfavored speakers rise above what the written rule implies.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(dignitary_harm_threshold_indeterminacy, empirical, 'Whether the harm threshold is determinate enough to constrain official discretion.').

omega_variable(
    selective_enforcement_symmetry,
    'Does enforcement fall symmetrically on speakers across ideological, religious, and social positions, or does it track incumbent moral authority?',
    'Docket-level analysis of who complains and who is prosecuted or sued, stratified by the speaker''s power and the target''s identity; compare across jurisdictions with different governing coalitions.',
    'If asymmetric, the payer set is not a random sample of speakers and the constraint functions closer to an extraction device against disfavored speech; if symmetric, the dignified-protection framing is better supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selective_enforcement_symmetry, empirical, 'Symmetry of the enforcement burden across speaker types.').

omega_variable(
    coordination_extraction_separability,
    'Can the anti-harassment coordination function be served by narrow conduct-based rules without the dignitary gatekeeping apparatus?',
    'Compare jurisdictions that address targeted harassment through conduct offenses (stalking, threats, workplace codes) with those using dignitary-harm speech standards, on measures of marginalized-group participation and speaker chilling.',
    'If separable, the dignitary standard''s extraction is not the price of coordination and the tangled-rope classification leans toward snare; if inseparable, the extraction is partly the cost of genuine coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the dignitary gatekeeping apparatus is necessary for the coordination it claims.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_boundary__harm_limited_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_boundary__harm_limited_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(spee_tr_t12, speech_protection_boundary__harm_limited_reading, theater_ratio, 12, 0.16).
narrative_ontology:measurement(spee_tr_t24, speech_protection_boundary__harm_limited_reading, theater_ratio, 24, 0.2).
narrative_ontology:measurement(spee_tr_t36, speech_protection_boundary__harm_limited_reading, theater_ratio, 36, 0.24).
narrative_ontology:measurement(spee_tr_t48, speech_protection_boundary__harm_limited_reading, theater_ratio, 48, 0.28).
narrative_ontology:measurement(spee_tr_t60, speech_protection_boundary__harm_limited_reading, theater_ratio, 60, 0.3).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_boundary__harm_limited_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(spee_be_t12, speech_protection_boundary__harm_limited_reading, base_extractiveness, 12, 0.36).
narrative_ontology:measurement(spee_be_t24, speech_protection_boundary__harm_limited_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(spee_be_t36, speech_protection_boundary__harm_limited_reading, base_extractiveness, 36, 0.48).
narrative_ontology:measurement(spee_be_t48, speech_protection_boundary__harm_limited_reading, base_extractiveness, 48, 0.52).
narrative_ontology:measurement(spee_be_t60, speech_protection_boundary__harm_limited_reading, base_extractiveness, 60, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(spee_su_t0, speech_protection_boundary__harm_limited_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(spee_su_t12, speech_protection_boundary__harm_limited_reading, suppression_requirement, 12, 0.48).
narrative_ontology:measurement(spee_su_t24, speech_protection_boundary__harm_limited_reading, suppression_requirement, 24, 0.54).
narrative_ontology:measurement(spee_su_t36, speech_protection_boundary__harm_limited_reading, suppression_requirement, 36, 0.58).
narrative_ontology:measurement(spee_su_t48, speech_protection_boundary__harm_limited_reading, suppression_requirement, 48, 0.62).
narrative_ontology:measurement(spee_su_t60, speech_protection_boundary__harm_limited_reading, suppression_requirement, 60, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_boundary__harm_limited_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_boundary__harm_limited_reading, speech_protection_boundary__absolutist_reading).
narrative_ontology:affects_constraint(speech_protection_boundary__harm_limited_reading, speech_protection_boundary__balancing_reading).

% DUAL FORMULATION NOTE:
% The speech_protection_boundary kernel decomposes into three readings that share a referent (the standing speech-protection arrangement) but differ in the protected set and in who holds line-drawing authority. This reading narrows the protected set most and concentrates interpretive authority in enforcement and adjudication; its extraction comes less from the formal rule than from discretionary application, which is why the metrics rise over the interval even though the text of the standard is stable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
