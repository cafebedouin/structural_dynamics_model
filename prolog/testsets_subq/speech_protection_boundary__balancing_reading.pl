% ============================================================================
% CONSTRAINT STORY: speech_protection_boundary__balancing_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_boundary__balancing_reading, []).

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
 *   constraint_id: speech_protection_boundary__balancing_reading
 *   human_readable: First Amendment Balancing Standard (Case-by-Case Weighing of Speech Interests Against Competing Constitutional Values and Demonstrated Harms)
 *   domain: constitutional_law/speech_regulation
 *
 * SUMMARY:
 *   The First Amendment forbids 'abridging' speech, but speech constantly
 *   collides with reputation, privacy, security, equality, fair trial, and
 *   administrative order. The balancing reading holds that the
 *   protected/unprotected boundary is not fixed by categorical rules but set
 *   case by case, by weighing the speech interest against the competing
 *   constitutional value and the harm demonstrated in the record. It is the
 *   doctrine that structures most contemporary speech litigation: commercial
 *   speech, time/place/manner, secondary effects, defamation, harassment,
 *   election administration, and courtroom and prison access are all decided
 *   by multi-factor scrutiny. The claim is tangled_rope: the arrangement
 *   performs a genuine coordination function (it adjudicates real collisions
 *   with reasons subject to review) while distributing the resulting legal
 *   risk asymmetrically onto speakers who cannot sustain litigation, and
 *   accumulating decisional authority in the seats that administer the
 *   weighing. The metrics are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - appellate_judiciary: agenda setter (institutional/constrained) â sets and applies the weights
 *   - speech_regulating_agencies: beneficiary (institutional/constrained) â gains regulatory capacity from the balance
 *   - resourced_litigants: beneficiary (powerful/mobile) â converts indeterminacy into durable advantage
 *   - first_amendment_litigation_bar: beneficiary (organized/mobile) â sustained by open-ended argument
 *   - unresourced_individual_speakers: payer (powerless/constrained) â bears the boundary as applied
 *   - anonymous_and_marginal_speakers: payer (powerless/trapped) â most likely to lose an unweighted scale
 *   - media_audiences: payer/beneficiary (organized/constrained) â receives filtered speech, holds no seat
 *   - chilled_speakers_who_never_litigate: excluded (powerless/trapped) â absent from the record by construction
 *   - constitutional_scholars: analytical observer (analytical/analytical) â sees the structure across cases
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_boundary__balancing_reading, 0.58).
domain_priors:suppression_score(speech_protection_boundary__balancing_reading, 0.5).
domain_priors:theater_ratio(speech_protection_boundary__balancing_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_boundary__balancing_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(speech_protection_boundary__balancing_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(speech_protection_boundary__balancing_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_boundary__balancing_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(speech_protection_boundary__balancing_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_boundary__balancing_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_boundary__balancing_reading, "First Amendment Balancing Standard (Case-by-Case Weighing of Speech Interests Against Competing Constitutional Values and Demonstrated Harms)").
narrative_ontology:topic_domain(speech_protection_boundary__balancing_reading, "constitutional_law/speech_regulation").

domain_priors:requires_active_enforcement(speech_protection_boundary__balancing_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_boundary__balancing_reading, 'aad77c8d-1f03-4b75-adec-0e25ea30959a').
narrative_ontology:cs_kernel_codification('aad77c8d-1f03-4b75-adec-0e25ea30959a', fixed_text).
narrative_ontology:cs_authority_grounding('aad77c8d-1f03-4b75-adec-0e25ea30959a', practice).
narrative_ontology:cs_interpretation_layer_present('aad77c8d-1f03-4b75-adec-0e25ea30959a').
narrative_ontology:cs_reading_relation('aad77c8d-1f03-4b75-adec-0e25ea30959a', speech_protection_boundary__absolutist_reading, coexists_with).
narrative_ontology:cs_reading_relation('aad77c8d-1f03-4b75-adec-0e25ea30959a', speech_protection_boundary__harm_limited_reading, influences).
narrative_ontology:cs_axiom('aad77c8d-1f03-4b75-adec-0e25ea30959a', foundational, protection_boundary_set_by_contextual_weighing).
narrative_ontology:cs_axiom_status(protection_boundary_set_by_contextual_weighing, holdable).
narrative_ontology:cs_axiom_grounding('aad77c8d-1f03-4b75-adec-0e25ea30959a', protection_boundary_set_by_contextual_weighing, conventional).
narrative_ontology:cs_axiom('aad77c8d-1f03-4b75-adec-0e25ea30959a', foundational, demonstrated_harm_and_competing_values_justify_intermediate_scrutiny).
narrative_ontology:cs_axiom_status(demonstrated_harm_and_competing_values_justify_intermediate_scrutiny, holdable).
narrative_ontology:cs_axiom_grounding('aad77c8d-1f03-4b75-adec-0e25ea30959a', demonstrated_harm_and_competing_values_justify_intermediate_scrutiny, instrumental).
narrative_ontology:cs_reference_frame('aad77c8d-1f03-4b75-adec-0e25ea30959a', common_law_interest_balancing_framework).
narrative_ontology:cs_drift_state('aad77c8d-1f03-4b75-adec-0e25ea30959a', post_digital_speech_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('aad77c8d-1f03-4b75-adec-0e25ea30959a', '').
narrative_ontology:cs_kernel_id(speech_protection_boundary__balancing_reading, speech_protection_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_boundary__balancing_reading, appellate_judiciary).
narrative_ontology:constraint_beneficiary(speech_protection_boundary__balancing_reading, speech_regulating_agencies).
narrative_ontology:constraint_beneficiary(speech_protection_boundary__balancing_reading, resourced_litigants).
narrative_ontology:constraint_beneficiary(speech_protection_boundary__balancing_reading, first_amendment_litigation_bar).
narrative_ontology:constraint_victim(speech_protection_boundary__balancing_reading, unresourced_individual_speakers).
narrative_ontology:constraint_victim(speech_protection_boundary__balancing_reading, anonymous_and_marginal_speakers).
narrative_ontology:constraint_victim(speech_protection_boundary__balancing_reading, media_audiences).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(speech_protection_boundary__balancing_reading, media_audiences).
narrative_ontology:constraint_victim(speech_protection_boundary__balancing_reading, appellate_judiciary).
narrative_ontology:constraint_vindicates(speech_protection_boundary__balancing_reading, commensurability_of_constitutional_values).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the weighing. Every speech case that reaches the appellate level is a request to assign weights to the speech interest against reputation, security, equality, fair trial, or administrative order. The court sets the weights, writes the reasons, and thereby authors the boundary. It cannot exit the function: the cases arrive by right, and its legitimacy depends on being seen to decide them principledly. Decisional authority is what the arrangement delivers to it; the docket, the criticism, and the risk of appearing arbitrary are what it costs.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, appellate_judiciary, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(speech_protection_boundary__balancing_reading, appellate_judiciary, payer).

% Defend speech regulations: disclosure rules, licensing, securities, election administration, workplace and harassment rules. Under a categorical regime many of these would be per se invalid; under a balance they can be justified by the harm they address. They gain regulatory capacity whenever the balance tips toward the government, and they carry the cost of litigating under an uncertain standard, where a wrong prediction about the weights invalidates the rule.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, speech_regulating_agencies, beneficiary,
    institutional, generational, constrained, national).

% Well-funded media organizations, advocacy groups, and parties with counsel can sustain a multi-year balance. Indeterminacy favors them: they can shape the weights through test cases, absorb losses, and outlast opponents. The chill that falls on everyone else reduces their competition. They choose which cases to bring, which is the exit most speakers do not have.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, resourced_litigants, beneficiary,
    powerful, biographical, mobile, national).

% Specialist counsel, law professors, and advocacy organizations whose practice consists in arguing over weights. A categorical rulebook would compress this work into rule application; an open multi-factor standard generates continuing demand for argument, expert testimony, and doctrinal commentary. They move between seats (counsel, scholar, amicus, judge) more freely than any other party.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, first_amendment_litigation_bar, beneficiary,
    organized, biographical, mobile, national).

% Individuals who speak and cannot afford a lawyer: protestors, small publishers, tenants, employees, gig workers. They meet the boundary as it is applied to them by police, employers, licensing boards, and platforms. Their practical options are to speak with legal risk, to speak less, or to stop. They never weigh anything; the weights are set in cases they are not part of.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, unresourced_individual_speakers, payer,
    powerless, immediate, constrained, local).

% Dissidents, whistleblowers, minority religious and political voices, and speakers whose views are unpopular enough that the harm alleged against them sounds plausible to a court. Because the balance turns on demonstrated harm, they are the ones whose speech is most likely to land on the losing side of an unweighted scale. Exit would mean abandoning the identity the speech expresses.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, anonymous_and_marginal_speakers, payer,
    powerless, biographical, trapped, national).

% The public that would hear the chilled speech. They receive the benefit of a system that filters harmful expression and the cost of a system that under-supplies contestable information. They have no seat in the balance: standing doctrine rarely admits them as parties, and their interest is represented by whoever happens to be litigating.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, media_audiences, payer,
    organized, immediate, constrained, national).
narrative_ontology:stakeholder_secondary_role(speech_protection_boundary__balancing_reading, media_audiences, beneficiary).

% Speakers who moderate themselves before any dispute exists. They are absent from the record by construction: no case, no party, no brief, no weight. Their absence is what makes the balancing record look tractable, and it is the mechanism by which the constraint's cost is imposed without ever being adjudicated.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, chilled_speakers_who_never_litigate, excluded,
    powerless, biographical, trapped, national).

% Analyze the doctrine from outside: is the balance determinate, is it a mask for ideology, is it better than the alternatives? They have no stake in a single case outcome but a professional stake in the doctrine's intelligibility. Their seat can see the structure across many cases, which no litigant can.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__balancing_reading, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_protection_boundary__balancing_reading, resourced_litigants).
narrative_ontology:fixing_cost_class(speech_protection_boundary__balancing_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicates genuine collisions between speech and other constitutional values (reputation, privacy, security, equality, fair trial, administrative order) in a single forum with reasons that can be reviewed, rather than leaving each collision to whoever holds power in the moment.
% TRANSFER_FUNCTION: Moves legal risk and the burden of disputation onto speakers and publishers, and decisional authority onto courts. The practical effect is that speech capacity is redistributed toward parties who can bear prolonged litigation and away from those who cannot.
% ABSENT_VOICES: Speakers chilled into silence before any dispute exists never enter the balance, and criminal or civil defendants without counsel rarely have their speech interest weighed at all. The process hears only the speech that survives to litigation, so its record systematically understates the chill it produces.
% DISAPPEARANCE_RATIONALE: If the weighing method vanished overnight, the intermediate-scrutiny apparatus (commercial speech, time/place/manner, secondary effects, defamation, harassment, election administration, access to courts and prisons) would have to be re-decided on categorical grounds; agencies would lose the pathway that currently sustains many speech regulations; and every speaker's risk distribution would change. The legal order is arranged around this decision procedure.
% FOUNDING_PROBLEM: The First Amendment forbids 'abridging' speech, but speech collides with other protected interests constantly. Courts needed a decision procedure for those collisions that neither ignored the text nor pretended the collisions did not exist.
% FOUNDING_PROBLEM_CORROBORATION: Courts and the litigation bar attest the problem is live, since collisions keep generating cases. Absolutist critics attest the arrangement has stopped solving the problem and now generates it by legitimating restrictions. Empirical chilling scholarship and comparative-constitutional work, from seats outside the beneficiary set, document that outcomes are weakly constrained by the stated factors. No one outside the beneficiary set attests that the current allocation of the gatekeeping role is optimal.
narrative_ontology:disappearance_verdict(speech_protection_boundary__balancing_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_boundary__balancing_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_boundary__balancing_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_boundary__balancing_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_boundary__balancing_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_boundary__balancing_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(speech_protection_boundary__balancing_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(speech_protection_boundary__balancing_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58 rather than near the ceiling because the speech-protective side of the balance is not fiction: courts do invalidate regulations and many speech claims prevail. What is extracted is not speech outright but speech capacity: the burden of protracted litigation, the price of legal uncertainty, and the self-censorship that precedes any dispute. Suppression is 0.50: the state is a party and enforces judgments, and uncertainty itself coerces, but the arrangement does not ban by category and its targets retain the ability to speak with risk. Theater is 0.42: multi-factor tests are often applied as post-hoc rationalization of results reached on other grounds, yet the factors demonstrably do work in several domains, so the arrangement is not predominantly performance. Accessibility collapse is 0.45: once the balance is the operative standard there is no internal route to a non-balancing decision, while categorical pockets and external statutory alternatives survive. Resistance is 0.50: absolutist critics resist from the speech side, harm-limited critics from the harm side, and losing litigants resist in every case. The temporal series runs on one shared grid (0, 12, 24, 36, 48, 60) so every metric is authored at every point: extraction rises as the regulatory speech environment grows and more domains migrate into intermediate scrutiny; theater rises as the doctrinal vocabulary hardens while the weighing remains; suppression rises with enforcement volume. Values are qualitative judgments about doctrinal structure, not coded counts of cases.
 *
 * PERSPECTIVAL GAP:
 *   From the appellate bench the constraint appears as a principled accommodation of incommensurable constitutional values, and discretion is experienced as responsibility. From a speaker without counsel the same structure appears as an unpredictable tax: the rule that applies is discoverable only after the fact, and the cost of disputing it exceeds the value of the speech. From an agency it appears as a legitimating pathway: a regulation that would be per se invalid under a categorical rule can be defended by pointing to the harm it addresses. From a resourced litigant it appears as a strategic arena in which indeterminacy is an asset. The engine computes these divergences from power and exit; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: appellate_judiciary (administers and sets weights, accumulates decisional authority); speech_regulating_agencies (gains regulatory capacity whenever the balance tips toward the government); resourced_litigants (converts indeterminacy into durable advantage); first_amendment_litigation_bar (an open standard generates continuing demand for its services). Victim declarations: unresourced_individual_speakers (bear the boundary as applied and cannot participate in setting it); anonymous_and_marginal_speakers (their speech is the most likely to lose an unweighted scale, and exit would mean abandoning the identity the speech expresses); media_audiences (receive a filtered information supply with no seat in the balance). One override: the institutional power atom is set to d = 0.32 rather than the near-zero value raw beneficiary derivation would give, because courts and agencies are structurally dual: they administer the constraint and are constrained by it, and their authority is hostage to continuing to administer it. Named receipt: the extraction's concrete transfer of advantage lands with resourced_litigants, since the chill that falls on others reduces their competition.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the weighing mandate has outlived its function. It is not declared resolved here, because the coordination function is still performed: collisions between speech and other constitutional values are adjudicated daily with reasons subject to review, and no party has shown the function is dead. What is contested is whether the form (judicial case-by-case weighing as the primary gatekeeper) still serves that function, given that most speech gatekeeping now happens in agencies and platforms and reaches courts mainly as appellate review. That is the disagreement recorded in the gatekeeper_migration omega and in the contested founding-problem status. The classification is tangled_rope rather than rope because the same structure that adjudicates collisions distributes their cost onto speakers who cannot litigate, and rather than snare because the coordination is not a cover story: it is the reason the arrangement persists and the reason its abolition would rearrange the legal world.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This story instantiates the balancing reading of the speech_protection_boundary kernel. Where is the disagreement with the sibling readings structurally located?',
    'Compare the readings'' authored extractiveness, beneficiary sets, and boundary rules: the readings differ on whether the protected/unprotected boundary is set by categorical rule (absolutist), by judicial weighing (balancing), or by the presence of significant harm to dignity, equality, and freedom from harassment (harm-limited).',
    'If the disagreement is located at the boundary rule rather than at the enforcement structure, the readings share stakeholders and enforcement machinery and differ only in decision procedure; if it is located at the harm concept, the harm-limited and balancing readings are adjacent and the absolutist reading is isolated.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: this is one reading (balancing) of the speech_protection_boundary kernel; siblings are absolutist and harm-limited.').

omega_variable(
    weighing_determinacy,
    'Does the multi-factor balance actually constrain outcomes, or does it rationalize results reached on other grounds?',
    'Prediction studies coding the stated factors in a sample of decisions, tested against case attributes (party, issue, speaker identity); compare with jurisdictions resolving the same issue set by categorical rule.',
    'If the factors are weakly predictive, the coordination function is largely theatrical and the extractive function dominates, shifting classification toward the extraction end; if strongly predictive, the coordination story carries more weight.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(weighing_determinacy, empirical, 'Whether the balance constrains or merely rationalizes.').

omega_variable(
    chill_attribution,
    'How much of the observed reduction in marginal speech is attributable to the balancing standard''s uncertainty rather than to platform moderation, social costs of speaking, or resource inequality?',
    'Survey and field evidence on self-censorship, matched against variation in legal risk across jurisdictions and doctrinal regimes; natural experiments where a categorical rule replaced a balancing test.',
    'If most of the chill is attributable, extractiveness is understated here; if little, the extraction claim weakens and the coordination story strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(chill_attribution, empirical, 'Attribution of chilling effects to the balancing standard itself.').

omega_variable(
    gatekeeper_migration,
    'The expected structural delta says the gatekeeper role is distributed across the judiciary. Has it in fact migrated to administrative agencies and private platforms, leaving the judiciary as a reviewer of other gatekeepers'' decisions?',
    'Compare the volume of speech-relevant decisions made by courts with those made by agencies and platforms; trace what fraction of platform-moderation disputes reach judicial review.',
    'If gatekeeping has migrated, judicial balancing is an appellate layer over an already-set boundary, and the extraction operates primarily through non-judicial gatekeepers with the courts'' legitimation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gatekeeper_migration, empirical, 'Whether judicial gatekeeping is primary or an appellate layer.').

omega_variable(
    baseline_alternative,
    'Is there a workable categorical alternative, or does every alternative rule also require an unstated balance at the boundary?',
    'Analyze whether the absolutist and harm-limited readings can specify their categories (speech, harm, imminence, dignity) without residual weighing.',
    'If every alternative smuggles balancing, this reading''s marginal extraction is lower than standalone extractiveness suggests and the constraint approaches rope; if a categorical alternative is workable, balancing is a choice with a real alternative and the extraction is more attributable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(baseline_alternative, conceptual, 'Whether balancing is unavoidable or optional.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_boundary__balancing_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_boundary__balancing_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(spee_tr_t12, speech_protection_boundary__balancing_reading, theater_ratio, 12, 0.25).
narrative_ontology:measurement(spee_tr_t24, speech_protection_boundary__balancing_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(spee_tr_t36, speech_protection_boundary__balancing_reading, theater_ratio, 36, 0.35).
narrative_ontology:measurement(spee_tr_t48, speech_protection_boundary__balancing_reading, theater_ratio, 48, 0.39).
narrative_ontology:measurement(spee_tr_t60, speech_protection_boundary__balancing_reading, theater_ratio, 60, 0.42).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_boundary__balancing_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(spee_be_t12, speech_protection_boundary__balancing_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(spee_be_t24, speech_protection_boundary__balancing_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(spee_be_t36, speech_protection_boundary__balancing_reading, base_extractiveness, 36, 0.53).
narrative_ontology:measurement(spee_be_t48, speech_protection_boundary__balancing_reading, base_extractiveness, 48, 0.56).
narrative_ontology:measurement(spee_be_t60, speech_protection_boundary__balancing_reading, base_extractiveness, 60, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(spee_su_t0, speech_protection_boundary__balancing_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(spee_su_t12, speech_protection_boundary__balancing_reading, suppression_requirement, 12, 0.38).
narrative_ontology:measurement(spee_su_t24, speech_protection_boundary__balancing_reading, suppression_requirement, 24, 0.42).
narrative_ontology:measurement(spee_su_t36, speech_protection_boundary__balancing_reading, suppression_requirement, 36, 0.45).
narrative_ontology:measurement(spee_su_t48, speech_protection_boundary__balancing_reading, suppression_requirement, 48, 0.48).
narrative_ontology:measurement(spee_su_t60, speech_protection_boundary__balancing_reading, suppression_requirement, 60, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_boundary__balancing_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_boundary__balancing_reading, speech_protection_boundary__absolutist_reading).
narrative_ontology:affects_constraint(speech_protection_boundary__balancing_reading, speech_protection_boundary__harm_limited_reading).

% DUAL FORMULATION NOTE:
% Speech protection boundary is a constraint family: three readings of one constitutional kernel, each authored as its own constraint with its own extractiveness, beneficiary set, and boundary rule, linked here so contamination propagation can model how a legitimacy shift in one reading presses on the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(speech_protection_boundary__balancing_reading, institutional, 0.32).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
