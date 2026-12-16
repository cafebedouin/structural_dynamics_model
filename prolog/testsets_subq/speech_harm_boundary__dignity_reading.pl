% ============================================================================
% CONSTRAINT STORY: speech_harm_boundary__dignity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_harm_boundary__dignity_reading, []).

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
 *   constraint_id: speech_harm_boundary__dignity_reading
 *   human_readable: Dignity-Subordinated Speech Protection (personhood-denying speech categorically unprotected)
 *   domain: constitutional_law/political_philosophy/communication_ethics
 *
 * SUMMARY:
 *   One reading of the speech_harm_boundary kernel: the dignity reading, in
 *   which expression is protected only within limits set by human dignity,
 *   and speech that denies another's personhood is categorically outside
 *   protection rather than outweighed by it. The arrangement is instantiated
 *   in post-war European constitutionalism (Article 1 read with Article 5(2)
 *   GG; the ECHR's abuse-of-rights doctrine under Article 17;
 *   Holocaust-denial, hate-speech, and group-defamation provisions) and
 *   increasingly in platform enforcement. The interval indexes 1949 (0) to
 *   2024 (75). This file authors only the dignity reading; the absolutist and
 *   harm-balancing readings are separate constraints in the same family,
 *   linked through network.affects_constraints and
 *   cs_structure.reading_relations.
 *
 * KEY AGENTS:
 *   - targeted_group_members: primary beneficiary (organized/constrained) â receives the protection the standard promises
 *   - dignity_adjudicating_courts: agenda setter (institutional/arbitrage) â defines the boundary and holds interpretive authority
 *   - democratic_legislature: agenda setter (institutional/constrained) â enacts the provisions
 *   - platform_intermediaries: delegated enforcer (institutional/constrained) with a secondary payer position
 *   - denial_ideologue_defendants: primary target (moderate/identity_locked) â bears penalty, cannot exit the claim
 *   - hate_speech_defendants: primary target (moderate/constrained)
 *   - dissident_scholars_and_journalists: collateral target (moderate/constrained)
 *   - self_silencing_speakers: excluded (powerless/trapped) â never a party, bears the chilling cost
 *   - comparative_constitutional_scholars: analytical observer
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_harm_boundary__dignity_reading, 0.72).
domain_priors:suppression_score(speech_harm_boundary__dignity_reading, 0.78).
domain_priors:theater_ratio(speech_harm_boundary__dignity_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_harm_boundary__dignity_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(speech_harm_boundary__dignity_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(speech_harm_boundary__dignity_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_harm_boundary__dignity_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(speech_harm_boundary__dignity_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_harm_boundary__dignity_reading, tangled_rope).
narrative_ontology:human_readable(speech_harm_boundary__dignity_reading, "Dignity-Subordinated Speech Protection (personhood-denying speech categorically unprotected)").
narrative_ontology:topic_domain(speech_harm_boundary__dignity_reading, "constitutional_law/political_philosophy/communication_ethics").

domain_priors:requires_active_enforcement(speech_harm_boundary__dignity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_harm_boundary__dignity_reading, '3560488a-3d2d-4ffc-88ca-80469a4debc3').
narrative_ontology:cs_kernel_codification('3560488a-3d2d-4ffc-88ca-80469a4debc3', fixed_text).
narrative_ontology:cs_authority_grounding('3560488a-3d2d-4ffc-88ca-80469a4debc3', lineage).
narrative_ontology:cs_interpretation_layer_present('3560488a-3d2d-4ffc-88ca-80469a4debc3').
narrative_ontology:cs_reading_relation('3560488a-3d2d-4ffc-88ca-80469a4debc3', speech_harm_boundary__absolutist_reading, forecloses).
narrative_ontology:cs_reading_relation('3560488a-3d2d-4ffc-88ca-80469a4debc3', speech_harm_boundary__harm_balancing_reading, influences).
narrative_ontology:cs_axiom('3560488a-3d2d-4ffc-88ca-80469a4debc3', foundational, personhood_denial_forfeits_expression_protection).
narrative_ontology:cs_axiom_status(personhood_denial_forfeits_expression_protection, holdable).
narrative_ontology:cs_axiom_grounding('3560488a-3d2d-4ffc-88ca-80469a4debc3', personhood_denial_forfeits_expression_protection, deontological).
narrative_ontology:cs_axiom('3560488a-3d2d-4ffc-88ca-80469a4debc3', secondary, demonstrated_harm_not_required_for_dignity_restriction).
narrative_ontology:cs_axiom_status(demonstrated_harm_not_required_for_dignity_restriction, holdable).
narrative_ontology:cs_axiom_grounding('3560488a-3d2d-4ffc-88ca-80469a4debc3', demonstrated_harm_not_required_for_dignity_restriction, deontological).
narrative_ontology:cs_reference_frame('3560488a-3d2d-4ffc-88ca-80469a4debc3', personhood_priority_over_expression).
narrative_ontology:cs_drift_state('3560488a-3d2d-4ffc-88ca-80469a4debc3', contemporary_platform_speech_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3560488a-3d2d-4ffc-88ca-80469a4debc3', '').
narrative_ontology:cs_kernel_id(speech_harm_boundary__dignity_reading, speech_harm_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_harm_boundary__dignity_reading, targeted_group_members).
narrative_ontology:constraint_beneficiary(speech_harm_boundary__dignity_reading, dignity_adjudicating_courts).
narrative_ontology:constraint_victim(speech_harm_boundary__dignity_reading, denial_ideologue_defendants).
narrative_ontology:constraint_victim(speech_harm_boundary__dignity_reading, hate_speech_defendants).
narrative_ontology:constraint_victim(speech_harm_boundary__dignity_reading, dissident_scholars_and_journalists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(speech_harm_boundary__dignity_reading, platform_intermediaries).
narrative_ontology:constraint_vindicates(speech_harm_boundary__dignity_reading, equal_personhood_principle).
narrative_ontology:constraint_vindicates(speech_harm_boundary__dignity_reading, militant_democracy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Members of groups whose personhood is denied by the restricted speech. They receive the protection: prosecutions, takedowns, and civil remedies against denial and defamation, and a public environment in which their standing is not openly contested. They do not administer the standard and cannot control its content; when courts widen or narrow what counts as a dignity violation, their protection moves with it. Their exit from being targeted is what the arrangement promises, and it is partial at best.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, targeted_group_members, beneficiary,
    organized, generational, constrained, national).

% Constitutional and appellate courts decide what counts as a dignity violation, whether an exclusion is categorical or subject to proportionality, and how the dignity standard interacts with the expression guarantee. The scope of the arrangement is what they say it is, and their interpretive authority grows as the standard's reach grows. They are bound by the constitutional text (in Germany the dignity clause is unamendable) but hold wide latitude within it.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, dignity_adjudicating_courts, agenda_setter,
    institutional, generational, arbitrage, national).

% Enacts the criminal and civil provisions that define prohibited speech, sets penalties, and delegates enforcement to prosecutors and platforms. It answers to electoral coalitions, and the provisions' scope is a live partisan question. It can amend the statutes but not the constitutional kernel that authorizes them.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, democratic_legislature, agenda_setter,
    institutional, generational, constrained, national).

% Global platforms are legally required to remove prohibited content on notice and to report it. They bear fines for under-removal, costs and user complaints for over-removal, and receive liability shields for good-faith enforcement. They translate the dignity standard into operational rules at a scale no court can review case by case, and their judgments become the effective boundary for most speakers.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, platform_intermediaries, agenda_setter,
    institutional, immediate, constrained, global).
narrative_ontology:stakeholder_secondary_role(speech_harm_boundary__dignity_reading, platform_intermediaries, payer).

% Committed Holocaust deniers and ideologues whose historical claim is constitutive of their worldview. They face criminal penalties, publication seizures, and bans. Deterrence is weak against them precisely because abandoning the claim would mean abandoning their identity; they bear the penalty without changing what they do.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, denial_ideologue_defendants, payer,
    moderate, biographical, identity_locked, national).

% Ordinary speakers, activists, and internet users prosecuted or fined for remarks judged to deny or defame a group. They are not ideologues; most would withdraw the remark had they known it crossed the line. They bear the process costs, the penalty, the reputational consequences, and the uncertainty of a boundary they cannot easily see in advance.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, hate_speech_defendants, payer,
    moderate, biographical, constrained, national).

% Historians, journalists, and political dissidents whose work touches atrocity accounts, group characterization, or state policy and who are prosecuted under dignity provisions (genocide-ideology laws, denigration-of-nation provisions, memory laws). They are not the intended target of the dignity standard, but its open texture reaches them. They bear the process, the penalty risk, and the self-censorship cost, and their cases are the main evidence about where the standard's edge lies.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, dissident_scholars_and_journalists, payer,
    moderate, biographical, constrained, national).

% Writers, academics, and ordinary users who moderate themselves in anticipation of the standard. They never appear as defendants and have no hearing; their objection is never spoken because their speech never happens. They bear the arrangement's cost as foregone expression and foregone knowledge, and their situation is the least visible in the whole structure.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, self_silencing_speakers, excluded,
    powerless, biographical, trapped, national).

% Analyze the doctrine comparatively (US First Amendment absolutism against the German and ECHR dignity frameworks), take no position in the legal proceedings, and have full access to published case law. Their seat is analytical: they can see the structure from outside without bearing its costs or receiving its protection.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__dignity_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_harm_boundary__dignity_reading, dignity_adjudicating_courts).
narrative_ontology:fixing_cost_class(speech_harm_boundary__dignity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles the boundary of public discourse in advance: which speech acts deny another's standing as a person and are therefore removed from protected circulation. It coordinates the expectations of speakers, platforms, courts, and members of targeted groups about what will be said, what will be enforced, and what standing each party can count on.
% TRANSFER_FUNCTION: Moves expressive freedom and penal exposure: defendants lose liberty, money, and publication access; courts acquire the authority to define the boundary; platforms receive liability shields in exchange for enforcement; targeted groups receive protection and standing.
% ABSENT_VOICES: The prospective speaker who never speaks is absent: the chilling effect has no defendant and no hearing, and only the self-silencing seat would testify to it. Also absent are the absolutist objectors, heard in litigation but not in the constitutional settlement, and the dissenting members of targeted groups, who are not represented by the organizations that claim to speak for them. Dissident defendants from other jurisdictions are absent from the adjudicating courts' own record because their cases are decided elsewhere.
% DISAPPEARANCE_RATIONALE: If the exclusions vanished overnight, prosecutors would drop pending cases, platforms would recalibrate removal rules, denial publications would re-enter circulation, and constitutional courts would lose a central interpretive domain. The underlying social conflicts would persist, but the legal, platform, and institutional arrangements built around the standard would reorganize immediately.
% FOUNDING_PROBLEM: How a democracy committed to equal personhood should respond to movements that use expressive freedom to attack the personhood of groups and to undermine the order that protects them (militant democracy; Article 1 GG; ECHR Article 17). The problem was to preserve the expressive conditions of democracy without allowing them to be used to destroy the standing of some participants.
% FOUNDING_PROBLEM_CORROBORATION: Constitutional historians and the post-war legislative record in Germany and the European human-rights system attest the militant-democracy origin from outside the benefiting parties. Whether the problem is still live is disputed: courts and targeted-group advocates attest it is (online hate, denial propaganda); free-speech litigators, dissident defendants, and comparative-law scholars attest that the original anti-totalitarian rationale has expanded into a general dignity-policing function with selective enforcement. No independent empirical consensus exists on protective efficacy.
narrative_ontology:disappearance_verdict(speech_harm_boundary__dignity_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_harm_boundary__dignity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_harm_boundary__dignity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_harm_boundary__dignity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_harm_boundary__dignity_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_harm_boundary__dignity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(speech_harm_boundary__dignity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(speech_harm_boundary__dignity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.72) because the constraint imposes criminal liability and publication bans on a content-defined class of speech, and because enforcement is delegated to platforms whose operational rules bind far more speakers than any court. Suppression is higher (0.78) because persistence depends on the state's coercive apparatus and the platform layer, not on speakers' consent. Theater is moderate-low (0.28): adjudication is real, but the series peaks at 0.31 and falls to 0.28 as appellate courts narrowed some applications while platform moderation grew more performative. Accessibility collapse (0.62) reflects that the prohibited content has no legal substitute: the same meaning cannot be expressed another way. Resistance (0.58) is the visible doctrinal and political opposition from absolutism, academic critique, and dissident defendants. The claim is tangled_rope: a genuine coordination function (equal civic standing) and a genuine asymmetric transfer (penal exposure, selective enforcement, institutional authority) run through the same structure. All three tracked metrics share one time grid so each is authored at every examined point; the claim and the metrics are authored independently, and where the engine computes a different per-seat type, that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the constitutional court's seat the constraint presents as an inviolable structural fact: dignity is unamendable, and the exclusions follow from it rather than from policy choice. From targeted group members' seats it is coordination that works, if imperfectly. From defendants' seats â especially the identity-locked ideologue's â it is unilateral imposition with no exit. From platforms' it is a compliance regime with fines on both sides. From the self-silencing speaker's it is an invisible ceiling that never becomes a case. The engine computes these differences from power, exit, scope, and directionality; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Targeted group members and adjudicating courts are declared beneficiaries: the first receive protection, the second interpretive authority, and both sit near the beneficiary end (the courts' arbitrage exit keeps them mobile within the structure). Defendants are declared victims: the ideologue's identity-locked exit pushes directionality toward the full-target end because the penalty cannot be avoided by changing behavior, while the ordinary defendant and the dissident scholar sit at constrained exit with high directionality. Platforms are dual: they administer and they pay, and their global scope amplifies effective extraction. Self-silencing speakers bear cost without entering the victims array because they are never a party; their position is carried by the excluded role and the chilling-effect analysis.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint can be misread in both directions. Read from the absolutist seat it looks like pure extraction: a state power to punish viewpoint with the protective story as cover. Read from the dignity seat it looks like pure coordination: a community defending its members' standing. The tangled classification forces both halves to be held at once, and the metrics (high extraction, high suppression, real but uneven enforcement) keep the protective story from being accepted at face value. The founding-problem interview is left contested rather than resolved: the original anti-totalitarian mandate may be partly outlived, but the evidence for that is the same beneficiary testimony the R5 consumer is designed to distrust, and the independent evidence is mixed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement in the speech_harm_boundary kernel located, and what does this reading (dignity_reading) hold fixed?',
    'Comparative reading of the sibling constraints (speech_harm_boundary__absolutist_reading, speech_harm_boundary__harm_balancing_reading): the kernel commitment (speech is protectable) is shared; the readings differ on the boundary''s FORM (categorical vs. threshold vs. proportional) and its LOCUS (the speech act''s personhood-denial vs. demonstrated harm vs. an extreme harm threshold).',
    'If the disagreement is located in the form of the boundary rather than its level, the readings are not points on one scale. A framework could hold a categorical rule for one domain and balancing for another, which changes how the family''s relations should be typed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across the three readings.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if this kernel were read through a sibling reading instead?',
    'Generate the same scenario under absolutist_reading and harm_balancing_reading: under absolutism the categorical exclusions disappear (low suppression, low extraction for speakers, near-zero victims); under harm balancing the exclusions become case-by-case (lower suppression, higher variance, victims contingent on proof).',
    'The dignity reading''s high suppression and categorical structure are reading-specific, not kernel-necessary; extraction for the same speech act differs by reading, which is the reading-indexed property the corpus measures.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between this reading and its siblings.').

omega_variable(
    dignity_standard_determinacy,
    'Is ''personhood-denying'' an operational standard, or an open texture filled by the adjudicator''s judgment?',
    'Outcome comparison across cases with similar speech content but different defendants; analysis of reversals where appellate courts held a denial conviction disproportionate.',
    'If indeterminate, the categorical exclusion is functionally a discretionary power to police viewpoint: effective extraction from speakers rises while victim protection becomes contingent on who is speaking.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dignity_standard_determinacy, conceptual, 'Determinacy of the dignity standard.').

omega_variable(
    victim_protection_efficacy,
    'Do the exclusions measurably improve the conditions of targeted groups, or is the protective function largely symbolic?',
    'Empirical study of hate-crime and exposure outcomes in jurisdictions with and without such bans, controlling for platform policy and social norms.',
    'If efficacy is low, the coordination half of the story is cover and the constraint moves toward pure extraction; if high, the tangled structure is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_protection_efficacy, empirical, 'Whether the protective function is real.').

omega_variable(
    selective_enforcement,
    'Are prosecutions disproportionately directed at politically disfavored speakers rather than at the protected groups'' actual antagonists?',
    'Audit of prosecution and platform-removal datasets by defendant identity and political position.',
    'If selective, directionality for the defendant seats shifts toward the full-target end and the classification moves toward pure extraction; if uniform, the hybrid reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selective_enforcement, empirical, 'Selectivity of enforcement.').

omega_variable(
    platform_delegation,
    'Does delegating enforcement to private platforms change the constraint''s structure?',
    'Compare error rates, appeal rights, and removal volumes between platform enforcement and court adjudication.',
    'If the platform layer dominates, suppression is exercised without the courts'' procedural checks and the effective constraint is a different one (a private speech regime) than the constitutional reading describes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(platform_delegation, empirical, 'Effect of platform delegation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_harm_boundary__dignity_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_harm_boundary__dignity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(spee_tr_t15, speech_harm_boundary__dignity_reading, theater_ratio, 15, 0.15).
narrative_ontology:measurement(spee_tr_t30, speech_harm_boundary__dignity_reading, theater_ratio, 30, 0.19).
narrative_ontology:measurement(spee_tr_t45, speech_harm_boundary__dignity_reading, theater_ratio, 45, 0.24).
narrative_ontology:measurement(spee_tr_t60, speech_harm_boundary__dignity_reading, theater_ratio, 60, 0.31).
narrative_ontology:measurement(spee_tr_t75, speech_harm_boundary__dignity_reading, theater_ratio, 75, 0.28).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_harm_boundary__dignity_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(spee_be_t15, speech_harm_boundary__dignity_reading, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(spee_be_t30, speech_harm_boundary__dignity_reading, base_extractiveness, 30, 0.6).
narrative_ontology:measurement(spee_be_t45, speech_harm_boundary__dignity_reading, base_extractiveness, 45, 0.67).
narrative_ontology:measurement(spee_be_t60, speech_harm_boundary__dignity_reading, base_extractiveness, 60, 0.71).
narrative_ontology:measurement(spee_be_t75, speech_harm_boundary__dignity_reading, base_extractiveness, 75, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(spee_su_t0, speech_harm_boundary__dignity_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(spee_su_t15, speech_harm_boundary__dignity_reading, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(spee_su_t30, speech_harm_boundary__dignity_reading, suppression_requirement, 30, 0.5).
narrative_ontology:measurement(spee_su_t45, speech_harm_boundary__dignity_reading, suppression_requirement, 45, 0.57).
narrative_ontology:measurement(spee_su_t60, speech_harm_boundary__dignity_reading, suppression_requirement, 60, 0.69).
narrative_ontology:measurement(spee_su_t75, speech_harm_boundary__dignity_reading, suppression_requirement, 75, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_harm_boundary__dignity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_harm_boundary__dignity_reading, speech_harm_boundary__absolutist_reading).
narrative_ontology:affects_constraint(speech_harm_boundary__dignity_reading, speech_harm_boundary__harm_balancing_reading).

% DUAL FORMULATION NOTE:
% The speech_harm_boundary kernel decomposes into three readings of one contested commitment: absolutist, dignity, and harm-balancing. Each is a separate constraint with its own extraction, suppression, and stakeholder set; they are linked as a family rather than merged into one story with a measurement parameter. Differences among them are reading-indexed values over the same kernel, not observer effects on one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
