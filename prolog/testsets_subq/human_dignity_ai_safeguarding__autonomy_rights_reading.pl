% ============================================================================
% CONSTRAINT STORY: human_dignity_ai_safeguarding__autonomy_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_human_dignity_ai_safeguarding__autonomy_rights_reading, []).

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
 *   constraint_id: human_dignity_ai_safeguarding__autonomy_rights_reading
 *   human_readable: Human Dignity as Autonomy, Rationality, and Rights in AI Safeguarding (Autonomy-Rights Reading)
 *   domain: theological_ethics/technology_governance/philosophical_anthropology
 *
 * SUMMARY:
 *   In AI governance, human dignity is the kernel around which safeguarding
 *   obligations are organized, and this story is the autonomy-rights reading
 *   of it: dignity is grounded in the person's capacity for
 *   self-determination, reason, and claimable rights rather than in a prior
 *   divine relation. It is the dominant secular reading in regulatory
 *   instruments, where it appears as transparency, consent,
 *   non-discrimination, human oversight, and prohibitions on manipulation,
 *   and it is the vocabulary in which labor and privacy protections are
 *   claimed. It is one reading among siblings: the imago dei reading grounds
 *   dignity in the inviolable image of God, equal in all persons prior to
 *   capability, and the posthumanist reading declines to fix the human as a
 *   limit. The contest is not about whether dignity protects persons but
 *   about what grounds the protection and therefore who counts.
 *   Extractiveness here is assessed by this reading's own lights against the
 *   standing arrangement (the existing safeguarding framework), not against
 *   the arrangement the reading would prefer. The arrangement does genuine
 *   coordination work and also concentrates interpretive authority while
 *   licensing the override of persons judged non-rational; the metrics
 *   describe that operation, the claimed type states what the structure is,
 *   and the two are authored independently.
 *
 * KEY AGENTS:
 *   - human_rights_regulators: agenda setter and authority collector (institutional/mobile) - administer the meaning of dignity in AI law
 *   - ai_system_developers: beneficiary under compliance burden (institutional/constrained) - gain legitimacy, bear documentation cost
 *   - individual_users: protected and burdened (moderate/constrained) - receive rights, perform consent labor
 *   - cognitively_disabled_persons: primary target (powerless/trapped) - judged against a capacity standard they may not meet
 *   - ai_data_workers: target outside the consent frame (powerless/constrained) - supply the labor the systems rest on
 *   - theological_dignity_advocates: excluded constituency (organized/constrained) - hold a prior-to-capacity account
 *   - ai_ethics_researchers: analytical observer (analytical/analytical) - study the exclusions without bearing their cost
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(human_dignity_ai_safeguarding__autonomy_rights_reading, 0.46).
domain_priors:suppression_score(human_dignity_ai_safeguarding__autonomy_rights_reading, 0.44).
domain_priors:theater_ratio(human_dignity_ai_safeguarding__autonomy_rights_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(human_dignity_ai_safeguarding__autonomy_rights_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(human_dignity_ai_safeguarding__autonomy_rights_reading, suppression_requirement, 0.44).
narrative_ontology:constraint_metric(human_dignity_ai_safeguarding__autonomy_rights_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(human_dignity_ai_safeguarding__autonomy_rights_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(human_dignity_ai_safeguarding__autonomy_rights_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(human_dignity_ai_safeguarding__autonomy_rights_reading, tangled_rope).
narrative_ontology:human_readable(human_dignity_ai_safeguarding__autonomy_rights_reading, "Human Dignity as Autonomy, Rationality, and Rights in AI Safeguarding (Autonomy-Rights Reading)").
narrative_ontology:topic_domain(human_dignity_ai_safeguarding__autonomy_rights_reading, "theological_ethics/technology_governance/philosophical_anthropology").

domain_priors:requires_active_enforcement(human_dignity_ai_safeguarding__autonomy_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(human_dignity_ai_safeguarding__autonomy_rights_reading, 'c08f0e45-c989-4a62-898a-1c9115b8b3c8').
narrative_ontology:cs_kernel_codification('c08f0e45-c989-4a62-898a-1c9115b8b3c8', formalized).
narrative_ontology:cs_authority_grounding('c08f0e45-c989-4a62-898a-1c9115b8b3c8', lineage).
narrative_ontology:cs_interpretation_layer_present('c08f0e45-c989-4a62-898a-1c9115b8b3c8').
narrative_ontology:cs_reading_relation('c08f0e45-c989-4a62-898a-1c9115b8b3c8', human_dignity_ai_safeguarding__imago_dei_reading, coexists_with).
narrative_ontology:cs_reading_relation('c08f0e45-c989-4a62-898a-1c9115b8b3c8', human_dignity_ai_safeguarding__posthumanist_reading, influences).
narrative_ontology:cs_axiom('c08f0e45-c989-4a62-898a-1c9115b8b3c8', foundational, dignity_grounded_in_rational_autonomy).
narrative_ontology:cs_axiom_status(dignity_grounded_in_rational_autonomy, holdable).
narrative_ontology:cs_axiom_grounding('c08f0e45-c989-4a62-898a-1c9115b8b3c8', dignity_grounded_in_rational_autonomy, deontological).
narrative_ontology:cs_axiom('c08f0e45-c989-4a62-898a-1c9115b8b3c8', foundational, dignity_realized_as_claimable_rights).
narrative_ontology:cs_axiom_status(dignity_realized_as_claimable_rights, holdable).
narrative_ontology:cs_axiom_grounding('c08f0e45-c989-4a62-898a-1c9115b8b3c8', dignity_realized_as_claimable_rights, conventional).
narrative_ontology:cs_axiom('c08f0e45-c989-4a62-898a-1c9115b8b3c8', secondary, consent_operationalizes_autonomy).
narrative_ontology:cs_axiom_status(consent_operationalizes_autonomy, holdable).
narrative_ontology:cs_axiom_grounding('c08f0e45-c989-4a62-898a-1c9115b8b3c8', consent_operationalizes_autonomy, instrumental).
narrative_ontology:cs_reference_frame('c08f0e45-c989-4a62-898a-1c9115b8b3c8', rational_agency_rights_framework).
narrative_ontology:cs_drift_state('c08f0e45-c989-4a62-898a-1c9115b8b3c8', algorithmic_mediation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c08f0e45-c989-4a62-898a-1c9115b8b3c8', '').
narrative_ontology:cs_kernel_id(human_dignity_ai_safeguarding__autonomy_rights_reading, human_dignity_ai_safeguarding).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(human_dignity_ai_safeguarding__autonomy_rights_reading, human_rights_regulators).
narrative_ontology:constraint_beneficiary(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_system_developers).
narrative_ontology:constraint_beneficiary(human_dignity_ai_safeguarding__autonomy_rights_reading, individual_users).
narrative_ontology:constraint_victim(human_dignity_ai_safeguarding__autonomy_rights_reading, cognitively_disabled_persons).
narrative_ontology:constraint_victim(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_data_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_system_developers).
narrative_ontology:constraint_victim(human_dignity_ai_safeguarding__autonomy_rights_reading, individual_users).
narrative_ontology:constraint_vindicates(human_dignity_ai_safeguarding__autonomy_rights_reading, dignity_claimable_against_institutions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the meaning of human dignity in AI law, translating it into transparency, consent, non-discrimination, and human-oversight duties. Decides which systems count as dignity-violating and which safeguards are adequate. Draws jurisdiction, budget, and standing from being the recognized guardian of the concept; hears the other seats through formal comment channels, consultations, and litigation.
narrative_ontology:constraint_stakeholder(human_dignity_ai_safeguarding__autonomy_rights_reading, human_rights_regulators, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(human_dignity_ai_safeguarding__autonomy_rights_reading, human_rights_regulators, beneficiary).

% Must document training data, obtain consent where required, run impact assessments, and demonstrate human oversight before deployment. A documented rights process confers legitimacy on the deployment and compliance capacity favors large firms over small ones. They can shape technical definitions through standards bodies and lobbying, and can move some operations, but cannot reach users at scale without satisfying the regulators.
narrative_ontology:constraint_stakeholder(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_system_developers, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_system_developers, payer).

% Receive transparency notices, consent dialogs, and rights to explanation and complaint. Formally sovereign over their data and choices; practically confronted with take-it-or-leave-it terms and interfaces tuned to produce assent. They gain real protection where a regulator enforces, and bear the labor of exercising rights one interaction at a time, with refusal rarely changing the outcome.
narrative_ontology:constraint_stakeholder(human_dignity_ai_safeguarding__autonomy_rights_reading, individual_users, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(human_dignity_ai_safeguarding__autonomy_rights_reading, individual_users, payer).

% Their standing as dignity-bearers is measured against a rationality-and-autonomy standard they may be judged not to meet. Decisions about them are made by substitutes, guardians, and increasingly by automated risk tools operating in their interest, often in the language of safeguarding. Resistance is read as incapacity; the same framework that protects others licenses the override of their expressed wishes.
narrative_ontology:constraint_stakeholder(human_dignity_ai_safeguarding__autonomy_rights_reading, cognitively_disabled_persons, payer,
    powerless, biographical, trapped, national).

% Label, filter, and clean the data that makes the systems possible, often through opaque contracting chains. The reading's labor protections are aimed at end users and employees of record; these workers sit outside the consent frame and often outside the jurisdictions that enforce it. Their exit is another contract in the same chain.
narrative_ontology:constraint_stakeholder(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_data_workers, payer,
    powerless, biographical, constrained, global).

% Hold that dignity is conferred prior to capacity and therefore cannot be lost by those who lack reason or autonomy. They are structurally outside the regulatory definition, which is deliberately secular, and can participate only by translating their claims into rights vocabulary. They argue that a capacity-based criterion makes the most vulnerable the first to be overridden.
narrative_ontology:constraint_stakeholder(human_dignity_ai_safeguarding__autonomy_rights_reading, theological_dignity_advocates, excluded,
    organized, civilizational, constrained, global).

% Study the framework's exclusions from inside the academy, publishing on relational autonomy, disability, and labor in AI supply chains. Their concepts enter regulatory consultations slowly. They neither collect from the arrangement nor bear its costs directly.
narrative_ontology:constraint_stakeholder(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_ethics_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(human_dignity_ai_safeguarding__autonomy_rights_reading, ai_system_developers).
narrative_ontology:fixing_cost_class(human_dignity_ai_safeguarding__autonomy_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, enforceable normative vocabulary that many institutions can coordinate on when constraining AI systems: what counts as a harm to persons, what consent requires, what transparency is owed, and which limits are non-negotiable. It lets strangers, courts, firms, and engineers converge on the same expectations without agreeing on a metaphysics.
% TRANSFER_FUNCTION: Moves interpretive authority and compliance obligations: from developers and users toward regulatory, legal, and standards institutions; from persons judged non-rational toward guardians and administrators; and legitimacy toward the firms that can afford to document their compliance. Labor value in the training pipeline moves from data workers to the deploying firms.
% ABSENT_VOICES: Cognitively disabled persons who cannot speak in the rational-agent register, data workers outside the consent frame, future persons, and the constituencies of the sibling readings (imago dei and posthumanist). They would object that the criterion is capability-based, that labor is invisible to consent, and that the human is fixed in advance rather than left open.
% DISAPPEARANCE_RATIONALE: If the autonomy-rights dignity constraint vanished, AI governance would lose its widest normative anchor: courts, regulators, and ethics boards would fall back on product safety and contract, consent and transparency duties would lose their legal basis, and protection for the vulnerable would depend on discretionary policy rather than claimable rights. Something would be lost as well as gained: the capacity-based exclusion of non-rational persons would no longer be underwritten by the dignity criterion, but neither would their protection.
% FOUNDING_PROBLEM: Industrial and biomedical technology produced harms no contract could reach and no sovereign could adequately police. A normative basis was needed that protected persons independently of their utility and that could be claimed against institutions rather than begged from them.
% FOUNDING_PROBLEM_CORROBORATION: Human rights courts, disability rights organizations, and labor advocates all attest that the problem, protecting persons against institutionally mediated technology, remains live. Disability advocates contest that the autonomy-rights solution addresses it, arguing the rationality premise is itself part of the harm; data workers attest it persists outside the consent frame. No corroboration from outside the benefiting parties supports the claim that the problem is solved.
narrative_ontology:disappearance_verdict(human_dignity_ai_safeguarding__autonomy_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(human_dignity_ai_safeguarding__autonomy_rights_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(human_dignity_ai_safeguarding__autonomy_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(human_dignity_ai_safeguarding__autonomy_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(human_dignity_ai_safeguarding__autonomy_rights_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(human_dignity_ai_safeguarding__autonomy_rights_reading_tests).
:- end_tests(human_dignity_ai_safeguarding__autonomy_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness sits at 0.46: the framework's asymmetric element is interpretive authority over who counts as a dignity-bearer plus the exclusion of those who fail the rationality test, not a crude rent. Suppression is 0.44 - soft rather than violent: consent design, guardianship, exclusion from the definitional conversation, and the reading of resistance as incapacity. Theater is 0.36 and rising: transparency notices, consent dialogs, and ethics review boards frequently certify rather than constrain deployment. Accessibility collapse is 0.5 - alternatives (relational autonomy, theological grounding, posthumanist extension) remain intellectually available but are pushed out of the regulatory space where the definition is made. Resistance is 0.42, carried by disability advocates, labor organizers, and the excluded theological seat. The temporal series run on a single shared grid of six time points so that every metric is authored at every examined moment; the rising curves describe a framework consolidating while its protective function drifts behind its codification.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat the arrangement is a working rights infrastructure that is slowly being made more protective; from the disabled person's seat the same infrastructure is the machinery that overrides expressed wishes under the name of care; from the developer's seat it is a compliance cost that also legitimizes the product; from the data worker's seat it is largely invisible. The engine computes these divergences from power, exit, and role rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The regulators sit nearest the beneficiary end: they hold the definition and accrue jurisdiction from it, though the override at the moderate seat records that users are genuinely symmetric (real protection, real cost) rather than pure beneficiaries. Developers are beneficiaries of legitimacy but pay compliance, so the beneficiary declaration alone would place them too far toward the beneficiary end; the story accepts that placement and records the ambiguity in the situation text. The two victim groups are targets: disabled persons are trapped and identity-locked to the capacity standard applied to them, data workers are constrained but geographically dispersed and thus less able to contest.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination (rope) with defects or extraction (snare) wearing a rights vocabulary. The answer matters because the framework does coordinate: strangers really do converge on expectations, and some protections really are enforced. But the same structure concentrates authority and excludes by capacity. Naming it a tangled rope keeps both facts load-bearing; calling it a rope would hide the exclusion, and calling it a snare would hide the enforcement that actually protects people. The founding-problem interview corroborates the mixed verdict: the problem is live, but no source outside the benefiting parties attests that the arrangement has solved it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_autonomy_rights,
    'Where does the disagreement between the autonomy-rights reading and its siblings sit structurally?',
    'Compare the three readings of the kernel human_dignity_ai_safeguarding: if the victim sets and the bearer of dignity differ, the disagreement is at the grounding axiom; if they share victims but differ in who adjudicates, it is at the interpretation layer.',
    'If the disagreement is at the grounding axiom, the readings are distinct constraints with distinct extractiveness and must be modeled separately; if only at the interpretation layer, they may be one constraint with a measurement parameter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_autonomy_rights, conceptual, 'This constraint is one reading (autonomy_rights_reading) of the kernel human_dignity_ai_safeguarding; siblings are imago_dei_reading and posthumanist_reading.').

omega_variable(
    rationality_criterion_exclusion,
    'Does grounding dignity in rationality and autonomy exclude persons who lack those capacities, or can rights extend to them anyway?',
    'Track whether AI-mediated safeguarding decisions for cognitively disabled persons rely on the capacity criterion to override expressed wishes; compare with a supported-decision-making standard in the same jurisdiction.',
    'If exclusionary, the victim set expands and effective extraction rises at the powerless seat; if rights extend independently of capacity, the extraction falls mainly on labor and users instead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rationality_criterion_exclusion, empirical, 'Whether the capacity premise actually governs outcomes for non-rational persons.').

omega_variable(
    consent_theater_vs_genuine_autonomy,
    'Is consent in AI systems a genuine exercise of autonomy or a ritual that legitimizes deployment?',
    'Measure whether refusal changes outcomes: compare a cohort that declines against one that assents on the same service.',
    'If consent is ritual, the theater ratio is understated and the coordination function is thinner than claimed; if refusal is effective, the framework''s protective side dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_theater_vs_genuine_autonomy, empirical, 'Whether consent operationalizes autonomy or merely certifies it.').

omega_variable(
    cross_reading_translation,
    'Can the autonomy-rights reading and the imago dei reading be translated into each other without remainder?',
    'Compare how each reading classifies the same hard cases (dementia care, children, synthetic agents, enhanced persons).',
    'If they partition the cases identically, they are one constraint under two vocabularies; if they partition differently, they are separate constraints and the family decomposition stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cross_reading_translation, conceptual, 'Whether the secular and theological groundings differ structurally or only rhetorically.').

omega_variable(
    coordination_extraction_boundary,
    'Is the rights framework''s protective function separable from its capacity-based exclusion, or is the exclusion the price of the protection?',
    'Compare jurisdictions that have adopted supported decision-making with capacity-based ones on outcomes for persons under automated safeguarding tools.',
    'If separable, the exclusion is extractive overhead and the disabled seat looks closer to pure extraction; if inseparable, the exclusion is part of the coordination cost and the tangled structure is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether protection and exclusion are the same mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(human_dignity_ai_safeguarding__autonomy_rights_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(huma_tr_t0, human_dignity_ai_safeguarding__autonomy_rights_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(huma_tr_t6, human_dignity_ai_safeguarding__autonomy_rights_reading, theater_ratio, 6, 0.19).
narrative_ontology:measurement(huma_tr_t12, human_dignity_ai_safeguarding__autonomy_rights_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(huma_tr_t18, human_dignity_ai_safeguarding__autonomy_rights_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(huma_tr_t24, human_dignity_ai_safeguarding__autonomy_rights_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(huma_tr_t30, human_dignity_ai_safeguarding__autonomy_rights_reading, theater_ratio, 30, 0.36).

% Extraction over time
narrative_ontology:measurement(huma_be_t0, human_dignity_ai_safeguarding__autonomy_rights_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(huma_be_t6, human_dignity_ai_safeguarding__autonomy_rights_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(huma_be_t12, human_dignity_ai_safeguarding__autonomy_rights_reading, base_extractiveness, 12, 0.38).
narrative_ontology:measurement(huma_be_t18, human_dignity_ai_safeguarding__autonomy_rights_reading, base_extractiveness, 18, 0.42).
narrative_ontology:measurement(huma_be_t24, human_dignity_ai_safeguarding__autonomy_rights_reading, base_extractiveness, 24, 0.44).
narrative_ontology:measurement(huma_be_t30, human_dignity_ai_safeguarding__autonomy_rights_reading, base_extractiveness, 30, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(huma_su_t0, human_dignity_ai_safeguarding__autonomy_rights_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(huma_su_t6, human_dignity_ai_safeguarding__autonomy_rights_reading, suppression_requirement, 6, 0.31).
narrative_ontology:measurement(huma_su_t12, human_dignity_ai_safeguarding__autonomy_rights_reading, suppression_requirement, 12, 0.34).
narrative_ontology:measurement(huma_su_t18, human_dignity_ai_safeguarding__autonomy_rights_reading, suppression_requirement, 18, 0.37).
narrative_ontology:measurement(huma_su_t24, human_dignity_ai_safeguarding__autonomy_rights_reading, suppression_requirement, 24, 0.4).
narrative_ontology:measurement(huma_su_t30, human_dignity_ai_safeguarding__autonomy_rights_reading, suppression_requirement, 30, 0.44).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(human_dignity_ai_safeguarding__autonomy_rights_reading, identity_coordination).
narrative_ontology:affects_constraint(human_dignity_ai_safeguarding__autonomy_rights_reading, human_dignity_ai_safeguarding__imago_dei_reading).
narrative_ontology:affects_constraint(human_dignity_ai_safeguarding__autonomy_rights_reading, human_dignity_ai_safeguarding__posthumanist_reading).

% DUAL FORMULATION NOTE:
% One constraint family under the kernel human_dignity_ai_safeguarding. The three readings share a referent (the safeguarding arrangement) but differ in the grounding axiom, so their extractiveness values differ by reading rather than by measurement basis: the autonomy-rights reading places the bearer of dignity in rational agency and thus excludes non-rational persons from the core, the imago dei reading places it prior to capability and thus excludes no one by capacity but grounds protection in a relation many parties do not accept, and the posthumanist reading refuses the fixed limit and thus extends the boundary beyond the species. Each is a separate constraint with its own extractiveness and victim set; they should be compared as a family, never averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(human_dignity_ai_safeguarding__autonomy_rights_reading, moderate, 0.55).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
