% ============================================================================
% CONSTRAINT STORY: beta_designation_doctrine__expansive_shield_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_beta_designation_doctrine__expansive_shield_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: beta_designation_doctrine__expansive_shield_reading
 *   human_readable: Beta Designation as Comprehensive Liability Waiver (Expansive Shield Reading)
 *   domain: technology_law/software_liability/consumer_protection
 *
 * SUMMARY:
 *   Beta designation is the practice of shipping software under a pre-release
 *   label with a warranty disclaimer attached to it. This constraint is the
 *   expansive shield reading of the beta-designation kernel: the label is a
 *   comprehensive waiver of defect liability, it may remain in force
 *   indefinitely, and it applies to every software context, including
 *   medical, financial, and safety-critical systems. Under this reading no
 *   testing phase, duration limit, or subject-matter exclusion conditions the
 *   waiver; accepting the terms once is enough. The metrics describe the
 *   arrangement this reading governs, not the reading's normative
 *   endorsement. Extraction is high because defect costs are externalized
 *   onto users and onto third parties who never see the license; suppression
 *   is substantial because the terms are non-negotiable clickwrap and the
 *   label is frequently invisible in embedded software; the theater ratio
 *   rises across the interval as the testing justification and the testing
 *   practice diverge. Claim and metrics are authored independently: the claim
 *   is that a genuine coordination function (public testing, staged risk,
 *   informed early access) coexists with asymmetric extraction, and the
 *   engine computes each seat's classification from the structural data.
 *
 * KEY AGENTS:
 *   - software_developers: primary agenda-setter and beneficiary (organized/mobile) â write the designation and collect the avoided liability
 *   - software_users: primary payer (moderate/constrained) â accept the terms and absorb defect costs
 *   - downstream_third_parties: payer without privity (powerless/trapped) â harmed by defects but never party to the waiver
 *   - sophisticated_beta_testers: beneficiary and secondary payer (moderate/mobile) â knowingly trade instability for early access
 *   - consumer_protection_regulators: analytical observer (institutional/analytical) â enforce unfairness limits within a bounded jurisdiction
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(beta_designation_doctrine__expansive_shield_reading, 0.82).
domain_priors:suppression_score(beta_designation_doctrine__expansive_shield_reading, 0.72).
domain_priors:theater_ratio(beta_designation_doctrine__expansive_shield_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(beta_designation_doctrine__expansive_shield_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(beta_designation_doctrine__expansive_shield_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(beta_designation_doctrine__expansive_shield_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(beta_designation_doctrine__expansive_shield_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(beta_designation_doctrine__expansive_shield_reading, tangled_rope).
narrative_ontology:human_readable(beta_designation_doctrine__expansive_shield_reading, "Beta Designation as Comprehensive Liability Waiver (Expansive Shield Reading)").
narrative_ontology:topic_domain(beta_designation_doctrine__expansive_shield_reading, "technology_law/software_liability/consumer_protection").

domain_priors:requires_active_enforcement(beta_designation_doctrine__expansive_shield_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(beta_designation_doctrine__expansive_shield_reading, '54d910a6-6257-46dd-8205-9096571840c5').
narrative_ontology:cs_kernel_codification('54d910a6-6257-46dd-8205-9096571840c5', fixed_text).
narrative_ontology:cs_authority_grounding('54d910a6-6257-46dd-8205-9096571840c5', extraction).
narrative_ontology:cs_interpretation_layer_present('54d910a6-6257-46dd-8205-9096571840c5').
narrative_ontology:cs_reading_relation('54d910a6-6257-46dd-8205-9096571840c5', beta_designation_doctrine__narrow_warning_reading, forecloses).
narrative_ontology:cs_reading_relation('54d910a6-6257-46dd-8205-9096571840c5', beta_designation_doctrine__severity_carve_out_reading, coexists_with).
narrative_ontology:cs_axiom('54d910a6-6257-46dd-8205-9096571840c5', foundational, beta_label_is_comprehensive_assumption_of_risk).
narrative_ontology:cs_axiom_status(beta_label_is_comprehensive_assumption_of_risk, holdable).
narrative_ontology:cs_axiom_grounding('54d910a6-6257-46dd-8205-9096571840c5', beta_label_is_comprehensive_assumption_of_risk, conventional).
narrative_ontology:cs_axiom('54d910a6-6257-46dd-8205-9096571840c5', foundational, waiver_scope_is_indifferent_to_duration_and_criticality).
narrative_ontology:cs_axiom_status(waiver_scope_is_indifferent_to_duration_and_criticality, holdable).
narrative_ontology:cs_axiom_grounding('54d910a6-6257-46dd-8205-9096571840c5', waiver_scope_is_indifferent_to_duration_and_criticality, conventional).
narrative_ontology:cs_created_at('54d910a6-6257-46dd-8205-9096571840c5', '').
narrative_ontology:cs_kernel_id(beta_designation_doctrine__expansive_shield_reading, beta_designation_doctrine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__expansive_shield_reading, software_developers).
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__expansive_shield_reading, sophisticated_beta_testers).
narrative_ontology:constraint_victim(beta_designation_doctrine__expansive_shield_reading, software_users).
narrative_ontology:constraint_victim(beta_designation_doctrine__expansive_shield_reading, downstream_third_parties).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(beta_designation_doctrine__expansive_shield_reading, sophisticated_beta_testers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the beta designation into the license, ship under it, and decide when or whether to drop it. Every defect cost avoided by the waiver accrues to them as avoided liability, insurance, and recall expense. They can leave the arrangement at any time by issuing a general-availability release, so the designation's persistence reflects their choice rather than any constraint on them.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__expansive_shield_reading, software_developers, agenda_setter,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(beta_designation_doctrine__expansive_shield_reading, software_developers, beneficiary).

% Accept clickwrap terms to use the software and carry the consequences of its defects: data loss, downtime, security exposure, lost work. They cannot negotiate the clause, often cannot tell which components are beta, and their practical alternative is abandoning software their employer, bank, or device requires. Their recourse after a defect is whatever consumer-protection law still reaches past the waiver.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__expansive_shield_reading, software_users, payer,
    moderate, biographical, constrained, global).

% Never see the license and never assent to it: patients served by hospital software, customers whose payments run through a beta processor, people whose records sit in a beta service. The waiver's costs reach them through failures of software they did not choose. They have no exit because they are not in the relationship at all, and no notice because the designation runs between the developer and the direct user.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__expansive_shield_reading, downstream_third_parties, payer,
    powerless, biographical, trapped, global).

% Seek early access, influence over the roadmap, and free or discounted use in exchange for tolerating instability. They knowingly bear the instability and often gain from it, keep backups, and can leave at any time. They are the one seat for whom the testing story is descriptive rather than a formality.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__expansive_shield_reading, sophisticated_beta_testers, beneficiary,
    moderate, immediate, mobile, global).
narrative_ontology:stakeholder_secondary_role(beta_designation_doctrine__expansive_shield_reading, sophisticated_beta_testers, payer).

% Review standard-form terms for unfairness and deception, bring enforcement actions, and can require that critical software not be disclaimed wholesale. They take complaints from users, read the licenses, and can alter the designation's legal effect, but they do not sit in the transaction and their reach stops at their jurisdiction's border.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__expansive_shield_reading, consumer_protection_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(beta_designation_doctrine__expansive_shield_reading, software_developers).
narrative_ontology:fixing_cost_class(beta_designation_doctrine__expansive_shield_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Let developers ship immature software under a marked pre-release status so that sophisticated users can opt into instability in exchange for early access and influence, and so that defects surface across a wide population before general availability.
% TRANSFER_FUNCTION: Moves defect costs (crashes, data loss, security exposure, and in the limit financial or physical harm) from the developers who shipped the software to the users and third parties who depend on it, in exchange for a label and a clickwrap assent.
% ABSENT_VOICES: Downstream third parties are absent from the contracting relationship entirely and would object that they never assented; injured users without litigation resources are absent in practice; would-be competitors who ship stable software at higher cost are absent from the conversation. Their objection is structural, not incidental: the waiver's reach depends on their not being in the room.
% DISAPPEARANCE_RATIONALE: If the designation stopped operating as a comprehensive waiver overnight, developers would have to internalize defect costs or buy insurance, release schedules would slow or prices would rise, and injured users and third parties would gain a cause of action they currently lack. The software market's risk allocation, not merely its paperwork, is organized around the shield.
% FOUNDING_PROBLEM: Pre-release software was distributed without any legal allocation of the risk of its defects; developers needed to test in public without assuming unlimited liability, and users needed notice that the software was unfinished.
% FOUNDING_PROBLEM_CORROBORATION: Developers attest the problem is still live, citing security patching and continuous deployment. No party outside the benefiting set attests that an indefinite, all-contexts waiver is needed for testing: consumer-protection regulators, plaintiff-side commentators, and independent software-engineering research attest that perpetual beta is a commercial label rather than a testing phase. Corroboration for the live status comes only from the beneficiaries; corroboration for the shifted function comes from outside them.
narrative_ontology:disappearance_verdict(beta_designation_doctrine__expansive_shield_reading, world_rearranges).
narrative_ontology:founding_problem_status(beta_designation_doctrine__expansive_shield_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(beta_designation_doctrine__expansive_shield_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(beta_designation_doctrine__expansive_shield_reading, 'none', 1).
narrative_ontology:epsilon_provenance(beta_designation_doctrine__expansive_shield_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(beta_designation_doctrine__expansive_shield_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(beta_designation_doctrine__expansive_shield_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(beta_designation_doctrine__expansive_shield_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.82 at the interval's end: the waiver shifts essentially all defect costs (data loss, downtime, security exposure, and in the limit physical or financial harm) onto the party least able to inspect the software or bear the loss, while the developer keeps the revenue and drops the liability. Suppression is 0.72: this is not physical coercion but a closed set of alternatives â the terms cannot be negotiated, beta status is often undisclosed or permanent, and much software is mandatory by employment, banking, or medical context. Accessibility collapse is 0.65 because once a user understands the clause there is usually nothing to do about it short of not using essential software. Resistance is 0.48: regulators and some courts push back, but enforcement is jurisdiction-bound and complaint-driven. Theater is 0.58 and rising: the testing function is real in some releases and purely nominal in others (perpetual beta), so a growing share of the label's activity is the liability shield rather than the test. The series runs on one shared time grid (0, 5, 10, 15, 20, 25, 30) so every metric is authored at every examined point, and the endpoint values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the developer seat the designation is a legitimate allocation of risk: the user is warned, the user clicks, the user may stop. From the direct-user seat the same structure is a take-it-or-leave-it term attached to software they cannot avoid, with recourse that ends at the waiver. From the third-party seat it is invisible exposure: no notice, no assent, no exit. The engine computes these divergent per-seat classifications from power, exit options, and beneficiary/victim position; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   software_developers sit near the beneficiary end (low d): avoided liability, insurance, and recall exposure accrue to them, and they can drop the label at will. software_users sit near the target end (high d): they bear defect costs with constrained exit. downstream_third_parties sit nearest full target (highest d): powerless, trapped, and not even in the contracting relationship. sophisticated_beta_testers sit near symmetric (d about 0.5): they receive early access and influence but knowingly carry instability, and they can leave. consumer_protection_regulators are analytical: neither collecting nor paying, with an institutional mandate that can change the constraint's legal effect across a limited scope.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the beta designation is still a testing coordination or has become a liability shield wearing a testing label. Reading it as pure extraction would miss the real coordination in genuine beta programs: defect discovery, staged exposure, informed early access. Reading it as pure coordination would miss that the expansive reading requires no test at all: the waiver is comprehensive, indefinite, and context-blind, so the label's persistence is explained by the shielded liability rather than by any testing function. The hybrid classification keeps both facts visible, and the perpetual-beta omega tracks the possibility that the coordination half atrophies: if the label becomes permanent, the same structure computes closer to pure extraction, and the engine's per-seat computation shows that drift rather than the label's self-description.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the beta-designation kernel does a given jurisdiction or contract actually instantiate?',
    'Comparative reading of license text, statutes, and case law across jurisdictions, classifying each into one of the three readings.',
    'The reading determines the victim set and the extraction value: the expansive reading puts users and third parties in the victim set with no carve-outs, the severity carve-out removes critical systems from the waiver, and the narrow reading preserves base liability.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer structure: this constraint is one reading of the beta_designation_doctrine kernel.').

omega_variable(
    perpetual_beta_duration,
    'Does the beta designation ever terminate in practice, or does the expansive reading authorize a permanent label?',
    'Longitudinal sample of products carrying the beta label, measuring time to general availability and the share that never exit beta.',
    'If the label is permanent in practice, the testing coordination function has atrophied and the arrangement moves from hybrid coordination/extraction toward pure extraction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(perpetual_beta_duration, empirical, 'Whether indefinite duration is theoretical or the operating norm.').

omega_variable(
    waiver_enforceability_truncation,
    'Do courts and regulators actually enforce a comprehensive, indefinite, all-contexts waiver, or do unconscionability, public policy, and mandatory consumer law truncate it?',
    'Case-law and enforcement survey across jurisdictions, comparing the reading''s stated scope to the remedies actually granted.',
    'If the text is regularly truncated, effective extraction is lower than the doctrine''s stated scope and the constraint operates closer to the narrow reading than its form suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(waiver_enforceability_truncation, empirical, 'The gap between the reading''s text and its enforcement.').

omega_variable(
    third_party_binding,
    'Can a waiver between developer and direct user bind third parties who never assented?',
    'Doctrinal analysis of privity, strict product liability, and third-party beneficiary rules, compared against outcomes for downstream claimants.',
    'If third parties are not bound, the victim set narrows to direct users and the extraction on the powerless seat is mediated rather than direct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(third_party_binding, conceptual, 'Whether the waiver reaches parties outside the contracting relationship.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(beta_designation_doctrine__expansive_shield_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(beta_tr_t0, beta_designation_doctrine__expansive_shield_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(beta_tr_t5, beta_designation_doctrine__expansive_shield_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(beta_tr_t10, beta_designation_doctrine__expansive_shield_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(beta_tr_t15, beta_designation_doctrine__expansive_shield_reading, theater_ratio, 15, 0.38).
narrative_ontology:measurement(beta_tr_t20, beta_designation_doctrine__expansive_shield_reading, theater_ratio, 20, 0.46).
narrative_ontology:measurement(beta_tr_t25, beta_designation_doctrine__expansive_shield_reading, theater_ratio, 25, 0.53).
narrative_ontology:measurement(beta_tr_t30, beta_designation_doctrine__expansive_shield_reading, theater_ratio, 30, 0.58).

% Extraction over time
narrative_ontology:measurement(beta_be_t0, beta_designation_doctrine__expansive_shield_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(beta_be_t5, beta_designation_doctrine__expansive_shield_reading, base_extractiveness, 5, 0.52).
narrative_ontology:measurement(beta_be_t10, beta_designation_doctrine__expansive_shield_reading, base_extractiveness, 10, 0.6).
narrative_ontology:measurement(beta_be_t15, beta_designation_doctrine__expansive_shield_reading, base_extractiveness, 15, 0.68).
narrative_ontology:measurement(beta_be_t20, beta_designation_doctrine__expansive_shield_reading, base_extractiveness, 20, 0.74).
narrative_ontology:measurement(beta_be_t25, beta_designation_doctrine__expansive_shield_reading, base_extractiveness, 25, 0.79).
narrative_ontology:measurement(beta_be_t30, beta_designation_doctrine__expansive_shield_reading, base_extractiveness, 30, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(beta_su_t0, beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(beta_su_t5, beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 5, 0.55).
narrative_ontology:measurement(beta_su_t10, beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(beta_su_t15, beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 15, 0.64).
narrative_ontology:measurement(beta_su_t20, beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement(beta_su_t25, beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 25, 0.7).
narrative_ontology:measurement(beta_su_t30, beta_designation_doctrine__expansive_shield_reading, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(beta_designation_doctrine__expansive_shield_reading, information_standard).
narrative_ontology:affects_constraint(beta_designation_doctrine__expansive_shield_reading, narrow_warning_reading).
narrative_ontology:affects_constraint(beta_designation_doctrine__expansive_shield_reading, severity_carve_out_reading).

% DUAL FORMULATION NOTE:
% The beta_designation_doctrine kernel decomposes into three readings of the same designation clause. Each reading is a separate constraint with its own extraction value and victim set; this file instantiates the expansive shield reading and links to its family members.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
