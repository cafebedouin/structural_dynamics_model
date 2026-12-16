% ============================================================================
% CONSTRAINT STORY: equal_protection_kernel__antisubordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equal_protection_kernel__antisubordination_reading, []).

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
 *   constraint_id: equal_protection_kernel__antisubordination_reading
 *   human_readable: Equal Protection Clause under the Antisubordination Reading
 *   domain: constitutional law / education policy / civil rights
 *
 * SUMMARY:
 *   The Equal Protection Clause of the Fourteenth Amendment, read through an
 *   antisubordination lens, is a constitutional commitment against caste: it
 *   forbids state action that entrenches a hierarchical order and permits
 *   state action that dismantles one. Under this reading the constitutional
 *   injury is subordination, not classification: a measure that classifies
 *   without entrenching hierarchy is not an equal protection problem, while a
 *   formally neutral measure that stabilizes caste is. The story models the
 *   standing equal-protection regime as this reading sees it: a genuinely
 *   coordinating constitutional assurance that has, in operation, preserved
 *   much of the hierarchy it was written to end. Time points in the
 *   measurements are years since 1868, on one shared grid.
 *
 * KEY AGENTS:
 *   - historically_subordinated_groups: Beneficiary seat (organized/constrained) - the caste groups the clause names as its intended beneficiaries
 *   - subordinated_caste_students: Primary target (powerless/trapped) - bears the caste order's educational costs
 *   - remedial_program_beneficiaries: Target (moderate/constrained) - holds a reversible, litigated good
 *   - majority_group_claimants: Beneficiary of the standing doctrine (powerful/mobile) - collects the distributional gains of blocked remediation
 *   - federal_judiciary: Agenda setter (institutional/constrained) - interprets the clause and sets the injury definition
 *   - state_education_administrators: Agenda setter (institutional/constrained) - designs districts and admissions rules under liability
 *   - civil_rights_advocates: Agenda setter (organized/mobile) - presses the antisubordination account across forums
 *   - undocumented_students: Excluded seat (powerless/trapped) - barred from the conversation and much of the system
 *   - comparative_constitutional_courts: Analytical observer (analytical/analytical) - supplies the comparative mirror
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_kernel__antisubordination_reading, 0.7).
domain_priors:suppression_score(equal_protection_kernel__antisubordination_reading, 0.72).
domain_priors:theater_ratio(equal_protection_kernel__antisubordination_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_kernel__antisubordination_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(equal_protection_kernel__antisubordination_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(equal_protection_kernel__antisubordination_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_kernel__antisubordination_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(equal_protection_kernel__antisubordination_reading, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_kernel__antisubordination_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_kernel__antisubordination_reading, "Equal Protection Clause under the Antisubordination Reading").
narrative_ontology:topic_domain(equal_protection_kernel__antisubordination_reading, "constitutional law / education policy / civil rights").

domain_priors:requires_active_enforcement(equal_protection_kernel__antisubordination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_kernel__antisubordination_reading, '111edbd4-9cc6-4d69-be4e-864edcd36589').
narrative_ontology:cs_kernel_codification('111edbd4-9cc6-4d69-be4e-864edcd36589', fixed_text).
narrative_ontology:cs_authority_grounding('111edbd4-9cc6-4d69-be4e-864edcd36589', lineage).
narrative_ontology:cs_interpretation_layer_present('111edbd4-9cc6-4d69-be4e-864edcd36589').
narrative_ontology:cs_reading_relation('111edbd4-9cc6-4d69-be4e-864edcd36589', equal_protection_kernel__remedial_reading, influences).
narrative_ontology:cs_reading_relation('111edbd4-9cc6-4d69-be4e-864edcd36589', equal_protection_kernel__colorblind_reading, forecloses).
narrative_ontology:cs_axiom('111edbd4-9cc6-4d69-be4e-864edcd36589', foundational, subordination_not_classification_constitutes_the_injury).
narrative_ontology:cs_axiom_status(subordination_not_classification_constitutes_the_injury, holdable).
narrative_ontology:cs_axiom_grounding('111edbd4-9cc6-4d69-be4e-864edcd36589', subordination_not_classification_constitutes_the_injury, deontological).
narrative_ontology:cs_axiom('111edbd4-9cc6-4d69-be4e-864edcd36589', foundational, caste_privilege_cannot_ground_equal_protection_claims).
narrative_ontology:cs_axiom_status(caste_privilege_cannot_ground_equal_protection_claims, holdable).
narrative_ontology:cs_axiom_grounding('111edbd4-9cc6-4d69-be4e-864edcd36589', caste_privilege_cannot_ground_equal_protection_claims, deontological).
narrative_ontology:cs_axiom('111edbd4-9cc6-4d69-be4e-864edcd36589', secondary, race_conscious_remediation_permissible_to_dismantle_caste).
narrative_ontology:cs_axiom_status(race_conscious_remediation_permissible_to_dismantle_caste, holdable).
narrative_ontology:cs_axiom_grounding('111edbd4-9cc6-4d69-be4e-864edcd36589', race_conscious_remediation_permissible_to_dismantle_caste, instrumental).
narrative_ontology:cs_reference_frame('111edbd4-9cc6-4d69-be4e-864edcd36589', equal_citizenship_anti_caste_framework).
narrative_ontology:cs_drift_state('111edbd4-9cc6-4d69-be4e-864edcd36589', contemporary_colorblind_consolidation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('111edbd4-9cc6-4d69-be4e-864edcd36589', '').
narrative_ontology:cs_kernel_id(equal_protection_kernel__antisubordination_reading, equal_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_kernel__antisubordination_reading, historically_subordinated_groups).
narrative_ontology:constraint_victim(equal_protection_kernel__antisubordination_reading, subordinated_caste_students).
narrative_ontology:constraint_victim(equal_protection_kernel__antisubordination_reading, remedial_program_beneficiaries).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(equal_protection_kernel__antisubordination_reading, majority_group_claimants).
narrative_ontology:constraint_vindicates(equal_protection_kernel__antisubordination_reading, antisubordination_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The caste groups the clause names as its intended beneficiaries: Black, Native, Latino, and other historically subordinated communities. They have won the clause's landmark victories and hold its protection, but the doctrine's operation leaves the hierarchy largely intact and the benefits that reach them are partial and reversible. Exit from ascribed caste position is constrained by residence, wealth, and district structure rather than by formal legal barriers.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, historically_subordinated_groups, beneficiary,
    organized, generational, constrained, national).

% Children of subordinated caste in segregated and underfunded districts. They bear the compound costs of the arrangement: under-resourced schools, district lines that contain them, and a doctrine that has limited interdistrict remedies while foreclosing race-conscious admissions. For them the clause's operation is mostly something done to them; leaving would require residential mobility they do not command.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, subordinated_caste_students, payer,
    powerless, biographical, trapped, national).

% Students admitted under race-conscious programs in secondary and higher education. They receive a contested good whose legitimacy is litigated every cycle and carry the stigma of being described as the beneficiaries of preference; when the doctrine turns, their access closes first. Their exit is constrained: the program that admitted them can be enjoined, and the credential depends on institutions that may be barred from replicating it.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, remedial_program_beneficiaries, payer,
    moderate, biographical, constrained, national).

% Students and litigants from the dominant caste who invoke the clause against race-conscious measures. The current doctrine treats their classification as the injury, so they collect the distributional benefit of the hierarchy's continuation: seats, credentials, and the positional advantage that remedial measures would redistribute. They are mobile: they can choose districts, schools, and litigation forums, and their claims are heard.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, majority_group_claimants, beneficiary,
    powerful, biographical, mobile, national).

% The courts that interpret the clause, set the tiers of scrutiny, and decide which injuries count. They administer the doctrine and can change it, while being constrained by precedent, by the cases that reach them, and by the political order that constitutes them. Their authority depends on the clause's continuing legitimacy.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, federal_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% School boards, district planners, and university admissions offices that draw attendance zones and design admissions criteria. They face liability whether they classify or not: districts have been ordered to desegregate and universities have been sued for remedying. They adjust policy to the doctrine as it moves, and their discretion is bounded by the courts' current reading.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, state_education_administrators, agenda_setter,
    institutional, biographical, constrained, regional).

% Litigation organizations, legal scholars, and movement lawyers who advance the antisubordination account. They select test cases, build the record, and press the reading in court and in legislatures. Their exit is mobile: they can shift forum to state constitutions or to comparative jurisprudence when the federal doctrine closes.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, civil_rights_advocates, agenda_setter,
    organized, generational, mobile, national).

% Students who share the caste order's burdens but are barred from much of the educational system whose admissions rules are litigated, and who cannot be full parties to an equal protection conversation that presumes citizenship. They would have something to say about subordination and remediation, but their legal status keeps them out of the room.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, undocumented_students, excluded,
    powerless, biographical, trapped, national).

% Courts in other constitutional orders, such as India's substantive-equality and reservation jurisprudence and South Africa's restitutionary equality, that have developed antisubordination doctrines. They do not administer this clause, but they read it comparatively, and their doctrines supply the mirror in which this reading's structure becomes visible.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__antisubordination_reading, comparative_constitutional_courts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_kernel__antisubordination_reading, majority_group_claimants).
narrative_ontology:fixing_cost_class(equal_protection_kernel__antisubordination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what equality requires without recurring to force: it gives groups a shared assurance that the state will not re-establish caste by law, and it gives branches of government an authoritative forum for deciding disputes about classification, remedy, and burden. Even where it extracts, it coordinates the terms of the dispute.
% TRANSFER_FUNCTION: Under the standing doctrine it moves protection and scarce educational goods from subordinated castes toward classification-based claimants: remedial slots are enjoined, desegregation orders are bounded, and the burden falls on those who must prove subordination. The antisubordination reading would reverse the direction: race-conscious measures would move goods toward subordinated castes, and classification-based claims would receive no transfer.
% ABSENT_VOICES: Undocumented students, incarcerated and formerly incarcerated people, and residents of hyper-segregated districts: they bear the hierarchy's heaviest costs but are not parties to the admissions and desegregation cases, being excluded by legal status, by disenfranchisement, or by doctrines of standing and remedy.
% DISAPPEARANCE_RATIONALE: The clause's enforcement holds a floor under state action: without it, caste-based admissions bars, exclusionary zoning, and segregated districts would face no federal constitutional check, and the litigation and administration built around it would re-form around state constitutions or cease. The stake of the arrangement is visible precisely in who fights over its interpretation.
% FOUNDING_PROBLEM: After the Civil War, states had reconstructed the caste order through Black codes, segregation, and exclusion, and the federal government needed a constitutional commitment that would stop state law from re-establishing hierarchy while coordinating enforcement across branches.
% FOUNDING_PROBLEM_CORROBORATION: Subordinated-caste litigants, civil-rights historians, and comparative constitutional courts attest that the founding problem of state-entrenched caste remains live; the current doctrine's defenders and the claimants it serves attest that the problem is solved and that race-conscious classification is now the operative harm. No beneficiary of the caste order corroborates the reading's status claim; that asymmetry is itself signal.
narrative_ontology:disappearance_verdict(equal_protection_kernel__antisubordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_kernel__antisubordination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_kernel__antisubordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_kernel__antisubordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_kernel__antisubordination_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_kernel__antisubordination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(equal_protection_kernel__antisubordination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(equal_protection_kernel__antisubordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.70 at T=155) because, read through antisubordination, the standing regime's operation preserves a caste order: Plessy-era entrenchment peaks at 0.88 (T=30), declines through Brown (0.72 at T=86) and the remedial era (0.55 at T=110), then rises again as the doctrine turns against race-conscious remediation (0.70 at T=155). Suppression is 0.72: the arrangement is held by courts, precedent, and the threat of liability rather than by participant preference. Theater is 0.45: real adjudicative work continues while a growing share of activity consists of classifying claims as injuries regardless of hierarchy. Accessibility collapse (0.45) and resistance (0.66) reflect that alternative readings persist and are actively pressed. The claimed type and the metrics are authored independently: the claim asserts that coordination and extraction coexist, while the metrics state how much extraction the reading's own lights see.
 *
 * PERSPECTIVAL GAP:
 *   From the federal judiciary's seat the clause is a coordinating settlement that decides hard cases and keeps constitutional peace; from the subordinated student's seat the same structure is a ceiling that forecloses exit; from the majority claimant's seat it is a protection against being classified; from a comparative court's seat it is a puzzle, a clause whose text promises equality and whose doctrine has made classification the injury. The engine computes these per-seat divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   historically_subordinated_groups are declared beneficiaries: the clause's protective function runs to them, and the reading's beneficiary set is exactly the subordinated castes. subordinated_caste_students and remedial_program_beneficiaries are declared victims: they bear the arrangement's costs, and their exit options (trapped, constrained) push their derived directionality toward the full-target end. majority_group_claimants hold the beneficiary role on the stakeholder surface without appearing in the base arrays: they collect under the standing doctrine's injury definition. The split is not the conventional one: this reading insists that mere classification creates no victim, so dominant-group claimants are not in the victim set.
 *
 * MANDATROPHY ANALYSIS:
 *   The mislabeling risk runs both ways: the clause's aspirational text invites reading it as pure coordination, while its operation under a caste order invites reading it as pure extraction. The tangled-rope claim holds both at once and does not declare mandatrophy: the founding problem is contested, not dead, so the arrangement cannot be dismissed as a vestige. If the protective function has atrophied while the classificatory ritual has grown, a mandatrophy finding would follow for the remedial seat; the rising theater series (0.10 to 0.45) is consistent with that trajectory but does not settle it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is the antisubordination_reading of the equal_protection_kernel; what do the sibling readings (remedial_reading, colorblind_reading) change structurally?',
    'Compare the readings'' definitions of the constitutional injury, their beneficiary and victim sets, and the scope of race-conscious state action each permits: the remedial reading requires documented exclusion and narrow tailoring; the colorblind reading makes classification itself the injury; this reading requires subordination and permits dismantlement.',
    'The choice of reading reclassifies the same clause''s operation: under the colorblind reading the victim set would include classified dominant-group members and the extraction would run the other way; under the remedial reading the beneficiary set narrows to the remedied and the coordination function is bounded by narrow tailoring.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-axis record: kernel equal_protection_kernel, this reading antisubordination_reading, siblings remedial_reading and colorblind_reading; the disagreement is located at the injury definition and the victim-set boundary.').

omega_variable(
    referent_standing_arrangement_vs_endorsed_alternative,
    'Is the extractiveness score measuring the standing equal-protection regime as the antisubordination reading sees it, or the regime the reading would institute?',
    'Apply the fixed referent rule for kernel readings: the standing arrangement under contest, assessed by the reading''s own lights; the reading''s endorsed alternative is not the referent.',
    'Measured against the endorsed alternative, extractiveness would approach zero and every advocacy reading would classify as coordination; measured against the standing arrangement, the caste entrenchment the reading names is visible and the extraction score is meaningful.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(referent_standing_arrangement_vs_endorsed_alternative, conceptual, 'Which arrangement the extraction score describes for this kernel reading.').

omega_variable(
    victim_set_classification_vs_subordination,
    'Does equal protection injury follow from state classification itself, or only from classification that entrenches subordination?',
    'Analysis of dominant-group claimants'' injury in remedial cases (Bakke, Richmond, Adarand, Parents Involved, SFFA) against subordination claims (Brown, Milliken, Rodriguez).',
    'If classification alone is the injury, the beneficiary/victim map inverts and dominant-group claimants enter the victim set; if subordination is required, the victim set is limited to those suffering subordination and the beneficiary set is the subordinated castes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_classification_vs_subordination, conceptual, 'The boundary of the victim set under the clause.').

omega_variable(
    remedial_efficacy,
    'Do race-conscious remedial measures actually dismantle the caste hierarchy, or do they redistribute a small number of positions while legitimating the hierarchy''s continuation?',
    'Long-run outcome data on admissions, wealth, segregation, and mobility for remedial beneficiaries against comparable non-beneficiaries, plus comparative evidence from jurisdictions with explicit caste-based reservation.',
    'If remediation is largely ineffective, the reading''s coordination function weakens and its extraction rises (a legitimating ritual around a preserved hierarchy); if effective, the case for coordination strengthens and the theater ratio falls.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(remedial_efficacy, empirical, 'Whether antisubordination remediation reduces subordination in fact.').

omega_variable(
    authority_grounding_lineage_vs_extraction,
    'Does the equal protection authority structure ground its legitimacy in constitutional lineage, or in extraction from the caste order it declines to disturb?',
    'Historical analysis of doctrinal stability across caste regimes (Plessy through SFFA) and of who benefits from interpretive continuity.',
    'If extraction, the authority grounding shifts from lineage to extraction and the interpretation layer functions as drift denial rather than drift absorption; the subordinated seat''s classification moves toward extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_lineage_vs_extraction, conceptual, 'Whether the interpretive authority is lineage-grounded or extraction-grounded.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_kernel__antisubordination_reading, 0, 155).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_kernel__antisubordination_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(equa_tr_t30, equal_protection_kernel__antisubordination_reading, theater_ratio, 30, 0.18).
narrative_ontology:measurement(equa_tr_t60, equal_protection_kernel__antisubordination_reading, theater_ratio, 60, 0.22).
narrative_ontology:measurement(equa_tr_t86, equal_protection_kernel__antisubordination_reading, theater_ratio, 86, 0.25).
narrative_ontology:measurement(equa_tr_t110, equal_protection_kernel__antisubordination_reading, theater_ratio, 110, 0.32).
narrative_ontology:measurement(equa_tr_t130, equal_protection_kernel__antisubordination_reading, theater_ratio, 130, 0.38).
narrative_ontology:measurement(equa_tr_t147, equal_protection_kernel__antisubordination_reading, theater_ratio, 147, 0.42).
narrative_ontology:measurement(equa_tr_t155, equal_protection_kernel__antisubordination_reading, theater_ratio, 155, 0.45).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_kernel__antisubordination_reading, base_extractiveness, 0, 0.78).
narrative_ontology:measurement(equa_be_t30, equal_protection_kernel__antisubordination_reading, base_extractiveness, 30, 0.88).
narrative_ontology:measurement(equa_be_t60, equal_protection_kernel__antisubordination_reading, base_extractiveness, 60, 0.86).
narrative_ontology:measurement(equa_be_t86, equal_protection_kernel__antisubordination_reading, base_extractiveness, 86, 0.72).
narrative_ontology:measurement(equa_be_t110, equal_protection_kernel__antisubordination_reading, base_extractiveness, 110, 0.55).
narrative_ontology:measurement(equa_be_t130, equal_protection_kernel__antisubordination_reading, base_extractiveness, 130, 0.6).
narrative_ontology:measurement(equa_be_t147, equal_protection_kernel__antisubordination_reading, base_extractiveness, 147, 0.66).
narrative_ontology:measurement(equa_be_t155, equal_protection_kernel__antisubordination_reading, base_extractiveness, 155, 0.7).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(equal_protection_kernel__antisubordination_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_kernel__antisubordination_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(equal_protection_kernel__antisubordination_reading, equal_protection_kernel__remedial_reading).
narrative_ontology:affects_constraint(equal_protection_kernel__antisubordination_reading, equal_protection_kernel__colorblind_reading).

% DUAL FORMULATION NOTE:
% The equal_protection_kernel decomposes into three readings (antisubordination, remedial, colorblind). They share the clause's text but differ in the constitutional injury (subordination vs. classification), the beneficiary/victim map, and the permissible scope of race-conscious state action; per the invariance principle they are authored as separate constraints linked here rather than one story with a framing parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
