% ============================================================================
% CONSTRAINT STORY: equal_protection_commitment__colorblind_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equal_protection_commitment__colorblind_reading, []).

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
 *   constraint_id: equal_protection_commitment__colorblind_reading
 *   human_readable: Colorblind Equal Protection Commitment (Harlan's Plessy Dissent Reading)
 *   domain: constitutional_law/political_philosophy/social_policy
 *
 * SUMMARY:
 *   The equal protection clause is one persisting commitment that different
 *   parties read in incompatible ways. This story models the colorblind
 *   reading: the state may not use race as a criterion, and the Constitution
 *   'neither knows nor tolerates classes among citizens' (Harlan, dissenting
 *   in Plessy v. Ferguson, 1896). It is one reading of the kernel
 *   equal_protection_commitment; its siblings are the remedial reading
 *   (race-consciousness permitted to dismantle caste) and the diversity
 *   reading (race as one factor for educational diversity). Under this
 *   reading, race-conscious state programs are the constitutional violation,
 *   the applicants they disfavor are the victims, and implementing
 *   institutions are the violators. The claim and the metrics are authored
 *   independently: the reading is claimed as tangled_rope (a genuine
 *   adjudication rule with asymmetric distribution) while the temporal record
 *   shows extractiveness rising as the reading moved from attacking Jim Crow
 *   segregation to constraining remediation.
 *
 * KEY AGENTS:
 *   - constitutional_court: agenda setter (institutional/constrained) - interprets and enforces the rule
 *   - university_admissions_offices: target (institutional/constrained) - defendant class, bears liability
 *   - black_and_latino_applicants: target (powerless/constrained) - bear the distributive cost, claim inadmissible
 *   - asian_american_applicants: beneficiary (moderate/constrained) - gains places, litigating plaintiff seat
 *   - white_applicants: incidental beneficiary (moderate/constrained) - gains places without pursuing the rule
 *   - colorblind_legal_advocacy_organizations: beneficiary (organized/arbitrage) - converts the rule into capital
 *   - civil_rights_advocacy_organizations: excluded (organized/constrained) - remedial theory not admissible
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_commitment__colorblind_reading, 0.42).
domain_priors:suppression_score(equal_protection_commitment__colorblind_reading, 0.48).
domain_priors:theater_ratio(equal_protection_commitment__colorblind_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_commitment__colorblind_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(equal_protection_commitment__colorblind_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(equal_protection_commitment__colorblind_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_commitment__colorblind_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(equal_protection_commitment__colorblind_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_commitment__colorblind_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_commitment__colorblind_reading, "Colorblind Equal Protection Commitment (Harlan's Plessy Dissent Reading)").
narrative_ontology:topic_domain(equal_protection_commitment__colorblind_reading, "constitutional_law/political_philosophy/social_policy").

domain_priors:requires_active_enforcement(equal_protection_commitment__colorblind_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_commitment__colorblind_reading, '68853e7b-e0de-4e0b-ab88-3776d57a57ad').
narrative_ontology:cs_kernel_codification('68853e7b-e0de-4e0b-ab88-3776d57a57ad', fixed_text).
narrative_ontology:cs_authority_grounding('68853e7b-e0de-4e0b-ab88-3776d57a57ad', lineage).
narrative_ontology:cs_interpretation_layer_present('68853e7b-e0de-4e0b-ab88-3776d57a57ad').
narrative_ontology:cs_reading_relation('68853e7b-e0de-4e0b-ab88-3776d57a57ad', equal_protection_commitment__remedial_reading, influences).
narrative_ontology:cs_reading_relation('68853e7b-e0de-4e0b-ab88-3776d57a57ad', equal_protection_commitment__diversity_reading, forecloses).
narrative_ontology:cs_axiom('68853e7b-e0de-4e0b-ab88-3776d57a57ad', foundational, state_racial_classification_per_se_unconstitutional).
narrative_ontology:cs_axiom_status(state_racial_classification_per_se_unconstitutional, holdable).
narrative_ontology:cs_axiom_grounding('68853e7b-e0de-4e0b-ab88-3776d57a57ad', state_racial_classification_per_se_unconstitutional, deontological).
narrative_ontology:cs_axiom('68853e7b-e0de-4e0b-ab88-3776d57a57ad', secondary, racial_diversity_never_justifies_racial_classification).
narrative_ontology:cs_axiom_status(racial_diversity_never_justifies_racial_classification, holdable).
narrative_ontology:cs_axiom_grounding('68853e7b-e0de-4e0b-ab88-3776d57a57ad', racial_diversity_never_justifies_racial_classification, deontological).
narrative_ontology:cs_reference_frame('68853e7b-e0de-4e0b-ab88-3776d57a57ad', colorblind_formal_equality).
narrative_ontology:cs_drift_state('68853e7b-e0de-4e0b-ab88-3776d57a57ad', post_sffa_contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('68853e7b-e0de-4e0b-ab88-3776d57a57ad', '').
narrative_ontology:cs_kernel_id(equal_protection_commitment__colorblind_reading, equal_protection_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_commitment__colorblind_reading, asian_american_applicants).
narrative_ontology:constraint_beneficiary(equal_protection_commitment__colorblind_reading, white_applicants).
narrative_ontology:constraint_beneficiary(equal_protection_commitment__colorblind_reading, colorblind_legal_advocacy_organizations).
narrative_ontology:constraint_victim(equal_protection_commitment__colorblind_reading, black_and_latino_applicants).
narrative_ontology:constraint_victim(equal_protection_commitment__colorblind_reading, university_admissions_offices).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the equal protection clause and decides which state uses of race survive. Under this reading it holds that any racial classification by the state is presumptively invalid and that only the narrowest remedial uses tied to identified discrimination can stand. It sets the rule the other seats live under, can revise its own doctrine, and pays a legitimacy price with each reversal.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__colorblind_reading, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).

% Administer admissions and are the defendant class in race-consciousness litigation. Their pursuit of a diverse entering class is, under this reading, itself the violation: they face injunctions, damages exposure, and the choice between abandoning race-conscious review and defending it. They carry compliance costs even where another reading would treat their purpose as compelling.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__colorblind_reading, university_admissions_offices, payer,
    institutional, generational, constrained, national).

% Apply through the same process and were found in the litigation to face a disadvantage under race-conscious review. Enforcement of this reading opens places to them, though their community is divided about the suit and about serving as its public face.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__colorblind_reading, asian_american_applicants, beneficiary,
    moderate, biographical, constrained, national).

% Also gain places when race-conscious review ends, but are not organized as a litigating seat and are rarely the named plaintiff; they benefit incidentally rather than by pursuing the rule.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__colorblind_reading, white_applicants, beneficiary,
    moderate, biographical, constrained, national).

% Litigate and publicize the reading: they recruit plaintiffs, choose forums and theories, and convert each doctrinal win into fundraising, political capital, and further cases. They administer nothing but collect the political returns of the rule.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__colorblind_reading, colorblind_legal_advocacy_organizations, beneficiary,
    organized, biographical, arbitrage, national).

% Were the intended beneficiaries of race-conscious programs. When those programs are enjoined their admissions outcomes fall, and their remedy claim is inadmissible as a matter of law under this reading. They are heard mainly through amici and cannot put a caste-perpetuation claim at issue.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__colorblind_reading, black_and_latino_applicants, payer,
    powerless, biographical, constrained, national).

% Press the view that equal protection requires dismantling ongoing subordination and that race-conscious measures are the tool. Under this reading their central argument is not a permitted ground of decision; they file as amici, but the premise of their claim is foreclosed, so their objection cannot be answered inside the framework.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__colorblind_reading, civil_rights_advocacy_organizations, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_commitment__colorblind_reading, asian_american_applicants).
narrative_ontology:fixing_cost_class(equal_protection_commitment__colorblind_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one administrable rule for equal protection adjudication: the state may not allocate burdens or benefits by race. This removes from courts the task of assessing the state's racial motive and the correct racial balance, and it prevents the state from rebuilding the machinery of caste through racial sorting.
% TRANSFER_FUNCTION: Moves admissions places and program benefits from race-conscious allocation to race-neutral allocation; moves litigation and compliance costs onto implementing institutions; moves the status of 'victim of state racial sorting' to those disfavored by race-conscious programs.
% ABSENT_VOICES: Black and Latino applicants and the civil rights organizations pressing a caste-perpetuation theory. They appear as amici, but their central argument is not a permitted ground of decision under this reading: the claim that ongoing subordination requires race-conscious remedy is the proposition the reading forecloses.
% DISAPPEARANCE_RATIONALE: If the colorblind commitment vanished overnight, universities and agencies would restore race-conscious admissions and contracting within a cycle, admissions outcomes would shift for underrepresented groups, and the litigation organizations built around the rule would lose their cause of action; equal protection doctrine would have to be rebuilt on a different rule.
% FOUNDING_PROBLEM: The post-Reconstruction state's use of race to assign legal status, and the Jim Crow regime in which race was the organizing category of American law.
% FOUNDING_PROBLEM_CORROBORATION: The Court attests that the founding problem is racial classification itself and that it persists wherever the state classifies. Dissenting justices, historians, and civil rights organizations attest that the founding problem was caste subordination, that it remains live, and that the colorblind rule now obstructs its remedy. No source outside the benefiting coalition attests that the founding problem has been solved; the counter-evidence is the admissions record showing declines for underrepresented groups where race-conscious admissions are banned.
narrative_ontology:disappearance_verdict(equal_protection_commitment__colorblind_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_commitment__colorblind_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_commitment__colorblind_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_commitment__colorblind_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_commitment__colorblind_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_commitment__colorblind_reading_tests).
:- end_tests(equal_protection_commitment__colorblind_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.42: under this reading the harm is the classification itself, so the constraint extracts even when the state classifies for benevolent purposes; the distributive cost falls hardest on the intended beneficiaries of race-conscious programs, who lose access when programs are enjoined, and on institutions that must abandon or defend their admissions processes. Suppression 0.48: enforcement runs through injunctions and liability rather than violence, but it forecloses a whole category of state action and is actively maintained by litigation. Theater 0.35: the rule does real adjudicative work, yet the invocation of colorblindness is increasingly performative where facially neutral rules reproduce the sorting they disclaim. Accessibility collapse 0.55: race-conscious alternatives survive in pockets (military academies, narrow remedial contexts, private institutions), so the collapse is substantial but incomplete. Resistance 0.60: dissents, civil rights organizations, and implementing institutions contest the reading. Temporal series run on one shared grid (t=0 approximately Brown 1954; t=30 approximately SFFA 2023): extractiveness rises from 0.12 to 0.42 as the reading shifted from anti-segregation tool to anti-remediation bar, with theater and suppression rising alongside it.
 *
 * PERSPECTIVAL GAP:
 *   From the Court's seat the rule is a neutral principle that protects everyone equally. From the university's seat it is a liability regime that converts a good-faith educational judgment into a constitutional violation. From the black and Latino applicant's seat it is a rule that closes the one channel of access while declaring the state neutral. From the litigation organization's seat it is a cause of action and a source of institutional capital. The engine computes these divergences from power, exit, and beneficiary/victim data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: applicants admitted under race-neutral rules (d near 0 - they receive places) and the litigation organizations that convert the rule into political capital (d near 0 as organized beneficiaries). Targets: black and Latino applicants, who bear the distributive cost and whose remedial claim is inadmissible (d near 1 - powerless and constrained), and implementing institutions, which bear liability and compliance costs (d near 1 as constrained institutional payers). The Court is a declared agenda setter, not a beneficiary or victim; its seat falls to the power-atom default, which describes it honestly - it administers the rule and is bound by it.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate has migrated. Harlan's dissent was a critique of Jim Crow caste; a century later the same text is the basis for enjoining programs designed to address the descendants of that caste. Whether this is atrophy (a neutrality that stabilizes the existing hierarchy) or fulfillment (a neutrality finally applied consistently) is exactly what the R5 record leaves open: founding_problem_status is contested, with the founding problem attested as racial classification itself by the Court and as caste subordination by dissenters and historians. Claiming coordination rather than extraction keeps the analytical question open; claiming extraction would presuppose the answer.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'Which reading of the equal protection kernel does this constraint instantiate, and what would a sibling reading change?',
    'Compare this file against the sibling files that share the kernel (remedial_reading, diversity_reading): each redeploys the same clause with a different beneficiary/victim structure and a different epsilon.',
    'Under the remedial reading, implementing institutions move toward the beneficiary seat and epsilon falls; under the diversity reading, universities regain a compelling-interest justification and suppression falls. This classification is reading-specific and does not average across them.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: one reading of the equal_protection_commitment kernel.').

omega_variable(
    classification_harm_vs_remedial_loss,
    'Does the harm of state racial classification exceed the distributive harm of abandoning race-conscious remediation?',
    'Longitudinal admissions and attainment data from jurisdictions that banned race-conscious admissions (California Proposition 209, Michigan MCRI, the post-SFFA national regime), matched against measures of the dignitary harm of being classified.',
    'If remedial losses dominate, epsilon rises and the constraint reads closer to a snare; if classification harms dominate, epsilon falls and the reading approaches a rope. The authored epsilon of 0.42 sits between because the evidence is contested.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(classification_harm_vs_remedial_loss, empirical, 'Whether the extraction is the classification or the lost remediation.').

omega_variable(
    caste_maintenance_or_neutrality,
    'Is the colorblind reading a neutral coordination rule or a cover story that stabilizes the existing racial hierarchy?',
    'Counterfactual comparison: do race-neutral alternatives reach the remedial goals at the same scale as race-conscious ones? If they do not, the rule''s costs land on the groups it claims not to see.',
    'A finding of hierarchy stabilization would move the claimed type toward snare and raise suppression; a finding of genuine neutrality would support rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(caste_maintenance_or_neutrality, conceptual, 'Whether colorblindness coordinates or conceals.').

omega_variable(
    gain_receipt_contestation,
    'Which seat actually captures the admissions gains created by ending race-conscious review?',
    'Post-injunction enrollment data disaggregated by group across institutions of different selectivity.',
    'If the gains spread across the whole non-preferred applicant pool, gain_flow should be read as diffuse and the constraint moves toward the piton cell; if one seat captures them, the receipt is concentrated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_receipt_contestation, empirical, 'Contested receipt of the admissions gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_commitment__colorblind_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_commitment__colorblind_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(equa_tr_t5, equal_protection_commitment__colorblind_reading, theater_ratio, 5, 0.12).
narrative_ontology:measurement(equa_tr_t10, equal_protection_commitment__colorblind_reading, theater_ratio, 10, 0.18).
narrative_ontology:measurement(equa_tr_t15, equal_protection_commitment__colorblind_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(equa_tr_t20, equal_protection_commitment__colorblind_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(equa_tr_t25, equal_protection_commitment__colorblind_reading, theater_ratio, 25, 0.31).
narrative_ontology:measurement(equa_tr_t30, equal_protection_commitment__colorblind_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_commitment__colorblind_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(equa_be_t5, equal_protection_commitment__colorblind_reading, base_extractiveness, 5, 0.18).
narrative_ontology:measurement(equa_be_t10, equal_protection_commitment__colorblind_reading, base_extractiveness, 10, 0.26).
narrative_ontology:measurement(equa_be_t15, equal_protection_commitment__colorblind_reading, base_extractiveness, 15, 0.32).
narrative_ontology:measurement(equa_be_t20, equal_protection_commitment__colorblind_reading, base_extractiveness, 20, 0.35).
narrative_ontology:measurement(equa_be_t25, equal_protection_commitment__colorblind_reading, base_extractiveness, 25, 0.39).
narrative_ontology:measurement(equa_be_t30, equal_protection_commitment__colorblind_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equal_protection_commitment__colorblind_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(equa_su_t5, equal_protection_commitment__colorblind_reading, suppression_requirement, 5, 0.16).
narrative_ontology:measurement(equa_su_t10, equal_protection_commitment__colorblind_reading, suppression_requirement, 10, 0.24).
narrative_ontology:measurement(equa_su_t15, equal_protection_commitment__colorblind_reading, suppression_requirement, 15, 0.3).
narrative_ontology:measurement(equa_su_t20, equal_protection_commitment__colorblind_reading, suppression_requirement, 20, 0.35).
narrative_ontology:measurement(equa_su_t25, equal_protection_commitment__colorblind_reading, suppression_requirement, 25, 0.42).
narrative_ontology:measurement(equa_su_t30, equal_protection_commitment__colorblind_reading, suppression_requirement, 30, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_commitment__colorblind_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(equal_protection_commitment__colorblind_reading, equal_protection_commitment__remedial_reading).
narrative_ontology:affects_constraint(equal_protection_commitment__colorblind_reading, equal_protection_commitment__diversity_reading).

% DUAL FORMULATION NOTE:
% The equal protection commitment decomposes into readings that share the clause but instantiate different constraints: this colorblind reading forbids race as a criterion; the remedial reading permits race to dismantle caste; the diversity reading permits race as one factor for educational diversity. Epsilon differs across the readings because the harm each reading attributes to the arrangement differs, not because the arrangement differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
