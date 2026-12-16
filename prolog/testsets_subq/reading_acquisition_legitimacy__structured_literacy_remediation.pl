% ============================================================================
% CONSTRAINT STORY: reading_acquisition_legitimacy__structured_literacy_remediation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reading_acquisition_legitimacy__structured_literacy_remediation, []).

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
 *   constraint_id: reading_acquisition_legitimacy__structured_literacy_remediation
 *   human_readable: Structured Literacy Mandate for Early Reading Instruction
 *   domain: education/literacy_pedagogy
 *
 * SUMMARY:
 *   The constraint is the institutionalized claim that reading instruction is
 *   legitimate only when it is explicit, cumulative, diagnostic, and designed
 *   from the most vulnerable learner outward. Across the interval that claim
 *   moved from a remedial niche to statutory orthodoxy in many jurisdictions:
 *   dyslexia screening laws, approved-curriculum lists, credential-bearing
 *   professional development, and universal assessment. The reading is
 *   genuine about its evidence core (systematic code instruction helps the
 *   children it names) and about its distributive premise (design for the
 *   neediest). It is also carried by a procurement and compliance apparatus
 *   that extracts from the teachers and children it claims to serve. This
 *   story is ONE reading of the reading_acquisition_legitimacy kernel.
 *   Sibling readings are separate constraints with their own Îµ and are not
 *   folded into this one.
 *
 * KEY AGENTS:
 *   - state_education_agencies: agenda setter (institutional/arbitrage) â writes the standards, approves curricula, funds mandated training
 *   - teacher_professional_development_providers: primary beneficiary (organized/mobile) â sells the required credential-bearing training
 *   - structured_literacy_curriculum_publishers: beneficiary (organized/mobile) â sells approved programs and decodable materials
 *   - commercial_reading_assessment_vendors: beneficiary (organized/mobile) â supplies screeners and progress monitoring
 *   - classroom_teachers: primary target (organized/constrained) â absorb training, scripting, and data labor
 *   - early_career_teachers: primary target (moderate/trapped) â need the credential, assigned the neediest students
 *   - struggling_early_readers: declared justification, dual-positioned (powerless/trapped) â receive services, bear testing and labels
 *   - families_of_struggling_readers: dual-positioned (moderate/constrained) â gain a legal lever, carry advocacy and blame
 *   - balanced_literacy_teacher_educators: excluded (organized/constrained) â displaced from credentialing and curriculum approval
 *   - reading_researchers: analytical observer (analytical/analytical) â produce the evidence both sides cite
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reading_acquisition_legitimacy__structured_literacy_remediation, 0.55).
domain_priors:suppression_score(reading_acquisition_legitimacy__structured_literacy_remediation, 0.62).
domain_priors:theater_ratio(reading_acquisition_legitimacy__structured_literacy_remediation, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__structured_literacy_remediation, extractiveness, 0.55).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__structured_literacy_remediation, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__structured_literacy_remediation, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reading_acquisition_legitimacy__structured_literacy_remediation, tangled_rope).
narrative_ontology:human_readable(reading_acquisition_legitimacy__structured_literacy_remediation, "Structured Literacy Mandate for Early Reading Instruction").
narrative_ontology:topic_domain(reading_acquisition_legitimacy__structured_literacy_remediation, "education/literacy_pedagogy").

domain_priors:requires_active_enforcement(reading_acquisition_legitimacy__structured_literacy_remediation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reading_acquisition_legitimacy__structured_literacy_remediation, 'b4c12777-185d-4030-b925-ff1d7f4a9ae2').
narrative_ontology:cs_kernel_codification('b4c12777-185d-4030-b925-ff1d7f4a9ae2', formalized).
narrative_ontology:cs_authority_grounding('b4c12777-185d-4030-b925-ff1d7f4a9ae2', expertise).
narrative_ontology:cs_interpretation_layer_present('b4c12777-185d-4030-b925-ff1d7f4a9ae2').
narrative_ontology:cs_reading_relation('b4c12777-185d-4030-b925-ff1d7f4a9ae2', reading_acquisition_legitimacy__phonics_decoding_primacy, influences).
narrative_ontology:cs_reading_relation('b4c12777-185d-4030-b925-ff1d7f4a9ae2', reading_acquisition_legitimacy__whole_language_meaning_primacy, forecloses).
narrative_ontology:cs_reading_relation('b4c12777-185d-4030-b925-ff1d7f4a9ae2', reading_acquisition_legitimacy__balanced_literacy_integration, coexists_with).
narrative_ontology:cs_axiom('b4c12777-185d-4030-b925-ff1d7f4a9ae2', foundational, explicit_cumulative_code_instruction_is_necessary).
narrative_ontology:cs_axiom_status(explicit_cumulative_code_instruction_is_necessary, holdable).
narrative_ontology:cs_axiom_grounding('b4c12777-185d-4030-b925-ff1d7f4a9ae2', explicit_cumulative_code_instruction_is_necessary, empirically_contingent).
narrative_ontology:cs_axiom('b4c12777-185d-4030-b925-ff1d7f4a9ae2', foundational, instructional_design_anchored_to_most_vulnerable_learner).
narrative_ontology:cs_axiom_status(instructional_design_anchored_to_most_vulnerable_learner, holdable).
narrative_ontology:cs_axiom_grounding('b4c12777-185d-4030-b925-ff1d7f4a9ae2', instructional_design_anchored_to_most_vulnerable_learner, deontological).
narrative_ontology:cs_axiom('b4c12777-185d-4030-b925-ff1d7f4a9ae2', secondary, continuous_diagnostic_assessment_drives_adjustment).
narrative_ontology:cs_axiom_status(continuous_diagnostic_assessment_drives_adjustment, holdable).
narrative_ontology:cs_axiom_grounding('b4c12777-185d-4030-b925-ff1d7f4a9ae2', continuous_diagnostic_assessment_drives_adjustment, instrumental).
narrative_ontology:cs_reference_frame('b4c12777-185d-4030-b925-ff1d7f4a9ae2', structured_literacy_universal_prevention).
narrative_ontology:cs_drift_state('b4c12777-185d-4030-b925-ff1d7f4a9ae2', contemporary_implementation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b4c12777-185d-4030-b925-ff1d7f4a9ae2', '').
narrative_ontology:cs_kernel_id(reading_acquisition_legitimacy__structured_literacy_remediation, reading_acquisition_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__structured_literacy_remediation, commercial_reading_assessment_vendors).
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__structured_literacy_remediation, families_of_struggling_readers).
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__structured_literacy_remediation, structured_literacy_curriculum_publishers).
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__structured_literacy_remediation, struggling_early_readers).
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__structured_literacy_remediation, teacher_professional_development_providers).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__structured_literacy_remediation, classroom_teachers).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__structured_literacy_remediation, early_career_teachers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__structured_literacy_remediation, struggling_early_readers).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__structured_literacy_remediation, families_of_struggling_readers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the standards, approve the curriculum lists, administer the screening mandates, and let the professional-development contracts. They face pressure from advocacy coalitions, vendors, and the reading-research community, and can shift between programs without cost to themselves. They do not teach children; they decide what counts as a compliant reading program and who is paid to deliver it.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, state_education_agencies, agenda_setter,
    institutional, generational, arbitrage, national).

% Sell core programs, decodable text sets, and intervention kits that sit on approved menus. Revenue tracks mandates more closely than measured child outcomes. They repackaged from balanced literacy to structured literacy faster than schools could change practice, and they carry no obligation to the children who fail under either package.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, structured_literacy_curriculum_publishers, beneficiary,
    organized, biographical, mobile, national).

% Deliver the credential-bearing training that statutes now require for hundreds of thousands of teachers. The certificate is what teachers need; the content is a fixed package with fidelity requirements. They collect per-seat and per-district fees and, in the process, define what the words 'structured literacy' mean in practice.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, teacher_professional_development_providers, beneficiary,
    organized, biographical, mobile, national).

% Supply the universal screeners, progress-monitoring probes, and dashboards that satisfy diagnostic mandates. Their instruments generate the risk tiers that sort children. Districts buy them to be compliant; the resulting data is collected far more reliably than it is used to change instruction.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, commercial_reading_assessment_vendors, beneficiary,
    organized, biographical, mobile, national).

% Absorb mandated training hours, scripted delivery, and data-entry labor, and are evaluated on fidelity to a program they mostly did not choose. Seniority, pension, and locality keep most of them in place despite frustration. Their professional judgment is treated as the thing to be corrected rather than the resource being deployed.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, classroom_teachers, payer,
    organized, biographical, constrained, local).

% Need the credential and the training hours to remain employable, have no seniority buffer, and are most likely to be assigned the neediest readers in the hardest schools. Leaving costs them the sunk investment in their preparation. They comply fully and quietly, because dissent in this climate is read as denial of evidence.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, early_career_teachers, payer,
    moderate, biographical, trapped, local).

% The justification for the entire arrangement. They do receive explicit code instruction, and some receive services they would otherwise be denied. They also lose time to screening and pull-out sessions, are labeled by risk tier, and often get the most scripted and least meaning-rich part of the day. They cannot exit a school assignment or an assessment schedule.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, struggling_early_readers, beneficiary,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_legitimacy__structured_literacy_remediation, struggling_early_readers, payer).

% Gain a diagnosis and a legal lever for services, which many of them fought for years before the mandate existed. They also carry advocacy labor, homework, and the framing that their child is a deficit to be cured. Affluent families convert the diagnosis into private tutoring; poorer families take whatever the district allocates.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, families_of_struggling_readers, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_legitimacy__structured_literacy_remediation, families_of_struggling_readers, payer).

% Were the dominant voice in teacher preparation and are now displaced from curriculum approval and credentialing. They would argue that the evidence supports explicit code instruction without supporting a scripted, assessment-heavy regime, and that vulnerable-first framing narrows what counts as reading. They are not seated on the panels that write the standards.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, balanced_literacy_teacher_educators, excluded,
    organized, biographical, constrained, regional).

% Study component skills, intervention efficacy, and implementation fidelity. They produce the evidence both the mandate and its critics cite, and their careers split along the reading-war line: whoever's framework is adopted gets the grants. They can see the whole structure and have no authority over procurement.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__structured_literacy_remediation, reading_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reading_acquisition_legitimacy__structured_literacy_remediation, teacher_professional_development_providers).
narrative_ontology:fixing_cost_class(reading_acquisition_legitimacy__structured_literacy_remediation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, testable instructional sequence for early reading: children who would otherwise fail to acquire the alphabetic code get systematic, cumulative practice with feedback, and teachers share a common vocabulary for what has been taught and what has been mastered.
% TRANSFER_FUNCTION: Moves instructional time, public money, and professional authority. District budgets flow to curriculum, training, and assessment vendors; teacher labor flows into scripted delivery and data collection; children's time flows into screening and intervention blocks. In exchange, decoding skill and diagnostic information flow to children and families, and a legal lever flows to families who previously had none.
% ABSENT_VOICES: Children are not in the conversation at all. Families without the cultural capital to navigate eligibility processes are absent in practice even when present in law. Teachers who dissent from the orthodoxy are not seated on the standard-setting panels. Whole-language and balanced-literacy teacher educators have been institutionally displaced and are now excluded rather than refuted. Their objection would be that a remediation-first design universalizes a deficit model and that the evidence base is narrower than the mandate built on it.
% DISAPPEARANCE_RATIONALE: If the mandate and its enforcement vanished overnight, publishers, training providers, and assessment vendors would lose a large statutory market; state agencies would lose a compliance apparatus; teachers would reclaim discretion immediately; and children with dyslexia would lose the legal lever that currently secures their services. Reading instruction would reorganize within a school year. Children would still learn to read, but the allocation of help would revert to whatever advocacy could obtain case by case.
% FOUNDING_PROBLEM: Early reading failure concentrates among children with phonological processing difficulties, language impairment, and low print exposure. Meaning-immersion approaches left many of those children without code knowledge, and identification followed a 'wait to fail' model in which a child had to fall years behind before receiving anything.
% FOUNDING_PROBLEM_CORROBORATION: Independent cognitive-science researchers outside the structured-literacy vendor ecosystem corroborate the phonological-deficit evidence and the efficacy of explicit code instruction, as do longitudinal intervention studies and federal syntheses. But no party outside the benefiting set attests that the mandate apparatus still serves that problem: state audit offices document weak implementation fidelity, and dyslexia advocacy organizations themselves split on whether universal screening has reduced 'wait to fail' or merely relabeled it. The status is contested because the evidence is strong for the instructional principle and weak for the delivery regime built on top of it.
narrative_ontology:disappearance_verdict(reading_acquisition_legitimacy__structured_literacy_remediation, world_rearranges).
narrative_ontology:founding_problem_status(reading_acquisition_legitimacy__structured_literacy_remediation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reading_acquisition_legitimacy__structured_literacy_remediation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reading_acquisition_legitimacy__structured_literacy_remediation, 'none', 1).
narrative_ontology:epsilon_provenance(reading_acquisition_legitimacy__structured_literacy_remediation, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reading_acquisition_legitimacy__structured_literacy_remediation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reading_acquisition_legitimacy__structured_literacy_remediation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reading_acquisition_legitimacy__structured_literacy_remediation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim and are not tuned toward it. Extractiveness 0.55: substantial but not pure extraction, because the instructional core does deliver code knowledge to children who would otherwise get none; the excess is the mandated-package layer. Suppression 0.62: compliance is enforced through certification, evaluation, and professional censure rather than physical coercion, but it is real, and it rises across the interval as mandates accumulate. Theater 0.45: screening data is collected far more reliably than it is used, fidelity checks measure packaging rather than learning, and 'multisensory' branding often substitutes for actual diagnostic adjustment. Accessibility collapse 0.45: dissenting pedagogy stays practically available behind the classroom door even where it is formally disallowed. Resistance 0.60: teacher educators, some researchers, and many teachers actively contest the mandate. The temporal series run on a single shared grid (0, 5, 10, 15, 20, 25, 30) so that no metric is silently backfilled with an end-state value at an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   From the state agency's seat the arrangement is a public-good problem already solved: standards, evidence, accountability. From the vendor seats it is a market. From the veteran teacher's seat it is imposed deskilling with a compliance surface. From the early-career teacher's seat it is a condition of employment. From the child's seat it is simultaneously the only route to help and a schedule of tests and pull-outs. The engine computes these per-seat divergences from power and exit options; the story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries by declared structure: curriculum publishers, training providers, and assessment vendors collect without running the constraint; struggling readers and their families are genuinely helped and are the named justification. Victims: classroom teachers bear the labor and deskilling, and early-career teachers bear it without any buffer. Directionality is not benefit: the child seat is declared a beneficiary because the constraint does deliver services, yet its power is powerless and its exit is trapped, so structurally it sits well toward the target end. The single override (powerless to 0.65) corrects the derivation's tendency to read the beneficiary declaration first and understate the target side for the seat with no exit at all.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the mandate is tangled rope or snare. The tangled-rope read: a real coordination function (shared sequence, common diagnostic language, a legal lever for disabled children) is carried by an apparatus that extracts. The snare read: the coordination story is cover for a procurement market, and the vulnerable-first framing is the cover narrative. The two are distinguished by whether children who would otherwise fail actually acquire reading skill under the mandate. The authored metrics sit between the poles. The omega most_vulnerable_first_status records the open empirical question. If outcomes for the neediest do not improve, the child seat's beneficiary declaration should flip to pure payer and the constraint reads as snare for that seat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_kernel_reading_location,
    'This story is one reading of the reading_acquisition_legitimacy kernel: where exactly does the structured_literacy_remediation reading disagree with its siblings?',
    'Compare against the sibling readings'' cs_structure axioms (phonics_decoding_primacy, whole_language_meaning_primacy, balanced_literacy_integration). The disagreement is located in whether instruction should be designed from the weakest decoder''s requirements outward, from the code''s structure outward, from meaning''s natural acquisition inward, or as a negotiated balance.',
    'If the disagreement turns out to be about the target population rather than the instructional method, the constraint decomposes into two: a claim about universal design for the most vulnerable, and a claim about explicit code instruction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_kernel_reading_location, conceptual, 'Where the structured-literacy reading diverges from sibling readings of the same kernel.').

omega_variable(
    cognitive_science_mountain_vs_mandate_snare,
    'Is the evidential core (explicit, systematic instruction outperforms for at-risk readers) a mountain of cognitive science, while the mandated apparatus (curriculum adoption, training contracts, screening assessments) is a separate extractive constraint?',
    'Decompose per the epsilon-invariance principle: measure extraction of the pedagogical principle separately from the procurement and compliance regime. Natural experiment: districts using open educational resources with the same principles versus districts buying branded programs.',
    'If separable, the honest corpus entry is a mountain (the principle) coupled to a tangled rope or snare (the market); this story''s epsilon would then be too high for the principle and too low for the apparatus.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cognitive_science_mountain_vs_mandate_snare, empirical, 'Whether the evidence-based principle and the commercial mandate apparatus are one constraint or two.').

omega_variable(
    most_vulnerable_first_status,
    'Does the regime actually allocate resources to the most vulnerable learners first, or does it use their justification to universalize a scripted regime that serves average and above-average readers while leaving the neediest with labels and pull-out time?',
    'Distributional data: intervention hours, specialist staffing, and outcome growth for students with disabilities and language impairment under mandated programs, compared against compliance costs.',
    'If the vulnerable-first claim is not borne out, the beneficiary declaration flips: struggling readers move from beneficiary to pure payer and the constraint reads closer to snare for that seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(most_vulnerable_first_status, empirical, 'Whether vulnerable-first is an operative priority or a legitimating frame.').

omega_variable(
    teacher_suppression_structural_or_internalized,
    'Is teacher compliance driven by structural coercion (mandates, evaluation, certification) or by internalized professional identity (the belief that dissent is science denial)?',
    'Post-mandate trajectory: if teachers continue scripted practice after mandates relax, the suppression is at least partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and declared exit options are more optimistic than the real ones.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(teacher_suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression of teacher dissent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reading_acquisition_legitimacy__structured_literacy_remediation, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(read_tr_t0, reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 0, 0.18).
narrative_ontology:measurement(read_tr_t5, reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 5, 0.24).
narrative_ontology:measurement(read_tr_t10, reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 10, 0.29).
narrative_ontology:measurement(read_tr_t15, reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 15, 0.33).
narrative_ontology:measurement(read_tr_t20, reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 20, 0.37).
narrative_ontology:measurement(read_tr_t25, reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 25, 0.42).
narrative_ontology:measurement(read_tr_t30, reading_acquisition_legitimacy__structured_literacy_remediation, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(read_be_t0, reading_acquisition_legitimacy__structured_literacy_remediation, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(read_be_t5, reading_acquisition_legitimacy__structured_literacy_remediation, base_extractiveness, 5, 0.4).
narrative_ontology:measurement(read_be_t10, reading_acquisition_legitimacy__structured_literacy_remediation, base_extractiveness, 10, 0.44).
narrative_ontology:measurement(read_be_t15, reading_acquisition_legitimacy__structured_literacy_remediation, base_extractiveness, 15, 0.47).
narrative_ontology:measurement(read_be_t20, reading_acquisition_legitimacy__structured_literacy_remediation, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(read_be_t25, reading_acquisition_legitimacy__structured_literacy_remediation, base_extractiveness, 25, 0.53).
narrative_ontology:measurement(read_be_t30, reading_acquisition_legitimacy__structured_literacy_remediation, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(read_su_t0, reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(read_su_t5, reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 5, 0.42).
narrative_ontology:measurement(read_su_t10, reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 10, 0.47).
narrative_ontology:measurement(read_su_t15, reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 15, 0.52).
narrative_ontology:measurement(read_su_t20, reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(read_su_t25, reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 25, 0.59).
narrative_ontology:measurement(read_su_t30, reading_acquisition_legitimacy__structured_literacy_remediation, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reading_acquisition_legitimacy__structured_literacy_remediation, identity_coordination).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__structured_literacy_remediation, reading_acquisition_legitimacy__phonics_decoding_primacy).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__structured_literacy_remediation, reading_acquisition_legitimacy__whole_language_meaning_primacy).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__structured_literacy_remediation, reading_acquisition_legitimacy__balanced_literacy_integration).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the reading_acquisition_legitimacy kernel. Sibling readings instantiate different constraints over the same educational arrangement with different epsilon values. This reading's epsilon is driven by the mandate-and-procurement apparatus that carries the structured-literacy principle; the phonics_decoding_primacy reading isolates the code-emphasis claim with a lower epsilon; whole_language_meaning_primacy authors the same arrangement from the immersion side; balanced_literacy_integration authors it as a negotiated middle. They are linked, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(reading_acquisition_legitimacy__structured_literacy_remediation, powerless, 0.65).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
