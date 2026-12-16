% ============================================================================
% CONSTRAINT STORY: equal_protection_kernel__colorblind_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equal_protection_kernel__colorblind_reading, []).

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
 *   constraint_id: equal_protection_kernel__colorblind_reading
 *   human_readable: Equal Protection Colorblindness Rule (categorical bar on state racial classification)
 *   domain: constitutional_law/education_policy/civil_rights
 *
 * SUMMARY:
 *   This constraint is one reading of the equal protection kernel: the
 *   reading that the clause categorically forbids the state to classify
 *   citizens by race, whatever the purpose. It is the reading that struck
 *   down race-conscious admissions in 2023 and that disciplines agency use of
 *   race in remedial programs. The kernel is contested: the remedial reading
 *   permits race-conscious action narrowly tailored to documented historical
 *   exclusion or a compelling diversity interest, and the antisubordination
 *   reading takes the clause to forbid entrenching hierarchy while permitting
 *   action that dismantles it. This story generates only the colorblind
 *   reading, with its own epsilon, beneficiary structure, and failure modes;
 *   the siblings are separate constraints linked as a family. Structurally
 *   the reading combines a real coordination function (withdrawing the
 *   state's authority to sort people by race, sparing everyone the official
 *   adjudication of racial membership) with asymmetric extraction (the same
 *   rule closes remedial pathways without creating any obligation to address
 *   the effects it leaves in place). That combination is why it is claimed as
 *   a tangled rope rather than a rope or a snare.
 *
 * KEY AGENTS:
 *   - constitutional_court_majority: agenda setter (institutional/analytical) - issues the controlling categorical rule
 *   - colorblind_litigation_coalitions: beneficiary (organized/mobile) - collects doctrinal and political gains
 *   - race_neutral_criteria_applicants: beneficiary (moderate/constrained) - receives the seats the rule releases
 *   - historically_excluded_students: primary target (powerless/trapped) - bears the distributive costs
 *   - race_conscious_admissions_administrators: target (moderate/constrained) - loses the tools of its practice
 *   - civil_rights_enforcement_agencies: dual-positioned target (institutional/constrained) - loses remedial authority, voice treated as dissent
 *   - remedial_reading_advocates: excluded (organized/constrained) - would object, does not interpret
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_kernel__colorblind_reading, 0.66).
domain_priors:suppression_score(equal_protection_kernel__colorblind_reading, 0.55).
domain_priors:theater_ratio(equal_protection_kernel__colorblind_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_kernel__colorblind_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(equal_protection_kernel__colorblind_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(equal_protection_kernel__colorblind_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_kernel__colorblind_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(equal_protection_kernel__colorblind_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_kernel__colorblind_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_kernel__colorblind_reading, "Equal Protection Colorblindness Rule (categorical bar on state racial classification)").
narrative_ontology:topic_domain(equal_protection_kernel__colorblind_reading, "constitutional_law/education_policy/civil_rights").

domain_priors:requires_active_enforcement(equal_protection_kernel__colorblind_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_kernel__colorblind_reading, '4986fee5-2b7f-414f-b86c-65fab407fc80').
narrative_ontology:cs_kernel_codification('4986fee5-2b7f-414f-b86c-65fab407fc80', fixed_text).
narrative_ontology:cs_authority_grounding('4986fee5-2b7f-414f-b86c-65fab407fc80', lineage).
narrative_ontology:cs_interpretation_layer_present('4986fee5-2b7f-414f-b86c-65fab407fc80').
narrative_ontology:cs_reading_relation('4986fee5-2b7f-414f-b86c-65fab407fc80', equal_protection_kernel__remedial_reading, forecloses).
narrative_ontology:cs_reading_relation('4986fee5-2b7f-414f-b86c-65fab407fc80', equal_protection_kernel__antisubordination_reading, forecloses).
narrative_ontology:cs_axiom('4986fee5-2b7f-414f-b86c-65fab407fc80', foundational, racial_classification_per_se_unconstitutional).
narrative_ontology:cs_axiom_status(racial_classification_per_se_unconstitutional, holdable).
narrative_ontology:cs_axiom_grounding('4986fee5-2b7f-414f-b86c-65fab407fc80', racial_classification_per_se_unconstitutional, deontological).
narrative_ontology:cs_axiom('4986fee5-2b7f-414f-b86c-65fab407fc80', secondary, equality_measured_by_identical_standards_not_group_outcomes).
narrative_ontology:cs_axiom_status(equality_measured_by_identical_standards_not_group_outcomes, holdable).
narrative_ontology:cs_axiom_grounding('4986fee5-2b7f-414f-b86c-65fab407fc80', equality_measured_by_identical_standards_not_group_outcomes, conventional).
narrative_ontology:cs_reference_frame('4986fee5-2b7f-414f-b86c-65fab407fc80', categorical_racial_neutrality_frame).
narrative_ontology:cs_drift_state('4986fee5-2b7f-414f-b86c-65fab407fc80', contemporary_post_affirmative_action_jurisprudence, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4986fee5-2b7f-414f-b86c-65fab407fc80', '').
narrative_ontology:cs_kernel_id(equal_protection_kernel__colorblind_reading, equal_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_kernel__colorblind_reading, colorblind_litigation_coalitions).
narrative_ontology:constraint_beneficiary(equal_protection_kernel__colorblind_reading, race_neutral_criteria_applicants).
narrative_ontology:constraint_victim(equal_protection_kernel__colorblind_reading, historically_excluded_students).
narrative_ontology:constraint_victim(equal_protection_kernel__colorblind_reading, race_conscious_admissions_administrators).
narrative_ontology:constraint_victim(equal_protection_kernel__colorblind_reading, civil_rights_enforcement_agencies).
narrative_ontology:constraint_vindicates(equal_protection_kernel__colorblind_reading, constitutional_colorblindness_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the equal protection clause and issues the controlling opinions that strike race-conscious programs. Sets the doctrinal agenda by choosing which cases to hear and how broadly to write the rule. It collects nothing from the rule in the way a contractor collects a fee; what it holds is interpretive authority, and its exit is analytical because it can reinterpret the clause at any term.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__colorblind_reading, constitutional_court_majority, agenda_setter,
    institutional, generational, analytical, national).

% Mobilizes plaintiffs, funds litigation, and drafts the arguments courts adopt. They collect the doctrinal victories and the political capital that follows from them. They do not administer the rule, but its expansion increases their influence, and they can move between venues and jurisdictions when one forum is closed to them.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__colorblind_reading, colorblind_litigation_coalitions, beneficiary,
    organized, generational, mobile, national).

% Compete for scarce seats under criteria such as test scores, grades, geography, and legacy that correlate with historical advantage. When race-conscious programs are struck down, the seats those programs would have allocated return to the pool they draw from. They benefit from the rule without having built it, and they cannot exit the admissions competition it governs.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__colorblind_reading, race_neutral_criteria_applicants, beneficiary,
    moderate, immediate, constrained, national).

% Bear the distributive costs: remedial pathways that would have admitted them close, and the resulting underrepresentation persists with no state obligation to address it. They cannot exit the arrangement because it governs every institution they might attend, and they do not set its terms. The rule's incidence follows a status they did not choose and cannot put down.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__colorblind_reading, historically_excluded_students, payer,
    powerless, biographical, trapped, national).

% Run admissions offices that built race-conscious review under prior doctrine. They must now dismantle those programs or carry litigation exposure and institutional liability. Their professional judgment is displaced and their institutions must rebuild pipelines without the tools the rule forbids. They can change jobs, but the rule follows them to any institution they might join.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__colorblind_reading, race_conscious_admissions_administrators, payer,
    moderate, biographical, constrained, regional).

% Administer remedial statutes, consent decrees, and desegregation orders that depend on race-conscious tools. The categorical rule contracts their authority to use those tools, and their institutional voice is received as dissent rather than as a seat at the doctrinal table. They can redirect toward race-neutral enforcement, at the cost of abandoning the cases that motivated the statutes they administer.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__colorblind_reading, civil_rights_enforcement_agencies, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(equal_protection_kernel__colorblind_reading, civil_rights_enforcement_agencies, excluded).

% Historians, civil rights lawyers, and jurists who argue that the clause was written to dismantle caste and that race-conscious remedies are constitutional. They file briefs and write dissents, but they do not set the rule: the controlling opinions treat their premises as outside the inquiry rather than as a competing interpretation to be weighed.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__colorblind_reading, remedial_reading_advocates, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_kernel__colorblind_reading, race_neutral_criteria_applicants).
narrative_ontology:fixing_cost_class(equal_protection_kernel__colorblind_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Withdraws the state's authority to sort citizens by race: it gives every person one predictable legal status that no official can reclassify, and it spares the state from adjudicating whose racial claim is valid and whose remedy is deserved. That is a genuine coordination problem, because race-conscious rules require the state to define racial categories, verify membership, and allocate benefits, and every one of those definitions is contestable.
% TRANSFER_FUNCTION: Moves scarce educational opportunity and the state's remedial obligation away from historically excluded groups and toward applicants who compete under criteria that embed historical advantage, and moves interpretive authority to courts that administer the categorical rule. It also transfers risk: institutions that once ran race-conscious programs now carry litigation exposure for doing so.
% ABSENT_VOICES: Historically excluded applicants, admissions administrators, remedial enforcement agencies, and antisubordination jurists would object that formal neutrality locks in the effects of past discrimination. They appear in the record as dissenters and amici but are absent as interpreters: the controlling framework treats their premises as outside the inquiry, and no excluded seat sets the rule.
% DISAPPEARANCE_RATIONALE: If the categorical rule vanished overnight, universities and agencies with dormant race-conscious programs would resume them within an admissions cycle, seats and remedial resources would redistribute, states that codified neutrality by statute or ballot initiative would face immediate constitutional conflict, and the litigation apparatus built around the rule would reorganize around the remedial and antisubordination readings. The distribution would change quickly; whether it would change durably is contested.
% FOUNDING_PROBLEM: Reconstruction-era equal protection was enacted after a century in which the state assigned legal status by race. The colorblind reading takes the founding problem to be that very practice: the state's authority to classify citizens racially is what enabled caste, so the clause is read to withdraw that authority categorically rather than to police its purposes.
% FOUNDING_PROBLEM_CORROBORATION: The colorblind reading is attested by the clause's text, by the line of descent from the Plessy dissent, and by the litigation coalitions that advanced it. It is contested from outside the benefiting parties: Reconstruction-era Congress enacted race-conscious remedial legislation (the Freedmen's Bureau, education and relief statutes), which antisubordination and remedial historians attest as evidence that the enacting generation did not treat all racial classification as barred. No beneficiary-independent source establishes that the founding problem, as this reading states it, is still live rather than long settled.
narrative_ontology:disappearance_verdict(equal_protection_kernel__colorblind_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_kernel__colorblind_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_kernel__colorblind_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_kernel__colorblind_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_kernel__colorblind_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_kernel__colorblind_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(equal_protection_kernel__colorblind_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(equal_protection_kernel__colorblind_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is scored 0.66: the rule does not merely decline to remedy, it forbids the state to remedy, and the groups that lose the pathway are identifiable. Suppression is 0.55: enforcement is legal rather than violent, but programs are enjoined, institutions carry liability, and the categorical framing chills race-conscious administration before any case is filed. Accessibility collapse is 0.55 rather than higher because race-neutral alternatives (socioeconomic proxies, percent plans, holistic review) remain legally available, so some exits close and others stay open. Resistance is 0.62: two sibling readings, most selective institutions, and parts of the civil rights bureaucracy actively contest the rule. The temporal series sits on one shared grid (0, 28, 86, 110, 130, 147, 155, indexed to years since 1868) so every metric is authored at every examined point. The extraction path is deliberately non-monotonic: high in the post-Reconstruction era when formal equality was applied against Reconstruction remedies, lower during the remedial era, highest after 2023. Suppression requirement tracks enforcement capacity: low at enactment, high in the post-Reconstruction application, lower during the remedial era, rising as the categorical rule is re-entrenched. Theater is low throughout because the rule's function is not merely performed - it is applied - though a rising share of the rhetoric of neutrality accompanies criteria that embed advantage.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the rule is a constitutional principle protecting everyone equally, and the court collects nothing from it; from the historically excluded student's seat the same rule is an identity-indexed barrier that removes the only mechanism that had ever addressed their exclusion. The court's exit is analytical - it can reinterpret tomorrow - while the student's exit is trapped, since the rule governs every institution they might attend. The engine should compute different per-seat types from the same structure: near-beneficiary directionality for the coalitions and neutral-criteria applicants, near-target directionality for excluded students and the administrators whose programs are struck.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations drive low d for colorblind_litigation_coalitions and race_neutral_criteria_applicants: they collect the doctrinal and distributive results without administering the rule. Victim declarations drive high d for historically_excluded_students (powerless, trapped: the maximum target position), race_conscious_admissions_administrators (moderate, constrained), and civil_rights_enforcement_agencies (institutional, constrained). The two institutional seats diverge structurally even though they share a power atom: the court sets the rule and has analytical exit, while the agencies lose authority under it. A power-atom-keyed override cannot express that divergence without mis-scoring one of them, so no override is declared; the beneficiary/victim and exit declarations carry the asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The doctrine's mandate was to dismantle racial caste by withdrawing the state's power to classify by race. Whether that mandate is still live or has inverted is exactly what the readings dispute: on this reading the mandate is live and the remedial era was the deviation; on the sibling readings it has inverted, because the rule now protects a distribution it did not create. The tangled-rope claim keeps the analysis honest in both directions: because the coordination function is real the constraint is not scored as a pure snare, and because the extraction is real it is not scored as a rope. The classification does not adjudicate the dispute; it records that the structure is hybrid.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_framing_underdetermination,
    'Is the equal protection kernel best framed as a rule about racial classification or about racial subordination?',
    'Systematic comparison of the clause''s Reconstruction-era applications and of the doctrinal consequences that follow from each framing, rather than from a single preferred precedent.',
    'If the subordination framing is the better one, the categorical rule is a doctrinal artifact layered above the clause rather than the clause''s meaning, and the extraction measured here is a property of the doctrine, not of the constitutional commitment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_underdetermination, conceptual, 'Classification-focused versus purpose-and-effects-focused framing of the same clause.').

omega_variable(
    historical_meaning_attestation,
    'Did the enacting generation understand equal protection to bar all race-conscious state action, given contemporaneous race-conscious remedial statutes?',
    'Legislative history, floor debates, and the administrative practice of the Reconstruction Congress and the early enforcement statutes.',
    'If it did not, this reading''s lineage claim weakens and its authority grounding shifts from continuity with founding meaning toward practice-based interpretation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(historical_meaning_attestation, empirical, 'Whether the original meaning supports a categorical bar or a purpose-and-effects inquiry.').

omega_variable(
    remedial_pathway_counterfactual,
    'How much representation of historically excluded students would race-neutral alternatives (socioeconomic proxies, percent plans, holistic review) recover if remedial pathways stay closed?',
    'Natural experiments from jurisdictions that banned race-conscious admissions, comparing cohort composition before and after under alternative mechanisms.',
    'If race-neutral alternatives recover most of the lost representation, the extraction measured here is lower than the formal elimination of remedies suggests; if they recover little, the extraction is confirmed and concentrated on the payer seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(remedial_pathway_counterfactual, empirical, 'The counterfactual diversity yield of race-neutral mechanisms.').

omega_variable(
    gain_receipt_ambiguity,
    'Do the gains from the categorical rule accrue to applicants who compete under neutral criteria, or diffusely to the coalitions and institutions that advance the doctrine?',
    'Distributional analysis of admissions shifts following bans, alongside analysis of who finances and staffs the litigation apparatus.',
    'Determines whether gain_flow names a seat or is diffuse, and therefore whether the constraint reads as capture by a coalition or as an impersonal rule with spread receipts.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_receipt_ambiguity, conceptual, 'Where the extraction actually lands: applicant pool or advocacy coalition.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression this rule exercises structural (legal enforcement, liability, injunctions) or internalized by administrators and applicants who pre-emptively abandon race-conscious plans?',
    'Post-enforcement comparison: if race-conscious administration disappears faster than litigation could plausibly account for, the suppression is substantially internalized.',
    'If internalized, the effective suppression is higher than the structural measure suggests, because agents carry the chill with them after the formal barrier is removed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_kernel__colorblind_reading, 0, 155).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_kernel__colorblind_reading, theater_ratio, 0, 0.05).
narrative_ontology:measurement(equa_tr_t28, equal_protection_kernel__colorblind_reading, theater_ratio, 28, 0.1).
narrative_ontology:measurement(equa_tr_t86, equal_protection_kernel__colorblind_reading, theater_ratio, 86, 0.12).
narrative_ontology:measurement(equa_tr_t110, equal_protection_kernel__colorblind_reading, theater_ratio, 110, 0.15).
narrative_ontology:measurement(equa_tr_t130, equal_protection_kernel__colorblind_reading, theater_ratio, 130, 0.17).
narrative_ontology:measurement(equa_tr_t147, equal_protection_kernel__colorblind_reading, theater_ratio, 147, 0.19).
narrative_ontology:measurement(equa_tr_t155, equal_protection_kernel__colorblind_reading, theater_ratio, 155, 0.22).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_kernel__colorblind_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(equa_be_t28, equal_protection_kernel__colorblind_reading, base_extractiveness, 28, 0.6).
narrative_ontology:measurement(equa_be_t86, equal_protection_kernel__colorblind_reading, base_extractiveness, 86, 0.45).
narrative_ontology:measurement(equa_be_t110, equal_protection_kernel__colorblind_reading, base_extractiveness, 110, 0.42).
narrative_ontology:measurement(equa_be_t130, equal_protection_kernel__colorblind_reading, base_extractiveness, 130, 0.48).
narrative_ontology:measurement(equa_be_t147, equal_protection_kernel__colorblind_reading, base_extractiveness, 147, 0.55).
narrative_ontology:measurement(equa_be_t155, equal_protection_kernel__colorblind_reading, base_extractiveness, 155, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equal_protection_kernel__colorblind_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(equa_su_t28, equal_protection_kernel__colorblind_reading, suppression_requirement, 28, 0.5).
narrative_ontology:measurement(equa_su_t86, equal_protection_kernel__colorblind_reading, suppression_requirement, 86, 0.3).
narrative_ontology:measurement(equa_su_t110, equal_protection_kernel__colorblind_reading, suppression_requirement, 110, 0.35).
narrative_ontology:measurement(equa_su_t130, equal_protection_kernel__colorblind_reading, suppression_requirement, 130, 0.4).
narrative_ontology:measurement(equa_su_t147, equal_protection_kernel__colorblind_reading, suppression_requirement, 147, 0.48).
narrative_ontology:measurement(equa_su_t155, equal_protection_kernel__colorblind_reading, suppression_requirement, 155, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_kernel__colorblind_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(equal_protection_kernel__colorblind_reading, equal_protection_kernel__remedial_reading).
narrative_ontology:affects_constraint(equal_protection_kernel__colorblind_reading, equal_protection_kernel__antisubordination_reading).

% DUAL FORMULATION NOTE:
% The equal protection kernel decomposes into three readings that share a referent (the clause and its application) but differ in epsilon, beneficiary structure, and failure modes. This story is the colorblind reading; the remedial reading permits race-conscious action for documented exclusion, and the antisubordination reading targets hierarchy rather than classification. They are linked as a family rather than merged because measuring the kernel one way (classification) and another (subordination) yields different epsilon - per the epsilon-invariance principle that is two constraints, not one with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
