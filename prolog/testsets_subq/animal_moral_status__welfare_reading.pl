% ============================================================================
% CONSTRAINT STORY: animal_moral_status__welfare_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_moral_status__welfare_reading, []).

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
 *   constraint_id: animal_moral_status__welfare_reading
 *   human_readable: Animal Welfare Standard: Regulated Use with Minimized Suffering
 *   domain: ethics/legal philosophy/animal studies
 *
 * SUMMARY:
 *   The welfare reading holds that animals are sentient beings whose
 *   suffering should be minimized within systems of regulated use: cruelty is
 *   wrong, and use is permissible when it is humane. The constraint is the
 *   standing arrangement that reading describes: a legal-moral regime of
 *   standards, inspection, certification, and slaughter rules governing
 *   animals held for food, research, work, and companionship. The regime
 *   coordinates a genuine moral consensus about cruelty while distributing
 *   its costs and benefits unevenly. Animals bear the suffering that the
 *   standards permit; industries keep the use and receive moral license;
 *   consumers receive cheap products and moral comfort; welfare organizations
 *   and regulators derive standing from administering the compromise. The
 *   metric profile is authored as descriptively true of that arrangement, and
 *   the claimed type is authored independently from the structural facts:
 *   there is a real coordination function, there is asymmetric extraction,
 *   and the structure requires active enforcement to hold.
 *
 * KEY AGENTS:
 *   - animals_under_regulated_use: Primary target (powerless/trapped) â bears the suffering the standards permit
 *   - regulated_animal_industries: Primary beneficiary (institutional/constrained) â keeps the use and receives moral license
 *   - animal_welfare_organizations: Beneficiary and standard-setter (organized/mobile) â gains legitimacy from administering the compromise
 *   - government_regulatory_agencies: Agenda setter (institutional/constrained) â writes and enforces the standards
 *   - consumers_of_animal_products: Beneficiary (organized/mobile) â cheap products and moral comfort
 *   - abolitionist_advocates: Excluded (organized/constrained) â would object to use itself, not seated at the table
 *   - animal_law_scholars: Analytical observer (analytical/analytical) â sees the full structure without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_moral_status__welfare_reading, 0.45).
domain_priors:suppression_score(animal_moral_status__welfare_reading, 0.5).
domain_priors:theater_ratio(animal_moral_status__welfare_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_moral_status__welfare_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(animal_moral_status__welfare_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(animal_moral_status__welfare_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_moral_status__welfare_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(animal_moral_status__welfare_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_moral_status__welfare_reading, tangled_rope).
narrative_ontology:human_readable(animal_moral_status__welfare_reading, "Animal Welfare Standard: Regulated Use with Minimized Suffering").
narrative_ontology:topic_domain(animal_moral_status__welfare_reading, "ethics/legal philosophy/animal studies").

domain_priors:requires_active_enforcement(animal_moral_status__welfare_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_moral_status__welfare_reading, '3e72c201-b301-4438-8500-f16ead3ca280').
narrative_ontology:cs_kernel_codification('3e72c201-b301-4438-8500-f16ead3ca280', formalized).
narrative_ontology:cs_authority_grounding('3e72c201-b301-4438-8500-f16ead3ca280', expertise).
narrative_ontology:cs_interpretation_layer_present('3e72c201-b301-4438-8500-f16ead3ca280').
narrative_ontology:cs_reading_relation('3e72c201-b301-4438-8500-f16ead3ca280', animal_moral_status__property_reading, influences).
narrative_ontology:cs_reading_relation('3e72c201-b301-4438-8500-f16ead3ca280', animal_moral_status__abolitionist_reading, coexists_with).
narrative_ontology:cs_axiom('3e72c201-b301-4438-8500-f16ead3ca280', foundational, sentience_grounds_moral_consideration).
narrative_ontology:cs_axiom_status(sentience_grounds_moral_consideration, holdable).
narrative_ontology:cs_axiom_grounding('3e72c201-b301-4438-8500-f16ead3ca280', sentience_grounds_moral_consideration, empirically_contingent).
narrative_ontology:cs_axiom('3e72c201-b301-4438-8500-f16ead3ca280', foundational, humane_standards_legitimate_continued_use).
narrative_ontology:cs_axiom_status(humane_standards_legitimate_continued_use, holdable).
narrative_ontology:cs_axiom_grounding('3e72c201-b301-4438-8500-f16ead3ca280', humane_standards_legitimate_continued_use, instrumental).
narrative_ontology:cs_reference_frame('3e72c201-b301-4438-8500-f16ead3ca280', sentience_grounded_regulated_use).
narrative_ontology:cs_drift_state('3e72c201-b301-4438-8500-f16ead3ca280', contemporary_industrial_scale, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3e72c201-b301-4438-8500-f16ead3ca280', '').
narrative_ontology:cs_kernel_id(animal_moral_status__welfare_reading, animal_moral_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_moral_status__welfare_reading, regulated_animal_industries).
narrative_ontology:constraint_beneficiary(animal_moral_status__welfare_reading, animal_welfare_organizations).
narrative_ontology:constraint_beneficiary(animal_moral_status__welfare_reading, consumers_of_animal_products).
narrative_ontology:constraint_victim(animal_moral_status__welfare_reading, animals_under_regulated_use).
narrative_ontology:constraint_vindicates(animal_moral_status__welfare_reading, sentience_as_moral_status_criterion).
narrative_ontology:constraint_vindicates(animal_moral_status__welfare_reading, humane_use_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Live inside the standards they are subject to: housed, handled, transported, and killed under rules written by others. The rules limit some pain and permit much of it. They cannot refuse the arrangement or leave it, and their own preferences among conditions are rarely measured. What protection they receive arrives through human proxies.
narrative_ontology:constraint_stakeholder(animal_moral_status__welfare_reading, animals_under_regulated_use, payer,
    powerless, biographical, trapped, global).

% Raise, process, and sell animals or animal products. They must meet the welfare standards to keep operating lawfully, and in exchange they receive moral license and a stable market: compliance certifies them as humane and softens the demand that they stop. They lobby over the content of the standards and bear costs when the standards tighten.
narrative_ontology:constraint_stakeholder(animal_moral_status__welfare_reading, regulated_animal_industries, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(animal_moral_status__welfare_reading, regulated_animal_industries, agenda_setter).

% Set, certify, or contest welfare standards and speak publicly for animals. Their standing depends on the regulated-use system they seek to improve: they gain legitimacy and members from the arrangement, and their critiques are addressed to it rather than to ending it. They bear the costs of fundraising dependence and of compromise with the industries they audit.
narrative_ontology:constraint_stakeholder(animal_moral_status__welfare_reading, animal_welfare_organizations, beneficiary,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(animal_moral_status__welfare_reading, animal_welfare_organizations, agenda_setter).

% Write and enforce the welfare rules, inspect premises, and prosecute cruelty. They hold legal authority over both the animals and the industries, but their capacity is budget-limited and their standards are shaped by the industries they regulate. They answer to legislatures and courts for the balance they strike.
narrative_ontology:constraint_stakeholder(animal_moral_status__welfare_reading, government_regulatory_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Buy and eat the products. They receive cheap food and the moral comfort of labels saying the animals were treated well, and they bear almost none of the costs directly. Exit is easy in principle â they can stop buying â and rarely taken. They are the diffuse demand the arrangement serves.
narrative_ontology:constraint_stakeholder(animal_moral_status__welfare_reading, consumers_of_animal_products, beneficiary,
    organized, biographical, mobile, national).

% Argue that regulating use legitimizes it and that animals should not be used at all. They are admitted to consultations but not to the authoritative standard-setting, and their position is treated as outside the range of reasonable policy. They bear social costs for the claim and have almost no exit except continuing to argue.
narrative_ontology:constraint_stakeholder(animal_moral_status__welfare_reading, abolitionist_advocates, excluded,
    organized, generational, constrained, national).

% Study the statutes, case law, and welfare science without using animals or setting standards. They document how the rules are interpreted and where the lines are drawn. They neither collect from the system nor pay its costs, though their analyses can shift the terms of the debate.
narrative_ontology:constraint_stakeholder(animal_moral_status__welfare_reading, animal_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_moral_status__welfare_reading, regulated_animal_industries).
narrative_ontology:fixing_cost_class(animal_moral_status__welfare_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sets a shared, enforceable floor for the treatment of animals held in human use: it defines what counts as cruelty, coordinates inspection and certification across industries and jurisdictions, and lets people who disagree about the morality of use agree on limits to suffering.
% TRANSFER_FUNCTION: Transfers continued legal authority over animals' lives to regulated industries and consumers while transferring the residual suffering onto the animals; it transfers legitimacy to the industries certified as humane and to the welfare bodies that certify them.
% ABSENT_VOICES: The animals themselves cannot speak or consent; their preferences among housing and handling systems are rarely measured and never authoritative. Advocates who reject use altogether are consulted but not seated at the standard-setting table, and the animals' interest in not being used has no representative in the room.
% DISAPPEARANCE_RATIONALE: If the welfare regime vanished overnight, farms and abattoirs would lose their legal license, inspectors would stop visiting, and the moral cover that lets consumers and industries continue would collapse. The field would reorganize around either unregulated use or abolitionist pressure, and both industries and welfare bodies would be reconstituted.
% FOUNDING_PROBLEM: Industrial and agricultural animal use produced visible, avoidable suffering with no shared standard for what counted as humane and no legal line between cruelty and ordinary practice.
% FOUNDING_PROBLEM_CORROBORATION: Welfare organizations attest that the problem is still live and that standards need strengthening; regulated industries attest it is substantially solved by current standards. From outside the beneficiary set, abolitionist scholarship and independent veterinary inspection data attest that suffering remains routine under compliant conditions, so the founding problem of cruelty is at best partly solved and the founding function of legitimization was never acknowledged.
narrative_ontology:disappearance_verdict(animal_moral_status__welfare_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_moral_status__welfare_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_moral_status__welfare_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_moral_status__welfare_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_moral_status__welfare_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_moral_status__welfare_reading_tests).
:- end_tests(animal_moral_status__welfare_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The welfare regime does real work: it defines cruelty, funds inspection, prosecutes the worst conduct, and has reduced some suffering relative to unregulated use. That is why the coordination function is genuine and pure-extraction labelling would be wrong. But compliance does not end suffering: routine confinement, mutilation, transport, and killing are legal under standards, so extractiveness is authored at 0.45 rather than near zero. Suppression is 0.50 because the animals' captivity is total and the legal structure forecloses non-use alternatives for the humans who hold them. Theater is 0.42: certification, labeling, and assurance schemes have multiplied faster than outcome measures, so a growing share of activity produces reassurance rather than welfare. Accessibility collapse is 0.35 because alternatives to regulated use remain thinkable and are actively advocated, but are institutionally marginal. Resistance is 0.40: industries resist tightening, advocates resist the arrangement itself. Measurement grid: one shared six-point grid across all three tracked metrics. base_extractiveness rises from 0.38 to 0.45 as industrial scale outpaces standards; theater_ratio rises from 0.18 to 0.42 as assurance substitutes for inspection; suppression_requirement falls from 0.58 to 0.50 as public enforcement capacity is replaced by industry self-certification.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's and the industry's seats this is a working coordination system that has made animal treatment better than it would otherwise be; from the animal's seat and the abolitionist's seat the same structure is a legitimizing apparatus that continues to impose the suffering it claims to minimize. The engine computes each seat's type from power, exit, and the declared beneficiary/victim structure rather than from the rhetoric, so the divergence should appear as a difference between the beneficiary seats and the trapped payer seat.
 *
 * DIRECTIONALITY LOGIC:
 *   animals_under_regulated_use are declared victims: powerless, trapped, with no exit from the arrangement, so their directionality sits near the full-target end and their effective extraction is amplified. regulated_animal_industries and consumers_of_animal_products are declared beneficiaries: they keep the use and receive moral license, so their directionality sits near the beneficiary end and their effective extraction is damped or inverted into subsidy. animal_welfare_organizations are beneficiaries with a standard-setting role: their legitimacy depends on the arrangement, which pulls them toward the beneficiary end, but they bear real costs of compromise, so their seat should compute intermediate. abolitionist_advocates are excluded rather than coordinated: their exclusion is what the arrangement's legitimacy requires. animal_law_scholars are neutral observers.
 *
 * MANDATROPHY ANALYSIS:
 *   The welfare arrangement's founding mandate was to stop cruelty; whether that mandate is still live is contested. If the standards now primarily certify use rather than reduce suffering, the mandate has atrophied while the institution persists, which is the mandatrophy signature. The classification resists both mislabels: pure coordination would ignore that the suffering is asymmetric and borne by the trapped seat; pure extraction would ignore that the standards do reduce suffering and coordinate a real moral disagreement. Tangled rope records both: a genuine coordination function and asymmetric extraction through the same structure, held in place by active enforcement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the animal_moral_status kernel does this constraint instantiate, and what would a sibling reading change structurally?',
    'Compare this reading against its siblings: the property_reading denies animals independent moral standing, which would collapse the victim set to economically valued suffering; the abolitionist_reading treats use itself as the violation, which would move animals from victims-of-cruelty to victims-of-use.',
    'If this reading is really property management in welfare dress, effective extraction approaches the property reading''s; if it is a transitional stage toward abolition, the use-permission premise rather than the standards is the structure to measure.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Records that this story is the welfare_reading of the animal_moral_status kernel, with property_reading and abolitionist_reading as siblings.').

omega_variable(
    use_method_separability,
    'Is the permissibility of use separable from the methods of use, or does regulating methods legitimize the use it regulates?',
    'Compare jurisdictions with strict welfare rules against those with near-abolitionist rules (fur farming bans, crate bans, slaughter requirements), and measure whether method regulation reduces suffering without reinforcing demand for the product.',
    'If separable, the coordination function is genuine and extractiveness belongs near the low end; if inseparable, the welfare standard is partly a legitimizing function and extractiveness should rise toward the abolitionist reading''s assessment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(use_method_separability, empirical, 'Whether method regulation is independent of the use it regulates.').

omega_variable(
    legitimacy_vs_suffering_function,
    'How much of the welfare regime''s activity actually reduces animal suffering, and how much produces moral license for industries and legitimacy for welfare organizations?',
    'Audit certification schemes against outcome measures (mortality, morbidity, behavioral indicators) and compare industry growth under certification with growth absent it.',
    'A high legitimacy share would move the classification toward extraction-dominant; a high suffering-reduction share toward coordination-dominant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_vs_suffering_function, empirical, 'The split between the welfare regime''s coordination and legitimizing functions.').

omega_variable(
    animal_interest_representation,
    'Who can legitimately speak for animals in standard-setting, and do proxy representatives (welfare organizations, veterinarians, industry scientists) track animal interests or institutional interests?',
    'Compare standards set under different representative configurations, and use preference studies measuring animals'' own choices among housing and handling conditions.',
    'If proxies systematically diverge from animal interests, effective suppression and extraction are higher than the declared structural data show.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(animal_interest_representation, conceptual, 'Whether proxy representation of animals is genuine or institutional.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_moral_status__welfare_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t0, animal_moral_status__welfare_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(anim_tr_t8, animal_moral_status__welfare_reading, theater_ratio, 8, 0.22).
narrative_ontology:measurement(anim_tr_t16, animal_moral_status__welfare_reading, theater_ratio, 16, 0.27).
narrative_ontology:measurement(anim_tr_t24, animal_moral_status__welfare_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(anim_tr_t32, animal_moral_status__welfare_reading, theater_ratio, 32, 0.37).
narrative_ontology:measurement(anim_tr_t40, animal_moral_status__welfare_reading, theater_ratio, 40, 0.42).

% Extraction over time
narrative_ontology:measurement(anim_be_t0, animal_moral_status__welfare_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(anim_be_t8, animal_moral_status__welfare_reading, base_extractiveness, 8, 0.4).
narrative_ontology:measurement(anim_be_t16, animal_moral_status__welfare_reading, base_extractiveness, 16, 0.41).
narrative_ontology:measurement(anim_be_t24, animal_moral_status__welfare_reading, base_extractiveness, 24, 0.42).
narrative_ontology:measurement(anim_be_t32, animal_moral_status__welfare_reading, base_extractiveness, 32, 0.44).
narrative_ontology:measurement(anim_be_t40, animal_moral_status__welfare_reading, base_extractiveness, 40, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t0, animal_moral_status__welfare_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(anim_su_t8, animal_moral_status__welfare_reading, suppression_requirement, 8, 0.56).
narrative_ontology:measurement(anim_su_t16, animal_moral_status__welfare_reading, suppression_requirement, 16, 0.54).
narrative_ontology:measurement(anim_su_t24, animal_moral_status__welfare_reading, suppression_requirement, 24, 0.53).
narrative_ontology:measurement(anim_su_t32, animal_moral_status__welfare_reading, suppression_requirement, 32, 0.51).
narrative_ontology:measurement(anim_su_t40, animal_moral_status__welfare_reading, suppression_requirement, 40, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_moral_status__welfare_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(animal_moral_status__welfare_reading, animal_moral_status__property_reading).
narrative_ontology:affects_constraint(animal_moral_status__welfare_reading, animal_moral_status__abolitionist_reading).

% DUAL FORMULATION NOTE:
% The animal_moral_status kernel decomposes into three readings with distinct epsilon values over the same referent: property_reading (animals as resources; lowest moral consideration, highest tolerance for suffering), welfare_reading (sentience with regulated use; moderate extraction with a genuine coordination function), and abolitionist_reading (use as violation; highest extraction attributed to the standing arrangement). The welfare reading is the operative legal-moral arrangement in most jurisdictions, which is why both siblings are modeled as structurally related to it: it constrains the property reading's reach and absorbs the abolitionist critique into reform.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
