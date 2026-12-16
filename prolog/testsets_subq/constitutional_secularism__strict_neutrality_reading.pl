% ============================================================================
% CONSTRAINT STORY: constitutional_secularism__strict_neutrality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_secularism__strict_neutrality_reading, []).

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
 *   constraint_id: constitutional_secularism__strict_neutrality_reading
 *   human_readable: Strict Neutrality Reading of Constitutional Secularism
 *   domain: constitutional_law/religious_governance
 *
 * SUMMARY:
 *   Constitutional secularism, in this reading, is the principle that the
 *   state stands at equal distance from every religion: it may neither prefer
 *   one to another nor interfere in their internal affairs. The reading has a
 *   genuine coordination function in a polity divided along religious lines,
 *   and it also has a real distributional structure. Abstention from internal
 *   reform leaves religious hierarchies in control of community life,
 *   allocates women's rights to those hierarchies, and requires courts to
 *   decide, case by case, what counts as religion at all. The state
 *   simultaneously abstains from doctrine and administers religious
 *   institutions, which is the central tension the metrics record rather than
 *   resolve. This is one reading of the constitutional_secularism kernel; the
 *   principled-intervention and reformist readings place the line differently
 *   and would produce different beneficiary and victim sets.
 *
 * KEY AGENTS:
 *   - - constitutional_courts: Primary interpreter (institutional/analytical) â defines the boundary of religion and reviews state regulation
 *   - - legislative_executive_state: Administrator and agenda setter (institutional/mobile) â abstains from internal reform while administering religious institutions
 *   - - religious_institutional_hierarchies: Beneficiary (organized/constrained) â holds autonomy over internal religious life
 *   - - religious_minority_communities: Payer (organized/constrained) â bears the burden of proving its practices protected
 *   - - women_subject_to_religious_personal_law: Payer (powerless/trapped) â bears the cost of non-interference
 *   - - reform_minded_believers: Payer (moderate/constrained) â wants internal change without state support
 *   - - small_sects_outside_essential_practice_doctrine: Excluded payer (powerless/trapped) â not recognized in the litigation that defines religion
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_secularism__strict_neutrality_reading, 0.38).
domain_priors:suppression_score(constitutional_secularism__strict_neutrality_reading, 0.35).
domain_priors:theater_ratio(constitutional_secularism__strict_neutrality_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_secularism__strict_neutrality_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(constitutional_secularism__strict_neutrality_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(constitutional_secularism__strict_neutrality_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_secularism__strict_neutrality_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(constitutional_secularism__strict_neutrality_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_secularism__strict_neutrality_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_secularism__strict_neutrality_reading, "Strict Neutrality Reading of Constitutional Secularism").
narrative_ontology:topic_domain(constitutional_secularism__strict_neutrality_reading, "constitutional_law/religious_governance").

domain_priors:requires_active_enforcement(constitutional_secularism__strict_neutrality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_secularism__strict_neutrality_reading, '19237a47-9593-4093-8c53-cebcb30b104e').
narrative_ontology:cs_kernel_codification('19237a47-9593-4093-8c53-cebcb30b104e', fixed_text).
narrative_ontology:cs_authority_grounding('19237a47-9593-4093-8c53-cebcb30b104e', lineage).
narrative_ontology:cs_interpretation_layer_present('19237a47-9593-4093-8c53-cebcb30b104e').
narrative_ontology:cs_reading_relation('19237a47-9593-4093-8c53-cebcb30b104e', constitutional_secularism__principled_intervention_reading, coexists_with).
narrative_ontology:cs_reading_relation('19237a47-9593-4093-8c53-cebcb30b104e', constitutional_secularism__reformist_reading, influences).
narrative_ontology:cs_axiom('19237a47-9593-4093-8c53-cebcb30b104e', foundational, state_must_not_adjudicate_religious_truth).
narrative_ontology:cs_axiom_status(state_must_not_adjudicate_religious_truth, holdable).
narrative_ontology:cs_axiom_grounding('19237a47-9593-4093-8c53-cebcb30b104e', state_must_not_adjudicate_religious_truth, deontological).
narrative_ontology:cs_axiom('19237a47-9593-4093-8c53-cebcb30b104e', secondary, equal_distance_requires_symmetric_non_recognition).
narrative_ontology:cs_axiom_status(equal_distance_requires_symmetric_non_recognition, holdable).
narrative_ontology:cs_axiom_grounding('19237a47-9593-4093-8c53-cebcb30b104e', equal_distance_requires_symmetric_non_recognition, conventional).
narrative_ontology:cs_reference_frame('19237a47-9593-4093-8c53-cebcb30b104e', strict_state_abstention_from_religious_doctrine).
narrative_ontology:cs_drift_state('19237a47-9593-4093-8c53-cebcb30b104e', contemporary_judicial_administration_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('19237a47-9593-4093-8c53-cebcb30b104e', '').
narrative_ontology:cs_kernel_id(constitutional_secularism__strict_neutrality_reading, constitutional_secularism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_secularism__strict_neutrality_reading, legislative_executive_state).
narrative_ontology:constraint_beneficiary(constitutional_secularism__strict_neutrality_reading, religious_institutional_hierarchies).
narrative_ontology:constraint_victim(constitutional_secularism__strict_neutrality_reading, religious_minority_communities).
narrative_ontology:constraint_victim(constitutional_secularism__strict_neutrality_reading, women_subject_to_religious_personal_law).
narrative_ontology:constraint_victim(constitutional_secularism__strict_neutrality_reading, reform_minded_believers).
narrative_ontology:constraint_victim(constitutional_secularism__strict_neutrality_reading, small_sects_outside_essential_practice_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hear challenges under the religion clauses and must decide, case by case, which practices are protected and which state regulations count as interference. They draw the line between the religious and the secular for institutions that cannot opt out of the court's definition, and their rulings become the operating rules for every other seat.
narrative_ontology:constraint_stakeholder(constitutional_secularism__strict_neutrality_reading, constitutional_courts, agenda_setter,
    institutional, generational, analytical, national).

% Passes general laws that apply to everyone, administers religious endowments and trusts, and chooses when to intervene in internal religious matters and when to abstain. Abstention spares it the political cost of reform and leaves it as trustee over substantial religious property, while it still collects the legitimacy of appearing even-handed.
narrative_ontology:constraint_stakeholder(constitutional_secularism__strict_neutrality_reading, legislative_executive_state, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(constitutional_secularism__strict_neutrality_reading, legislative_executive_state, beneficiary).

% Clerics, trusts, and boards that govern internal religious life. Non-interference leaves them to set practices and control institutions, subject only to the requirement that a court accept a practice as religious. They carry the cost of proving essentiality when challenged, but they hold the benefit of autonomy from outside reform.
narrative_ontology:constraint_stakeholder(constitutional_secularism__strict_neutrality_reading, religious_institutional_hierarchies, beneficiary,
    organized, generational, constrained, national).

% Their institutions are regulated, their practices are tested against a standard of what counts as religious, and the general law that applies to them is written by a majority. They can litigate, but they cannot leave the jurisdiction, and the burden of showing a practice deserves protection falls on them.
narrative_ontology:constraint_stakeholder(constitutional_secularism__strict_neutrality_reading, religious_minority_communities, payer,
    organized, biographical, constrained, national).

% Their rights in marriage, inheritance, and worship are settled by community institutions that the state declines to reform. They bear the consequences of that allocation and have no exit from the community framework short of abandoning family and self-understanding.
narrative_ontology:constraint_stakeholder(constitutional_secularism__strict_neutrality_reading, women_subject_to_religious_personal_law, payer,
    powerless, biographical, trapped, national).

% They want practices inside their own communities changed and look to the state to do it. Non-interference leaves them to persuade their co-religionists, so they pay the cost of internal reform without state support, and the general law gives them no leverage inside the community.
narrative_ontology:constraint_stakeholder(constitutional_secularism__strict_neutrality_reading, reform_minded_believers, payer,
    moderate, biographical, constrained, national).

% Their practices are not recognized as central to a recognized religion, so the protection the settlement offers does not reach them. They are rarely present in the litigation that defines what counts as religion, and they lack the resources to be present.
narrative_ontology:constraint_stakeholder(constitutional_secularism__strict_neutrality_reading, small_sects_outside_essential_practice_doctrine, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(constitutional_secularism__strict_neutrality_reading, small_sects_outside_essential_practice_doctrine, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_secularism__strict_neutrality_reading, legislative_executive_state).
narrative_ontology:fixing_cost_class(constitutional_secularism__strict_neutrality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: It establishes one common rule for how a plural state will treat every religious community: no establishment, no preference, no interference in doctrine. That solves a real collective-action problem, because without a settled rule the state becomes the prize of a religious majority and every community has reason to fear the others' capture of it.
% TRANSFER_FUNCTION: It moves authority over religious life: from the state to communities and their institutions, and from communities to courts, which decide what counts as religion and what counts as interference. It also moves costs: litigation and compliance burdens fall on those whose practices are not recognized, and the cost of unmet reform falls on those who cannot exit their community.
% ABSENT_VOICES: Women subject to personal law, small sects whose practices are not recognized as essential, and nonbelievers appear through litigation or not at all; they would object that non-interference allocates their rights to institutions they did not choose. They are represented here as the trapped and excluded seats, not as parties to the doctrinal settlement.
% DISAPPEARANCE_RATIONALE: If the strict neutrality reading vanished overnight, courts would lose the boundary rule they apply, the state would be free to intervene in doctrine, endowment administration and personal-law arrangements would be renegotiated, and communities would have to defend their autonomy on new terms. The constitutional order and the institutions built around it would visibly reorganize.
% FOUNDING_PROBLEM: How a newly independent, deeply religious and plural society prevents the state from becoming the instrument of one community, guarantees equal citizenship across communities, and still leaves room to reform practices that harm members.
% FOUNDING_PROBLEM_CORROBORATION: Courts and defenders of the settlement attest that the problem is still live, citing ongoing sectarian conflict and majoritarian pressure. Women's-rights litigants, minority institutions, and small sects attest from outside the beneficiary set that the problem has changed rather than been solved: abstention now protects internal authority more than it protects members. Comparative constitutional scholarship on non-establishment regimes documents the same split. No single seat can settle it, and the dispute is itself the status.
narrative_ontology:disappearance_verdict(constitutional_secularism__strict_neutrality_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_secularism__strict_neutrality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_secularism__strict_neutrality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_secularism__strict_neutrality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_secularism__strict_neutrality_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_secularism__strict_neutrality_reading_tests).
:- end_tests(constitutional_secularism__strict_neutrality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.38: the arrangement is not predatory, but it transfers real authority over religious life to courts and community hierarchies and imposes litigation and compliance costs on those outside the protected core. Suppression is 0.35: the constraint is legally enforced but does not require pervasive coercion, since dissenters can litigate, publish, and organize. Theater is 0.40: the language of equal distance is partly performative, since the state actively administers endowments and courts actively determine doctrine while both describe the result as neutral. Accessibility collapse is 0.40 because alternatives remain thinkable (other readings of the same text, amendment, political realignment) though costly. Resistance is 0.55 because communities, women's groups, and reform movements actively contest where the boundary sits. The claimed type and the metrics are authored independently: the tangled-rope claim records that a genuine coordination function and an asymmetric distribution of costs share one structure, while the metrics record how much extraction, suppression, and performance are descriptively present. The temporal series run on a single shared grid (0, 10, ..., 70): extractiveness and theater rise gradually as the administrative and doctrinal apparatus thickened, and the suppression requirement rises modestly as enforcement capacity matured before flattening. The Boltzmann coordination type is identity_coordination, because the settlement's primary function is regulating the boundary between religious identity and state membership, and that is the function whose failure would most directly produce sectarian conflict; enforcement_mechanism and resource_allocation are instrumental to it.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' seat the constraint is a principled boundary-drawing exercise that protects conscience against both state and community coercion. From the state's seat it is a legitimacy resource: abstention converts political conflict into adjudication and leaves the state as trustee rather than target. From the hierarchies' seat it is autonomy. From the women's seat it is authority delegated to institutions they did not choose and cannot exit. From minority institutions' seat it is a neutral standard administered by the majority's courts. The engine computes these as different seats over the same structural data; this commentary does not decide between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the state apparatus, which collects legitimacy and administrative control, and religious institutional hierarchies, which collect internal authority. Both sit near the beneficiary end. Victims: minority communities (regulated, burdened to prove essentiality), women under personal law (trapped, no exit), reform-minded believers (constrained, no state leverage), and small sects (excluded from protection). These sit near the target end, with women and small sects nearest the full-target pole because their exit options are the most closed. No directionality overrides were authored: the beneficiary/victim declarations plus exit options already differentiate the seats, and the courts' position is an interpretive role rather than a declared beneficiary position, so an override would add a claim the structural data does not support.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabelings are possible here and the classification prevents both. Reading the settlement as pure coordination would hide that its burden falls on specific communities and on women, and that abstention is not costless to those left under community authority. Reading it as pure extraction would hide that it does solve a real problem of plural coexistence and that many believers value non-interference. The tangled-rope claim records that coordination and extraction are the same structure: the autonomy that protects a community is the authority that binds its members. Whether the founding problem is still live is contested, which is why founding_problem_status is 'contested' rather than 'dead' or 'live'; if it were dead while the arrangement persisted, the mismatch consumer would flag a mandatrophy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    neutrality_baseline_majoritarian_embedding,
    'Is ''equal distance'' genuinely equidistant, or does the unmarked baseline of the general law encode majority religious culture so that neutrality operates as preference in practice?',
    'Case-by-case comparison of how courts classify majority-associated practices (as culture, custom, or secular regulation) versus minority-associated practices (as religion requiring proof of essentiality), together with an audit of general laws that are neutral in form but traceable to a religious majority''s norms.',
    'If the baseline is embedded, the extraction borne by minorities is higher than the base metric records and the reading approaches preferential establishment; if not, the distributional asymmetry is attributable to exit options and litigation capacity alone.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(neutrality_baseline_majoritarian_embedding, conceptual, 'Whether strict neutrality is symmetric in practice or embeds a majority baseline.').

omega_variable(
    state_endowment_administration_compatibility,
    'Can the state''s statutory administration of religious endowments and trusts be reconciled with a reading that forbids interference in religion?',
    'An audit comparing state powers over majority versus minority institutions (appointment of trustees, use of funds, property disputes) and an assessment of whether courts treat such administration as regulating the ''secular'' affairs of religion.',
    'If administration is interference, the reading is internally inconsistent and the extraction side of the structure is larger than authored; if it is separable trusteeship, the reading holds and the tension is administrative rather than doctrinal.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(state_endowment_administration_compatibility, empirical, 'Whether trusteeship over religious property is compatible with non-interference.').

omega_variable(
    reading_under_determination_across_kernel,
    'This constraint is one reading (strict_neutrality_reading) of kernel constitutional_secularism; what would the sibling readings change structurally?',
    'Generate and compare the sibling constraints (principled_intervention_reading, reformist_reading) with their own beneficiary/victim sets and metrics, and compare at the kernel level rather than merging readings.',
    'The reformist reading would make women and marginalized groups beneficiaries of state action and religious hierarchies payers, reversing parts of this reading''s directionality. Because the readings instantiate different constraints, their extractiveness values are not commensurable within a single story.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_under_determination_across_kernel, conceptual, 'Committer structure: how sibling readings of the same kernel differ structurally.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_secularism__strict_neutrality_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_secularism__strict_neutrality_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(cons_tr_t10, constitutional_secularism__strict_neutrality_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(cons_tr_t20, constitutional_secularism__strict_neutrality_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(cons_tr_t30, constitutional_secularism__strict_neutrality_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(cons_tr_t40, constitutional_secularism__strict_neutrality_reading, theater_ratio, 40, 0.33).
narrative_ontology:measurement(cons_tr_t50, constitutional_secularism__strict_neutrality_reading, theater_ratio, 50, 0.36).
narrative_ontology:measurement(cons_tr_t60, constitutional_secularism__strict_neutrality_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(cons_tr_t70, constitutional_secularism__strict_neutrality_reading, theater_ratio, 70, 0.4).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(cons_be_t10, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 10, 0.25).
narrative_ontology:measurement(cons_be_t20, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 20, 0.28).
narrative_ontology:measurement(cons_be_t30, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 30, 0.31).
narrative_ontology:measurement(cons_be_t40, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 40, 0.34).
narrative_ontology:measurement(cons_be_t50, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 50, 0.36).
narrative_ontology:measurement(cons_be_t60, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 60, 0.37).
narrative_ontology:measurement(cons_be_t70, constitutional_secularism__strict_neutrality_reading, base_extractiveness, 70, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(cons_su_t10, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 10, 0.23).
narrative_ontology:measurement(cons_su_t20, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 20, 0.26).
narrative_ontology:measurement(cons_su_t30, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 30, 0.28).
narrative_ontology:measurement(cons_su_t40, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 40, 0.3).
narrative_ontology:measurement(cons_su_t50, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 50, 0.32).
narrative_ontology:measurement(cons_su_t60, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 60, 0.34).
narrative_ontology:measurement(cons_su_t70, constitutional_secularism__strict_neutrality_reading, suppression_requirement, 70, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_secularism__strict_neutrality_reading, identity_coordination).
narrative_ontology:affects_constraint(constitutional_secularism__strict_neutrality_reading, constitutional_secularism__principled_intervention_reading).
narrative_ontology:affects_constraint(constitutional_secularism__strict_neutrality_reading, constitutional_secularism__reformist_reading).

% DUAL FORMULATION NOTE:
% The constitutional_secularism kernel decomposes into three readings instantiating distinct constraints: strict neutrality (state equidistance and non-interference), principled intervention (the state may intervene for reform and protection of weaker sections), and reformist (affirmative duty superseding autonomy claims). The strict-neutrality reading is upstream in practice: its doctrinal hold shapes the legitimacy conditions under which the other readings operate, which is why it is linked as influencing the reformist reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
