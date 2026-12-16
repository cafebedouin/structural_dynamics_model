% ============================================================================
% CONSTRAINT STORY: marriage_authority__judicial_harmonization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority__judicial_harmonization_reading, []).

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
 *   constraint_id: marriage_authority__judicial_harmonization_reading
 *   human_readable: Judicial Harmonization of Personal Marriage Law via Constitutional Floor
 *   domain: legal/constitutional/comparative_family_law
 *
 * SUMMARY:
 *   This story is one reading of the marriage_authority kernel: the
 *   judicial_harmonization_reading. It models the Supreme Court as the
 *   effective author of a constitutional floor across plural personal law
 *   codes without a uniform civil code. The reading is institutional rather
 *   than a complete normative theory: it can serve gender-rights or
 *   secularist goals while concentrating agenda-setting in courts. Sibling
 *   readings are other constraints, not part of this one.
 *
 * KEY AGENTS:
 *   - supreme_court_judiciary: agenda setter and institutional beneficiary (institutional/constrained) - authors the constitutional floor
 *   - constitutional_rights_claimants: beneficiary (powerless/constrained) - seek remedies but bear litigation costs
 *   - personal_law_communities: payer (organized/constrained) - lose normative authority over family law
 *   - resource_constrained_litigants: payer (powerless/trapped) - cannot sustain appeals
 *   - national_legislature: excluded from adjudication (institutional/mobile) - holds formal codification authority
 *   - comparative_legal_scholars: analytical observer (analytical/analytical) - no direct stake
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority__judicial_harmonization_reading, 0.62).
domain_priors:suppression_score(marriage_authority__judicial_harmonization_reading, 0.48).
domain_priors:theater_ratio(marriage_authority__judicial_harmonization_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority__judicial_harmonization_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(marriage_authority__judicial_harmonization_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(marriage_authority__judicial_harmonization_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority__judicial_harmonization_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(marriage_authority__judicial_harmonization_reading, resistance, 0.64).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority__judicial_harmonization_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority__judicial_harmonization_reading, "Judicial Harmonization of Personal Marriage Law via Constitutional Floor").
narrative_ontology:topic_domain(marriage_authority__judicial_harmonization_reading, "legal/constitutional/comparative_family_law").

domain_priors:requires_active_enforcement(marriage_authority__judicial_harmonization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority__judicial_harmonization_reading, '5c3f40ef-15f2-4c60-a5ac-18f5501e3a86').
narrative_ontology:cs_kernel_codification('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', fixed_text).
narrative_ontology:cs_authority_grounding('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', lineage).
narrative_ontology:cs_interpretation_layer_present('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86').
narrative_ontology:cs_reading_relation('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', marriage_authority__communal_autonomy_reading, influences).
narrative_ontology:cs_reading_relation('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', marriage_authority__secularist_reading, coexists_with).
narrative_ontology:cs_reading_relation('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', marriage_authority__gender_rights_reading, influences).
narrative_ontology:cs_reading_relation('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', marriage_authority__federalist_millet_reading, influences).
narrative_ontology:cs_axiom('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', foundational, constitutional_floor_binds_all_personal_law_codes).
narrative_ontology:cs_axiom_status(constitutional_floor_binds_all_personal_law_codes, holdable).
narrative_ontology:cs_axiom_grounding('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', constitutional_floor_binds_all_personal_law_codes, deontological).
narrative_ontology:cs_axiom('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', foundational, incremental_judicial_review_is_legitimate_harmonization).
narrative_ontology:cs_axiom_status(incremental_judicial_review_is_legitimate_harmonization, holdable).
narrative_ontology:cs_axiom_grounding('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', incremental_judicial_review_is_legitimate_harmonization, conventional).
narrative_ontology:cs_axiom('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', secondary, judicial_precedent_converges_without_uniform_code).
narrative_ontology:cs_axiom_status(judicial_precedent_converges_without_uniform_code, holdable).
narrative_ontology:cs_axiom_grounding('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', judicial_precedent_converges_without_uniform_code, instrumental).
narrative_ontology:cs_reference_frame('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', judicial_constitutional_floor).
narrative_ontology:cs_drift_state('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', contemporary_plural_marriage_regimes, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('5c3f40ef-15f2-4c60-a5ac-18f5501e3a86', '').
narrative_ontology:cs_kernel_id(marriage_authority__judicial_harmonization_reading, marriage_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority__judicial_harmonization_reading, supreme_court_judiciary).
narrative_ontology:constraint_beneficiary(marriage_authority__judicial_harmonization_reading, constitutional_rights_claimants).
narrative_ontology:constraint_victim(marriage_authority__judicial_harmonization_reading, personal_law_communities).
narrative_ontology:constraint_victim(marriage_authority__judicial_harmonization_reading, resource_constrained_litigants).
narrative_ontology:constraint_vindicates(marriage_authority__judicial_harmonization_reading, constitutional_supremacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hears constitutional challenges to personal law codes, selects which marriage questions reach the bench, and issues binding interpretations that set a minimum standard across communities. Its authority grows with each doctrinal expansion, while its legitimacy depends on compliance from political branches and acceptance by communities. It cannot exit the constitutional order it interprets.
narrative_ontology:constraint_stakeholder(marriage_authority__judicial_harmonization_reading, supreme_court_judiciary, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority__judicial_harmonization_reading, supreme_court_judiciary, beneficiary).

% Individuals and rights groups who bring marriage disputes to court seeking equality, dignity, or liberty against community or statutory norms. They receive remedies when the court rules in their favor, but carry litigation costs, delay, public exposure, and uneven enforcement. Access depends heavily on legal resources and organization.
narrative_ontology:constraint_stakeholder(marriage_authority__judicial_harmonization_reading, constitutional_rights_claimants, beneficiary,
    powerless, biographical, constrained, national).

% Religious communities and their institutions whose marriage norms are treated as legal codes subject to constitutional review. They lose final authority over their family law when courts intervene, experience the resulting uncertainty as external imposition, and include members who welcome rights expansion as well as leaders who resist it. Their exit from the state legal order is not practical.
narrative_ontology:constraint_stakeholder(marriage_authority__judicial_harmonization_reading, personal_law_communities, payer,
    organized, generational, constrained, national).

% Poorer individuals, often women, who enter lower courts with marriage disputes and cannot sustain repeated appeals to the Supreme Court. They are nominally protected by the constitutional floor but practically dependent on legal aid, local judges, and the willingness of the other party to comply. Their options narrow at each procedural stage.
narrative_ontology:constraint_stakeholder(marriage_authority__judicial_harmonization_reading, resource_constrained_litigants, payer,
    powerless, biographical, trapped, local).

% Holds formal authority to enact a uniform civil code or amend personal law statutes, but is not a participant in the case-by-case adjudication. It can later codify, reverse, or ignore judicial outcomes. Its absence from the process is what allows the court pathway to operate, and its potential intervention constrains it.
narrative_ontology:constraint_stakeholder(marriage_authority__judicial_harmonization_reading, national_legislature, excluded,
    institutional, generational, mobile, national).

% Observe the convergence pattern from outside the domestic dispute, comparing personal-law constitutionalism across jurisdictions and tracking whether judicial harmonization is stable or fragmentary. They have no direct material stake but shape how the arrangement is described and legitimated.
narrative_ontology:constraint_stakeholder(marriage_authority__judicial_harmonization_reading, comparative_legal_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority__judicial_harmonization_reading, supreme_court_judiciary).
narrative_ontology:fixing_cost_class(marriage_authority__judicial_harmonization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared constitutional minimum and a forum for resolving conflicts between plural personal-law regimes and fundamental rights, reducing uncertainty about which marriage norms remain enforceable.
% TRANSFER_FUNCTION: Moves ultimate interpretive authority over marriage norms from personal-law communities and the legislature to constitutional courts; moves litigation costs and uncertainty onto claimants and community members; distributes rights remedies selectively to those able to reach the court.
% ABSENT_VOICES: The legislature is absent from adjudication; community leadership and poor litigants often lack effective representation. They would object that the court is authoring family law without democratic mandate, that the floor is selective, or that it is imposed on minority communities while majority law remains unexamined.
% DISAPPEARANCE_RATIONALE: Marriage disputes would return to personal-law authorities, statutes, and legislative politics; constitutional claimants would lose a national forum; the convergence pathway would stop or move into uniform-civil-code debate. The institutions named would have to renegotiate authority.
% FOUNDING_PROBLEM: How to reconcile constitutional guarantees of equality and non-discrimination with plural personal-law regimes governing marriage when uniform civil code legislation is politically blocked.
% FOUNDING_PROBLEM_CORROBORATION: Constitutional-rights litigants, comparative family-law scholars, and some women's organizations outside the judiciary attest the problem and treat judicial review as a partial remedy. Personal-law community leaders dispute that courts are the proper authors and say the problem is imposed homogenization. The national legislature has not formally corroborated the judicial pathway by enacting a uniform code.
narrative_ontology:disappearance_verdict(marriage_authority__judicial_harmonization_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority__judicial_harmonization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority__judicial_harmonization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority__judicial_harmonization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority__judicial_harmonization_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority__judicial_harmonization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority__judicial_harmonization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority__judicial_harmonization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the same mechanism coordinates rights conflicts and transfers authority and cost. Metrics are authored independently of that claim: extractiveness is 0.62 because the floor is real but selective and costly; suppression is 0.48 because participation is voluntary in form but constrained by cost and binding precedent; theater_ratio is 0.34 because adjudication is substantive but often substitutes for legislative resolution; accessibility_collapse is 0.58 because alternative forums remain partly available; resistance is 0.64 because communities and political actors contest the court pathway. The temporal series runs on one shared grid and shows rising extraction and performative constitutionalism as the court pathway matures.
 *
 * PERSPECTIVAL GAP:
 *   From the Supreme Court seat the process is principled incrementalism; from personal-law communities it is unaccountable judicial authorship; from poor litigants it is a distant and costly promise; from the legislature it is an encroachment on codification authority. The engine computes these differences from power and exit options rather than from the prose.
 *
 * DIRECTIONALITY LOGIC:
 *   The judiciary is declared a beneficiary because it gains final interpretive authority; constitutional claimants are beneficiaries because they can obtain remedies. Personal-law communities and resource-constrained litigants are victims and payers because the arrangement overrides their norms or imposes costs on them. Exit asymmetry drives directionality: courts are constrained but central, communities are organized yet unable to exit the state legal order, poor litigants are trapped, and scholars are analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead. The risk of mandatrophy is treating judicial harmonization as neutral coordination after legislative abdication. The classification keeps the coordination function visible, since rights claimants need a forum, while recording the authority and cost transfer to courts and away from communities. If the court pathway were pure theater, theater_ratio would be high; at 0.34 it contains substantial real adjudication, but the case-by-case mechanism also performs constitutional seriousness while leaving structural pluralism intact.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement located between this judicial-harmonization reading of marriage_authority and its sibling readings?',
    'Compare this constraint with the communal_autonomy, secularist, gender-rights, and federalist-millet readings on the shared kernel, isolating whether they differ over who authors marriage norms, what the constitutional floor contains, or which institution administers it.',
    'If the difference is only institutional mechanism, this reading should be modeled as overlapping the gender-rights and secularist readings rather than foreclosing them; if it is a normative premise, the reading_relations and axiom set change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the judicial_harmonization_reading within the marriage_authority kernel.').

omega_variable(
    judicial_beneficiary_or_neutral_arbiter,
    'Does the Supreme Court capture authority from judicial harmonization, or does it coordinate constitutional rights without collecting a distinct benefit?',
    'Examine docket selection, doctrinal expansion, institutional authority, and whether outcomes track the court''s power or claimants'' rights; compare the supreme_court_judiciary seat with constitutional_rights_claimants.',
    'If the judiciary is a beneficiary, extraction and gain_flow are attributed toward it and the constraint is more tangled; if neutral, the coordination component is stronger and extraction lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(judicial_beneficiary_or_neutral_arbiter, empirical, 'Whether the judiciary is a capturing beneficiary or a neutral coordinator.').

omega_variable(
    convergence_without_legislation_stability,
    'Can case-by-case Supreme Court review produce stable convergence across personal law codes without formal uniform civil code legislation?',
    'Track precedent coherence, bench variation, legislative reversal, compliance by lower courts, and whether litigants can predict the constitutional floor.',
    'If convergence is unstable, the constraint is more extractive and closer to coercive imposition; if stable, the coordination function is stronger and the reading is closer to genuine harmonization.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(convergence_without_legislation_stability, empirical, 'Stability of the convergence-without-legislation pathway.').

omega_variable(
    constitutional_floor_content,
    'What substantive floor should constitutional review impose on marriage norms, and how much personal-law pluralism remains after it?',
    'Normative interpretation of equality, dignity, and liberty guarantees together with comparative constitutional practice; distinguish procedure from substantive outcomes.',
    'A thick floor forecloses more communal autonomy and raises extraction from communities; a thin floor leaves more pluralism and lowers measured suppression.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(constitutional_floor_content, preference, 'Normative thickness of the constitutional floor.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority__judicial_harmonization_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority__judicial_harmonization_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(marr_tr_t6, marriage_authority__judicial_harmonization_reading, theater_ratio, 6, 0.23).
narrative_ontology:measurement(marr_tr_t12, marriage_authority__judicial_harmonization_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(marr_tr_t18, marriage_authority__judicial_harmonization_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(marr_tr_t24, marriage_authority__judicial_harmonization_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(marr_tr_t30, marriage_authority__judicial_harmonization_reading, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority__judicial_harmonization_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(marr_be_t6, marriage_authority__judicial_harmonization_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(marr_be_t12, marriage_authority__judicial_harmonization_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(marr_be_t18, marriage_authority__judicial_harmonization_reading, base_extractiveness, 18, 0.58).
narrative_ontology:measurement(marr_be_t24, marriage_authority__judicial_harmonization_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(marr_be_t30, marriage_authority__judicial_harmonization_reading, base_extractiveness, 30, 0.62).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(marriage_authority__judicial_harmonization_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority__judicial_harmonization_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(marriage_authority__judicial_harmonization_reading, marriage_authority__communal_autonomy_reading).
narrative_ontology:affects_constraint(marriage_authority__judicial_harmonization_reading, marriage_authority__secularist_reading).
narrative_ontology:affects_constraint(marriage_authority__judicial_harmonization_reading, marriage_authority__gender_rights_reading).
narrative_ontology:affects_constraint(marriage_authority__judicial_harmonization_reading, marriage_authority__federalist_millet_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the marriage_authority kernel. This story is the judicial_harmonization_reading; sibling readings are separate constraints with different authority loci and different beneficiary structures. They are linked because each reading changes the legitimacy conditions and available institutional pathways of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
