% ============================================================================
% CONSTRAINT STORY: equal_protection_clause__colorblind_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equal_protection_clause__colorblind_reading, []).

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
 *   constraint_id: equal_protection_clause__colorblind_reading
 *   human_readable: Colorblind Equal Protection Reading: Governmental Racial Classifications Categorically Invalid
 *   domain: constitutional_law/political_philosophy/education_policy
 *
 * SUMMARY:
 *   A constitutional reading under which the equal protection guarantee is an
 *   individual right against governmental use of ancestry: the state may not
 *   distribute burdens, benefits, or opportunities by racial classification,
 *   and the injury the clause addresses is borne by the particular person who
 *   is classified, not by the group whose aggregate position improves or
 *   worsens. On this reading the clause is a formal rule of general
 *   application, applied by courts to statutes, admissions programs,
 *   contracting preferences, and enforcement priorities alike, with no
 *   carve-out for benign, remedial, or diversity-serving purposes. The
 *   extractive structure is not the rule's evenhanded text but its
 *   foreclosure effect: the same categorical prohibition that makes the
 *   standard administrable also extinguishes the remedial instruments through
 *   which the descendants of subordination could claim resources, and it is
 *   enforced by an active judicial apparatus that must strike down programs
 *   one at a time. Îµ's referent is the standing arrangement the story is
 *   about, the operating equal-protection regime as this reading assesses it;
 *   the fully colorblind order the reading endorses is not the referent.
 *
 * KEY AGENTS:
 *   - constitutional_judiciary: agenda setter (institutional/arbitrage) â interprets and enforces, can revise its own precedent
 *   - individual_rights_claimants: primary beneficiary (moderate/constrained) â receives the relief the doctrine distributes
 *   - colorblind_legal_advocacy_organizations: beneficiary (organized/mobile) â litigates and converts wins into institutional capital
 *   - selective_admissions_universities: payer (organized/constrained) â loses discretion, bears compliance cost
 *   - underrepresented_applicant_communities: payer (powerless/constrained) â the contested remedy is extinguished
 *   - historical_subordination_descendants: payer (powerless/trapped) â the remedial claim becomes non-justiciable
 *   - civil_rights_enforcement_agencies: analytical observer (institutional/constrained) â enforcement strategy is redefined
 *   - diversity_reading_advocates: excluded (organized/constrained) â would defend race-conscious admissions, not heard as claimants
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_clause__colorblind_reading, 0.28).
domain_priors:suppression_score(equal_protection_clause__colorblind_reading, 0.42).
domain_priors:theater_ratio(equal_protection_clause__colorblind_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_clause__colorblind_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(equal_protection_clause__colorblind_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(equal_protection_clause__colorblind_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_clause__colorblind_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(equal_protection_clause__colorblind_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_clause__colorblind_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_clause__colorblind_reading, "Colorblind Equal Protection Reading: Governmental Racial Classifications Categorically Invalid").
narrative_ontology:topic_domain(equal_protection_clause__colorblind_reading, "constitutional_law/political_philosophy/education_policy").

domain_priors:requires_active_enforcement(equal_protection_clause__colorblind_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_clause__colorblind_reading, 'fe60871f-824a-4c1b-9ef7-f0838f9a284d').
narrative_ontology:cs_kernel_codification('fe60871f-824a-4c1b-9ef7-f0838f9a284d', fixed_text).
narrative_ontology:cs_authority_grounding('fe60871f-824a-4c1b-9ef7-f0838f9a284d', lineage).
narrative_ontology:cs_interpretation_layer_present('fe60871f-824a-4c1b-9ef7-f0838f9a284d').
narrative_ontology:cs_reading_relation('fe60871f-824a-4c1b-9ef7-f0838f9a284d', equal_protection_clause__remedial_reading, forecloses).
narrative_ontology:cs_reading_relation('fe60871f-824a-4c1b-9ef7-f0838f9a284d', equal_protection_clause__diversity_reading, influences).
narrative_ontology:cs_axiom('fe60871f-824a-4c1b-9ef7-f0838f9a284d', foundational, individual_is_the_unit_of_equal_protection_injury).
narrative_ontology:cs_axiom_status(individual_is_the_unit_of_equal_protection_injury, holdable).
narrative_ontology:cs_axiom_grounding('fe60871f-824a-4c1b-9ef7-f0838f9a284d', individual_is_the_unit_of_equal_protection_injury, deontological).
narrative_ontology:cs_axiom('fe60871f-824a-4c1b-9ef7-f0838f9a284d', secondary, group_conscious_remedy_reproduces_ancestry_caste).
narrative_ontology:cs_axiom_status(group_conscious_remedy_reproduces_ancestry_caste, holdable).
narrative_ontology:cs_axiom_grounding('fe60871f-824a-4c1b-9ef7-f0838f9a284d', group_conscious_remedy_reproduces_ancestry_caste, instrumental).
narrative_ontology:cs_reference_frame('fe60871f-824a-4c1b-9ef7-f0838f9a284d', formal_equality_individual_rights_baseline).
narrative_ontology:cs_drift_state('fe60871f-824a-4c1b-9ef7-f0838f9a284d', contemporary_post_grutter_jurisprudence, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('fe60871f-824a-4c1b-9ef7-f0838f9a284d', '').
narrative_ontology:cs_kernel_id(equal_protection_clause__colorblind_reading, equal_protection_clause).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_clause__colorblind_reading, individual_rights_claimants).
narrative_ontology:constraint_beneficiary(equal_protection_clause__colorblind_reading, colorblind_legal_advocacy_organizations).
narrative_ontology:constraint_victim(equal_protection_clause__colorblind_reading, selective_admissions_universities).
narrative_ontology:constraint_victim(equal_protection_clause__colorblind_reading, underrepresented_applicant_communities).
narrative_ontology:constraint_victim(equal_protection_clause__colorblind_reading, historical_subordination_descendants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the authority to say what the clause means and applies it case by case, invalidating statutes, admissions plans, and contracting preferences that sort by ancestry. Is not itself burdened by the rule in any practical sense and can revise its own interpretation, so its exit is doctrinal rather than practical. Its legitimacy is both the resource the rule depends on and the resource the rule returns to it.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, constitutional_judiciary, agenda_setter,
    institutional, generational, arbitrage, national).

% Any person alleging that a governmental classification treated them unequally: applicants denied seats, employees in set-aside programs, bidders excluded from preferences, voters in district lines. Has standing only as an individual, receives the relief the doctrine distributes, and bears the cost and delay of litigation. The only route out is through the same courts that administer the rule.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, individual_rights_claimants, beneficiary,
    moderate, biographical, constrained, national).

% Builds test cases, supplies counsel, and converts victories into donor networks, reputational standing, and policy influence. Can move between forums (federal courts, state ballot campaigns, legislatures) and is not itself governed by the classification rule. Collects the political returns of the doctrine even though the formal relief runs to the named claimants.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, colorblind_legal_advocacy_organizations, beneficiary,
    organized, generational, mobile, national).

% Operated admissions systems that sorted applicants by race and must now redesign selection criteria, defend any race-neutral proxy that produces similar enrollment effects, and absorb litigation costs. Bears the compliance burden and loses discretion over its own class composition. Can comply, litigate, or restructure criteria, but cannot leave the legal order that binds it.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, selective_admissions_universities, payer,
    organized, biographical, constrained, national).

% Applicants from groups the contested programs had preferred. The projected gains of those programs ran to them; under this rule they compete on the same terms as everyone else, which formally protects them as individuals while removing the instrument that had been directed at their group's position. No legal exit from the rule: the ballot and the political process are the only route, and their claim is not cognizable as a group claim.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, underrepresented_applicant_communities, payer,
    powerless, biographical, constrained, national).

% Carry the transmitted disadvantage the clause was ratified against, but the rule makes that a non-justiciable background rather than a claim. Their position is one of no legal exit: there is no classification to challenge and no remedy to invoke. The disadvantage moves across generations while the legal instrument that once addressed it does not.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, historical_subordination_descendants, payer,
    powerless, generational, trapped, national).

% Enforces civil rights statutes and monitors compliance. Must now police race-neutral criteria for discriminatory effects while being barred from the race-conscious remedies it once used, so its enforcement priorities and internal doctrine shift under the rule. Neither collects nor pays directly, but its institutional mission is redefined by what the rule permits it to do.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, civil_rights_enforcement_agencies, observer,
    institutional, biographical, constrained, national).

% University counsel, civil rights organizations, and dissenting jurists who would defend race-conscious admissions as serving a compelling educational interest. Present as advocates but excluded as claimants: their group-based justification is not a cognizable interest in the frame, so they can speak only in the space the rule leaves them. Their exit is confined to the political process and to designing race-neutral alternatives.
narrative_ontology:constraint_stakeholder(equal_protection_clause__colorblind_reading, diversity_reading_advocates, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_clause__colorblind_reading, individual_rights_claimants).
narrative_ontology:fixing_cost_class(equal_protection_clause__colorblind_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single ex ante rule of general application: the state does not sort citizens by ancestry. It solves the specification problem (which groups, what fraction, measured how) and the adjudication problem (a court can decide a classification case by inspecting the classification rather than by comparing group outcomes).
% TRANSFER_FUNCTION: Moves scarce positional goods (university seats, employment opportunities, government contracts), institutional discretion, and legal legitimacy: from classified groups and the institutions that serve them, toward unclassified individuals, the litigants who bring classification claims, and the judicial apparatus that enforces the rule.
% ABSENT_VOICES: Those who would defend race-conscious admissions on remedial or diversity grounds are present as speakers but absent as parties: they have standing only as individuals and their group-based claim is not cognizable in the frame. The excluded seat is diversity_reading_advocates, with the remedial constituency behind them; they speak in dissents and legislative proceedings rather than as claimants.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, admissions offices would reintroduce race-conscious selection within a cycle, dozens of statutes and consent decrees would be revived, contracting preferences would return, and the litigation apparatus built around classification challenges would lose its constitutional premise. The arrangements that depend on it are extensive and organized.
% FOUNDING_PROBLEM: Reconstruction-era: securing that state law treat the newly emancipated and their descendants as equal members of the polity, after a legal order that had assigned legal status by ancestry.
% FOUNDING_PROBLEM_CORROBORATION: The reading's own beneficiaries attest that the founding problem was ancestry-based classification as such. Outside that set the corroboration runs the other way: the same Reconstruction Congress that ratified the clause enacted ancestry-conscious legislation (Freedmen's Bureau, enforcement of the 1866 Civil Rights Act), which the remedial reading's supporters cite as evidence the founding problem was group subordination rather than classification, and historians of the period corroborate that the enactors practiced ancestry-conscious governance. The colorblind reading's outside corroborators are textualist and philosophical commentators arguing from the clause's language rather than from the enactors' practice; no contemporaneous actor attests the categorical reading.
narrative_ontology:disappearance_verdict(equal_protection_clause__colorblind_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_clause__colorblind_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_clause__colorblind_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_clause__colorblind_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_clause__colorblind_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_clause__colorblind_reading_tests).
:- end_tests(equal_protection_clause__colorblind_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The rule's text is evenhanded, so extractiveness is moderate rather than severe (0.28): the cost falls not on everyone but on the seats whose remedial instruments are extinguished. Suppression is higher than extractiveness (0.42) because persistence depends on active adjudication â programs must be struck down, consent decrees dissolved, and race-neutral proxies policed for whether they reproduce the forbidden result. Theater is low (0.22) because the doctrine really is applied formally; the performative element is the 'strict scrutiny' framing, which announces a case-by-case inquiry while the categorical premise pre-decides the outcome. Accessibility collapse (0.58) reflects that within the constitutional order there is no legal exit from the judiciary's interpretation, though political and legislative alternatives remain open. Resistance (0.62) is the sustained dissent from universities, civil rights organizations, and sitting jurists. The measurement series runs on one shared grid (0, 5, 10, 15, 20, 25, 30) and shows monotone intensification: enforcement capacity and extractive effect both rise as the categorical rule is applied to more domains.
 *
 * PERSPECTIVAL GAP:
 *   From the judiciary's seat and the claimant's seat the rule is near-zero extraction: it is a formal standard applied to a classification, and the claimant receives relief. From the university's seat it is lost discretion plus litigation exposure. From the underrepresented applicant's and the descendant's seats the same rule is a foreclosure: the instrument directed at their position is removed while the background disadvantage remains. The engine computes these per-seat differences from the declared structures; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: individual claimants, because the doctrine routes all relief to individuals, and the advocacy organizations that convert wins into institutional capital. Victims: selective admissions universities (compliance cost, lost discretion), underrepresented applicant communities (the contested remedy is extinguished), and descendants of subordination (their claim becomes non-justiciable). The judiciary is the agenda setter with arbitrage exit; civil rights agencies are analytical observers; diversity advocates are excluded from the claimant frame. Because the payer seats are constrained or trapped rather than mobile, the derivation should place them near the target end, while claimants sit near the beneficiary end even though the rule formally binds them too.
 *
 * MANDATROPHY ANALYSIS:
 *   The clause's founding mandate is anti-caste equality; the colorblind reading holds that mandate live by identifying it with non-classification, while the remedial reading holds that the mandate has been repurposed into preservation of the existing distribution. The classification keeps these apart by measuring what actually flows. If the rule were pure coordination, the payer seats would be net beneficiaries of the standard and resistance would be low; if it were pure extraction, there would be no genuine administrability gain and the categorical premise would be merely instrumental. The authored structure is neither: the administrability gain is real (a court can decide by inspecting a classification) and the foreclosure is real and concentrated. Mandatrophy is the live question rather than the answer, which is why founding_problem_status is contested: the parties dispute whether the problem the clause was built for still exists in the form this reading describes.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    coordination_foreclosure_separability,
    'Is the administrability gain of a categorical rule separable from its foreclosure of remedial instruments, or does the same feature produce both?',
    'Compare jurisdictions that adopted individualized, effect-based review (which preserves administrability while admitting race-conscious remedies) against those that adopted categorical prohibitions; measure case outcomes and remedial program survival.',
    'If separable, the foreclosure is a distributional choice riding on a genuine coordination function; if inseparable, part of the cost borne by the payer seats is the price of an administrable standard rather than extraction through it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_foreclosure_separability, conceptual, 'Whether the rule''s administrability and its remedial foreclosure are one structure or two.').

omega_variable(
    founding_commitment_group_or_individual,
    'Did the enactors ground equal protection in group protection or in individual non-classification?',
    'Archival analysis of the 39th Congress''s debates and of the ancestry-conscious legislation it enacted simultaneously (Freedmen''s Bureau, enforcement of the 1866 Civil Rights Act); comparison of the clause''s text against its contemporaneous applications.',
    'If group protection, this reading''s genealogy is a later construction and the remedial reading''s is corroborated; if individual non-classification, the reverse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_commitment_group_or_individual, empirical, 'Genealogy of the clause''s founding commitment.').

omega_variable(
    reading_location_disagreement,
    'Where do the kernel''s readings structurally diverge: on the unit of injury, on the baseline (neutrality versus substantive equality), or on the remedial obligation?',
    'Compare the three readings'' beneficiary and victim sets and their Îµ values: this reading''s payers are classified individuals and the institutions serving classified groups; the remedial reading''s are subordinated groups; the diversity reading''s beneficiaries are all students. Divergence in the unit of injury would propagate to baseline and remedy.',
    'If the divergence is confined to remedy, the readings are competing applications of one rule; if it is in the unit of injury, they are distinct constraints with different Îµ and the corpus should treat them as a family rather than as variants.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_location_disagreement, conceptual, 'Where the three readings of the equal protection kernel structurally differ.').

omega_variable(
    neutrality_distributive_function,
    'Does the categorical rule operate as a neutral principle or as an instrument that preserves the existing distribution of positional goods?',
    'Measure the change in enrollment and contracting outcomes after enforcement against the counterfactual of effect-based review; test whether the rule is applied with equal vigor to classifications that disadvantage minority groups and to those that advantage them.',
    'If it preserves the existing distribution, the measured extraction concentrates on the payer seats and the claimed coordination is partly cover; if not, the extraction is closer to the cost of a genuine neutral standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(neutrality_distributive_function, empirical, 'Neutral principle versus distribution-preserving instrument.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_clause__colorblind_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_clause__colorblind_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(equa_tr_t5, equal_protection_clause__colorblind_reading, theater_ratio, 5, 0.12).
narrative_ontology:measurement(equa_tr_t10, equal_protection_clause__colorblind_reading, theater_ratio, 10, 0.14).
narrative_ontology:measurement(equa_tr_t15, equal_protection_clause__colorblind_reading, theater_ratio, 15, 0.17).
narrative_ontology:measurement(equa_tr_t20, equal_protection_clause__colorblind_reading, theater_ratio, 20, 0.19).
narrative_ontology:measurement(equa_tr_t25, equal_protection_clause__colorblind_reading, theater_ratio, 25, 0.21).
narrative_ontology:measurement(equa_tr_t30, equal_protection_clause__colorblind_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_clause__colorblind_reading, base_extractiveness, 0, 0.14).
narrative_ontology:measurement(equa_be_t5, equal_protection_clause__colorblind_reading, base_extractiveness, 5, 0.17).
narrative_ontology:measurement(equa_be_t10, equal_protection_clause__colorblind_reading, base_extractiveness, 10, 0.19).
narrative_ontology:measurement(equa_be_t15, equal_protection_clause__colorblind_reading, base_extractiveness, 15, 0.22).
narrative_ontology:measurement(equa_be_t20, equal_protection_clause__colorblind_reading, base_extractiveness, 20, 0.24).
narrative_ontology:measurement(equa_be_t25, equal_protection_clause__colorblind_reading, base_extractiveness, 25, 0.26).
narrative_ontology:measurement(equa_be_t30, equal_protection_clause__colorblind_reading, base_extractiveness, 30, 0.28).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equal_protection_clause__colorblind_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(equa_su_t5, equal_protection_clause__colorblind_reading, suppression_requirement, 5, 0.25).
narrative_ontology:measurement(equa_su_t10, equal_protection_clause__colorblind_reading, suppression_requirement, 10, 0.28).
narrative_ontology:measurement(equa_su_t15, equal_protection_clause__colorblind_reading, suppression_requirement, 15, 0.32).
narrative_ontology:measurement(equa_su_t20, equal_protection_clause__colorblind_reading, suppression_requirement, 20, 0.36).
narrative_ontology:measurement(equa_su_t25, equal_protection_clause__colorblind_reading, suppression_requirement, 25, 0.4).
narrative_ontology:measurement(equa_su_t30, equal_protection_clause__colorblind_reading, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_clause__colorblind_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(equal_protection_clause__colorblind_reading, remedial_reading).
narrative_ontology:affects_constraint(equal_protection_clause__colorblind_reading, diversity_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of three readings of the equal_protection_clause kernel. Each is authored as a separate Îµ-invariant constraint and the family links via affects_constraints; they are not one constraint with a measurement parameter, since their Îµ values, beneficiary sets, and victim sets differ structurally.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
