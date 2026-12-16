% ============================================================================
% CONSTRAINT STORY: jati_practice_norm__localized_practice_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jati_practice_norm__localized_practice_reading, []).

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
 *   constraint_id: jati_practice_norm__localized_practice_reading
 *   human_readable: Jati Boundary Norm as Locally Renegotiated Practice
 *   domain: social/religious/political_economy
 *
 * SUMMARY:
 *   Jati is a system of named, endogamous, hereditary social groups whose
 *   boundaries are, in this reading, maintained and revised by the people who
 *   live inside them rather than by any central authority. Each locality runs
 *   its own marriage circle: a set of households that exchange daughters,
 *   share ritual specialists, extend credit, and settle disputes through
 *   elders. Boundaries shift as groups claim higher status, split over
 *   marriage disputes, merge with neighbors of similar standing, or migrate.
 *   The result is empirical proliferation: thousands of named categories in
 *   any regional list, most of them intelligible only at district scale, many
 *   unrecognized by the state. The norm coordinates marriage, ritual service,
 *   craft training, insurance, and dispute settlement in the absence of
 *   centralized registry or police. It is also the vehicle for exclusion:
 *   households that marry outside the circle are fined, boycotted, or worse.
 *
 * KEY AGENTS:
 *   - jati_councils: local elders' assemblies adjudicating boundary disputes and sanctioning violators (organized/constrained) â administer the norm and collect deference
 *   - marriage_circle_families: households exchanging spouses and obligations within a local circle (moderate/constrained) â primary beneficiaries of alliance security and insurance
 *   - hereditary_service_specialists: priests, barbers, potters, washermen holding hereditary clienteles (moderate/constrained) â beneficiaries of the occupational monopoly
 *   - shunned_norm_violators: households sanctioned for out-marriage or for refusing fines (powerless/constrained) â bear the extraction
 *   - women_of_the_marriage_circle: the persons whose marriages constitute the boundary, excluded from the councils adjudicating it (powerless/identity_locked)
 *   - younger_urban_outmigrants: members who leave for anonymous urban labor markets (moderate/mobile) â excluded by exit rather than by argument
 *   - excluded_dalit_households: households outside the circle entirely (powerless/trapped) â the boundary's outer edge
 *   - civil_courts_and_registrar: the state legal apparatus (institutional/analytical) â observer and partial competitor
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jati_practice_norm__localized_practice_reading, 0.24).
domain_priors:suppression_score(jati_practice_norm__localized_practice_reading, 0.26).
domain_priors:theater_ratio(jati_practice_norm__localized_practice_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jati_practice_norm__localized_practice_reading, extractiveness, 0.24).
narrative_ontology:constraint_metric(jati_practice_norm__localized_practice_reading, suppression_requirement, 0.26).
narrative_ontology:constraint_metric(jati_practice_norm__localized_practice_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jati_practice_norm__localized_practice_reading, accessibility_collapse, 0.36).
narrative_ontology:constraint_metric(jati_practice_norm__localized_practice_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jati_practice_norm__localized_practice_reading, rope).
narrative_ontology:human_readable(jati_practice_norm__localized_practice_reading, "Jati Boundary Norm as Locally Renegotiated Practice").
narrative_ontology:topic_domain(jati_practice_norm__localized_practice_reading, "social/religious/political_economy").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jati_practice_norm__localized_practice_reading, 'f1a4dd9c-f95e-4e61-bad4-c4aea4078f90').
narrative_ontology:cs_kernel_codification('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', distributed).
narrative_ontology:cs_authority_grounding('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', practice).
narrative_ontology:cs_interpretation_layer_present('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90').
narrative_ontology:cs_reading_relation('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', jati_practice_norm__orthodox_textual_reading, coexists_with).
narrative_ontology:cs_reading_relation('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', jati_practice_norm__colonial_census_reading, influences).
narrative_ontology:cs_axiom('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', foundational, boundary_authority_resides_in_local_practice).
narrative_ontology:cs_axiom_status(boundary_authority_resides_in_local_practice, holdable).
narrative_ontology:cs_axiom_grounding('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', boundary_authority_resides_in_local_practice, empirically_contingent).
narrative_ontology:cs_axiom('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', secondary, category_proliferation_tracks_local_renegotiation).
narrative_ontology:cs_axiom_status(category_proliferation_tracks_local_renegotiation, holdable).
narrative_ontology:cs_axiom_grounding('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', category_proliferation_tracks_local_renegotiation, empirically_contingent).
narrative_ontology:cs_reference_frame('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', practice_constituted_marriage_circle).
narrative_ontology:cs_drift_state('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', post_liberalization_urban_india, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('f1a4dd9c-f95e-4e61-bad4-c4aea4078f90', '').
narrative_ontology:cs_kernel_id(jati_practice_norm__localized_practice_reading, jati_practice_norm).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jati_practice_norm__localized_practice_reading, jati_councils).
narrative_ontology:constraint_beneficiary(jati_practice_norm__localized_practice_reading, marriage_circle_families).
narrative_ontology:constraint_beneficiary(jati_practice_norm__localized_practice_reading, hereditary_service_specialists).
narrative_ontology:constraint_victim(jati_practice_norm__localized_practice_reading, shunned_norm_violators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Elders of a local marriage circle who hear boundary disputes, set fines, and decide whether a household remains inside the exchange network. Their authority is contingent rather than sovereign: households can ignore them, and households that migrate simply stop appearing before them. They collect deference and adjudication fees, not a share of production.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, jati_councils, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(jati_practice_norm__localized_practice_reading, jati_councils, beneficiary).

% Households that exchange spouses, gifts, labor, and ritual obligations within a circle they can name. The norm gives them a known marriage market, credit without collateral, and care in old age. Leaving means losing those, which is why compliance is mostly voluntary rather than coerced.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, marriage_circle_families, beneficiary,
    moderate, biographical, constrained, local).

% Priests, barbers, potters, and washermen who hold hereditary clienteles because each family in the circle needs their services at births, marriages, and deaths. Boundary maintenance protects their clientele. Urban service markets and machine production erode it, and their children often leave it.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, hereditary_service_specialists, beneficiary,
    moderate, biographical, constrained, local).

% Households fined, boycotted, or cut off for an out-marriage, a refused fine, or a dispute with elders. They lose access to the exchange network, which reaches their children's marriage prospects and their access to credit and labor exchange. The only appeal is through courts, which are far from most of them.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, shunned_norm_violators, payer,
    powerless, biographical, constrained, local).

% They are the persons whose marriages constitute the boundary and who carry much of its daily cost, including dowry pressure and restrictions on movement and work. They have no seat on the councils that decide their marriages and are usually represented by male kin.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, women_of_the_marriage_circle, excluded,
    powerless, biographical, identity_locked, local).

% Members who take wage work in cities and return for weddings and funerals. They keep obligations without accepting adjudication, rarely attend council hearings, and constitute the quiet exit that lowers the norm's real enforcement capacity.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, younger_urban_outmigrants, excluded,
    moderate, biographical, mobile, national).

% Households outside the marriage circle altogether, whose exclusion is the boundary's outer edge. They provide labor and receive little reciprocity, have no voice in council decisions, and would contest the arrangement if they were seated.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, excluded_dalit_households, excluded,
    powerless, biographical, trapped, local).

% The state's legal apparatus, which recognizes civil marriage, bans caste discrimination, and can punish enforcement of the norm. It reaches few disputes, but its existence gives the sanctioned household an appeal route and gives the council a reason to keep its enforcement informal.
narrative_ontology:constraint_stakeholder(jati_practice_norm__localized_practice_reading, civil_courts_and_registrar, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jati_practice_norm__localized_practice_reading, diffuse).
narrative_ontology:fixing_cost_class(jati_practice_norm__localized_practice_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Matches spouses across households with reliable knowledge of kin, reputation, and obligations; secures hereditary ritual service and craft training; provides credit, insurance, and dispute settlement at a scale where information is face-to-face and enforceable by reputation.
% TRANSFER_FUNCTION: Moves marriage rights, labor, dowry, ritual services, honor-status, and mutual insurance among households and lineages; transfers women between natal and conjugal households; transfers deference and adjudication authority to the elders who administer it.
% ABSENT_VOICES: Women, who are the persons the boundary is drawn around but who are not seated on the councils; Dalit households kept outside the marriage circle; inter-caste couples who flee or hide; younger migrants who leave rather than object. They are found in cities, courts, shelters, and quiet non-compliance.
% DISAPPEARANCE_RATIONALE: Marriage matching, credit, insurance, ritual service, and dispute settlement would all need replacement. In urban India they already have partial substitutes (matrimonial platforms, banks, courts), which is why the norm persists unevenly rather than uniformly.
% FOUNDING_PROBLEM: How to secure marriage alliances, reliable ritual and craft services, credit, insurance, and adjudication in small-scale agrarian societies without a centralized registry, police, or social security.
% FOUNDING_PROBLEM_CORROBORATION: Jati councils attest that the problem is live and that they are its solution. Outside the beneficiary set, ethnographers, Dalit and women's movement testimony, court records, and the behavior of urban migrants who use banks, courts, and matrimonial platforms attest that much of the function has been substituted and that what remains is often status maintenance. No council attests the obsolescence claim.
narrative_ontology:disappearance_verdict(jati_practice_norm__localized_practice_reading, world_rearranges).
narrative_ontology:founding_problem_status(jati_practice_norm__localized_practice_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jati_practice_norm__localized_practice_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jati_practice_norm__localized_practice_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jati_practice_norm__localized_practice_reading, 0.24, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jati_practice_norm__localized_practice_reading_tests).
:- end_tests(jati_practice_norm__localized_practice_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.24) and suppression lower still (0.26) because this constraint runs mostly on voluntary compliance, kin obligation, and reputation, and it has no central enforcement apparatus capable of raising the cost of deviation across a whole society. The sanction that exists is local, episodic, and negotiated: a council fine here, a withdrawn marriage prospect there. Category proliferation is the strongest structural evidence for the low-enforcement reading, since no apparatus could police thousands of named boundaries and each small circle polices its own. Theater rises across the interval (0.20 to 0.42) as honor rhetoric, status-upgrade claims, and council litigation expand while substantive adjudication loses ground to courts and to exit. Accessibility collapse is moderate (0.36): urban anonymity, civil marriage, conversion, and matrimonial platforms are real alternatives, but leaving costs a household its insurance, its ritual specialists, and its children's marriage prospects. Resistance is moderate (0.40): Dalit and women's movements, inter-caste couples, and statutory bans contest the norm, while most members comply rather than resist. Receipt surface: gain_flow is authored as diffuse because the coordination dividend accrues to the participating marriage circles as a body and the councils' deference is derivative of household compliance, so no single seat captures the extraction; fixing_cost is prohibitive relative to the benefit, since legal abolition was cheap to enact and changed little while the functions the norm performs still lack universal replacements.
 *
 * PERSPECTIVAL GAP:
 *   From the council's seat the norm is self-government: it settles disputes nobody else will settle and protects the circle's marriages. From the shunned household's seat the same structure is an enforced exclusion with no practical appeal. From the young outmigrant's seat it is an obligation that costs money at weddings and can be deferred indefinitely. The engine computes these divergent seat types from the structural data; this story's aggregate metrics do not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The councils, the marriage-circle families, and the hereditary specialists are declared beneficiaries: they collect alliance security, deference, and clientele. The councils' d sits near the beneficiary end but not at zero, because their authority depends on household compliance rather than on any coercive capacity. Households sanctioned for out-marriage or for refusing fines are declared victims: they pay fines, lose kin insurance, and lose marriage prospects, and their constrained exit puts them near the target end. Urban outmigrants are neither declared beneficiary nor victim, and their mobile exit should place them nearer the middle. Excluded Dalit households are outside the circle altogether: the boundary is drawn against them and they have no seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is only partly dead. Marriage matching, credit, insurance, ritual service, and dispute settlement are still performed by jati networks for most rural households, though banks, courts, and matrimonial platforms have substituted for parts of them in cities. That partial substitution is why the founding problem status is authored contested and why the story is not an inertial one: the function has not atrophied into pure performance. Nor is it a pure extraction structure: no concentrated capturer collects the extraction, and the theater ratio, rising but below 0.5, indicates drift rather than mask. The open question is whether the coordination the norm genuinely provides outweighs the exclusion it enforces; this story answers with a coordination claim that carries a real victim seat, and leaves the balance to the omega variables.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    bounded_group_or_marriage_network,
    'Is a jati best modeled as a bounded corporate group with a membership roster, or as an overlapping set of marriage circles that only sometimes coincide with a named category?',
    'Compare named category counts from administrative lists against the actual exchange networks observed in a region: if marriage circles cross and re-cross the named categories, the network model is correct.',
    'If bounded groups are the right model, the constraint is identity coordination with a definite membership boundary and the hierarchy account gains force; if marriage networks are right, the boundary is a negotiated gradient and the coordination account holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(bounded_group_or_marriage_network, conceptual, 'Kernel-framing omega: this is the localized_practice_reading of the jati_practice_norm kernel; a sibling census reading would answer ''bounded group'' where this reading answers ''network''.').

omega_variable(
    proliferation_as_weakness_or_adaptation,
    'Does the 3000+ named category count indicate weak enforcement, since nobody can police that many boundaries, or fine-grained adaptive enforcement, since each small circle polices itself well?',
    'Measure sanction rates and boundary disputes per capita at small-circle scale versus named-category scale; if sanctions concentrate in small circles, proliferation is adaptation rather than weakness.',
    'If proliferation is adaptation, local extractiveness is higher than the aggregate measure suggests and the extraction-side account gains; if it is weakness, the coordination account holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(proliferation_as_weakness_or_adaptation, empirical, 'Whether category proliferation is evidence of weak enforcement or of effective local enforcement.').

omega_variable(
    endogamy_coordination_or_extraction,
    'Is marriage-circle endogamy a coordination device that stabilizes alliances and insurance, or an extraction device that transfers women''s labor, sexuality, and dowry to elders and senior lineages?',
    'Track the distributional consequences of a matched set of marriages: who receives dowry, who controls the bride''s labor, who bears the cost of a refused match.',
    'If extraction dominates, the constraint''s true type is a hybrid or an extraction structure and its victim set is far larger than the shunned households; if coordination dominates, the coordination claim stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(endogamy_coordination_or_extraction, conceptual, 'Whether the endogamy component coordinates alliances or extracts from women and natal families.').

omega_variable(
    external_sanction_or_internalized_boundary,
    'Is compliance maintained by council sanctions, or by internalized identity in which people experience the boundary as who they are?',
    'Post-exit trajectory of households that leave the circle: if the sense of boundary and impurity persists after sanctions are withdrawn, the suppression is internalized and travels with the person.',
    'If internalized, effective suppression is higher than the structural measure suggests and the norm''s reproduction does not depend on the councils at all.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(external_sanction_or_internalized_boundary, empirical, 'Whether the norm''s suppression is structural (council enforcement) or internalized (identity).').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jati_practice_norm__localized_practice_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jati_tr_t0, jati_practice_norm__localized_practice_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(jati_tr_t15, jati_practice_norm__localized_practice_reading, theater_ratio, 15, 0.25).
narrative_ontology:measurement(jati_tr_t30, jati_practice_norm__localized_practice_reading, theater_ratio, 30, 0.31).
narrative_ontology:measurement(jati_tr_t45, jati_practice_norm__localized_practice_reading, theater_ratio, 45, 0.36).
narrative_ontology:measurement(jati_tr_t60, jati_practice_norm__localized_practice_reading, theater_ratio, 60, 0.4).
narrative_ontology:measurement(jati_tr_t75, jati_practice_norm__localized_practice_reading, theater_ratio, 75, 0.42).

% Extraction over time
narrative_ontology:measurement(jati_be_t0, jati_practice_norm__localized_practice_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(jati_be_t15, jati_practice_norm__localized_practice_reading, base_extractiveness, 15, 0.27).
narrative_ontology:measurement(jati_be_t30, jati_practice_norm__localized_practice_reading, base_extractiveness, 30, 0.23).
narrative_ontology:measurement(jati_be_t45, jati_practice_norm__localized_practice_reading, base_extractiveness, 45, 0.21).
narrative_ontology:measurement(jati_be_t60, jati_practice_norm__localized_practice_reading, base_extractiveness, 60, 0.22).
narrative_ontology:measurement(jati_be_t75, jati_practice_norm__localized_practice_reading, base_extractiveness, 75, 0.24).

% Suppression requirement over time
narrative_ontology:measurement(jati_su_t0, jati_practice_norm__localized_practice_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(jati_su_t15, jati_practice_norm__localized_practice_reading, suppression_requirement, 15, 0.3).
narrative_ontology:measurement(jati_su_t30, jati_practice_norm__localized_practice_reading, suppression_requirement, 30, 0.26).
narrative_ontology:measurement(jati_su_t45, jati_practice_norm__localized_practice_reading, suppression_requirement, 45, 0.24).
narrative_ontology:measurement(jati_su_t60, jati_practice_norm__localized_practice_reading, suppression_requirement, 60, 0.23).
narrative_ontology:measurement(jati_su_t75, jati_practice_norm__localized_practice_reading, suppression_requirement, 75, 0.26).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jati_practice_norm__localized_practice_reading, identity_coordination).
narrative_ontology:affects_constraint(jati_practice_norm__localized_practice_reading, jati_practice_norm__orthodox_textual_reading).
narrative_ontology:affects_constraint(jati_practice_norm__localized_practice_reading, jati_practice_norm__colonial_census_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the jati_practice_norm constraint family, linked to the orthodox textual and colonial census readings of the same kernel. The three readings share a referent, jati boundary maintenance, and differ on where boundary authority resides, which changes the beneficiary and victim sets each reading declares.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
