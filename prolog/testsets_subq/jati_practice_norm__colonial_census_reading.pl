% ============================================================================
% CONSTRAINT STORY: jati_practice_norm__colonial_census_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jati_practice_norm__colonial_census_reading, []).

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
 *   constraint_id: jati_practice_norm__colonial_census_reading
 *   human_readable: Colonial Census Reification of Jati Categories
 *   domain: social_anthropology/political_economy
 *
 * SUMMARY:
 *   The decennial census of colonial India, and the schedules it produced,
 *   converted a patchwork of regionally specific, negotiable jati names and
 *   ranks into a printed table of mutually exclusive groups with fixed
 *   precedence. This constraint is the colonial_census_reading of the
 *   jati_practice_norm kernel: it holds that boundary-defining authority
 *   migrated from local assemblies and ritual specialists to the
 *   administrative apparatus, and that the enumerated category became the
 *   operative social group for legal, educational, and later constitutional
 *   purposes. The apparatus has a genuine coordination function (a shared
 *   nomenclature for courts, revenue, recruitment, and welfare) and an
 *   asymmetric extraction (boundary authority, rank-fixing stigma, community
 *   autonomy). Claimed type is tangled_rope; the authored metrics describe
 *   moderate extraction with active enforcement and are authored
 *   independently of the claim.
 *
 * KEY AGENTS:
 *   - colonial_census_administration: agenda setter and beneficiary (institutional/arbitrage) â built the table, collected legibility
 *   - postcolonial_administrative_state: agenda setter and beneficiary (institutional/constrained) â inherited the lists and converted them into distributive machinery
 *   - literate_upper_jati_elites: beneficiary (organized/mobile) â staffed the apparatus and used the ranking
 *   - low_ranked_jati_communities: primary targets (powerless/identity_locked) â rank fixed in law, stigma heritable
 *   - unclassified_communities: targets outside the table (powerless/trapped) â stigma without benefits
 *   - local_caste_assemblies: displaced authority (moderate/constrained) â lost boundary jurisdiction
 *   - women_bound_by_jati_endogamy: targets (powerless/constrained) â bear the boundary policing the table records
 *   - anti_caste_reform_movement: excluded voice (organized/constrained) â objected to ranking itself, heard as rank claims
 *   - social_anthropologists: analytical observers (analytical/analytical) â see the full structure without bearing or collecting
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jati_practice_norm__colonial_census_reading, 0.55).
domain_priors:suppression_score(jati_practice_norm__colonial_census_reading, 0.48).
domain_priors:theater_ratio(jati_practice_norm__colonial_census_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jati_practice_norm__colonial_census_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(jati_practice_norm__colonial_census_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(jati_practice_norm__colonial_census_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jati_practice_norm__colonial_census_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(jati_practice_norm__colonial_census_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jati_practice_norm__colonial_census_reading, tangled_rope).
narrative_ontology:human_readable(jati_practice_norm__colonial_census_reading, "Colonial Census Reification of Jati Categories").
narrative_ontology:topic_domain(jati_practice_norm__colonial_census_reading, "social_anthropology/political_economy").

domain_priors:requires_active_enforcement(jati_practice_norm__colonial_census_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jati_practice_norm__colonial_census_reading, '453d0e2c-31f5-4675-9cac-c000fc3a9b30').
narrative_ontology:cs_kernel_codification('453d0e2c-31f5-4675-9cac-c000fc3a9b30', formalized).
narrative_ontology:cs_authority_grounding('453d0e2c-31f5-4675-9cac-c000fc3a9b30', extraction).
narrative_ontology:cs_interpretation_layer_present('453d0e2c-31f5-4675-9cac-c000fc3a9b30').
narrative_ontology:cs_reading_relation('453d0e2c-31f5-4675-9cac-c000fc3a9b30', jati_practice_norm__orthodox_textual_reading, coexists_with).
narrative_ontology:cs_reading_relation('453d0e2c-31f5-4675-9cac-c000fc3a9b30', jati_practice_norm__localized_practice_reading, influences).
narrative_ontology:cs_axiom('453d0e2c-31f5-4675-9cac-c000fc3a9b30', foundational, administrative_enumeration_grounds_category_authority).
narrative_ontology:cs_axiom_status(administrative_enumeration_grounds_category_authority, holdable).
narrative_ontology:cs_axiom_grounding('453d0e2c-31f5-4675-9cac-c000fc3a9b30', administrative_enumeration_grounds_category_authority, conventional).
narrative_ontology:cs_axiom('453d0e2c-31f5-4675-9cac-c000fc3a9b30', foundational, enumerated_category_constitutes_operative_social_group).
narrative_ontology:cs_axiom_status(enumerated_category_constitutes_operative_social_group, holdable).
narrative_ontology:cs_axiom_grounding('453d0e2c-31f5-4675-9cac-c000fc3a9b30', enumerated_category_constitutes_operative_social_group, empirically_contingent).
narrative_ontology:cs_reference_frame('453d0e2c-31f5-4675-9cac-c000fc3a9b30', legible_administrative_schedule).
narrative_ontology:cs_drift_state('453d0e2c-31f5-4675-9cac-c000fc3a9b30', contemporary_postcolonial_critique, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('453d0e2c-31f5-4675-9cac-c000fc3a9b30', '').
narrative_ontology:cs_kernel_id(jati_practice_norm__colonial_census_reading, jati_practice_norm).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jati_practice_norm__colonial_census_reading, colonial_census_administration).
narrative_ontology:constraint_beneficiary(jati_practice_norm__colonial_census_reading, postcolonial_administrative_state).
narrative_ontology:constraint_beneficiary(jati_practice_norm__colonial_census_reading, literate_upper_jati_elites).
narrative_ontology:constraint_victim(jati_practice_norm__colonial_census_reading, low_ranked_jati_communities).
narrative_ontology:constraint_victim(jati_practice_norm__colonial_census_reading, unclassified_communities).
narrative_ontology:constraint_victim(jati_practice_norm__colonial_census_reading, local_caste_assemblies).
narrative_ontology:constraint_victim(jati_practice_norm__colonial_census_reading, women_bound_by_jati_endogamy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Compiled the decennial schedules, fixed jati names in print, assigned each group a precedence rank, and produced the ethnographic surveys that turned local reputations into an official table. Its own reports justify the exercise as necessary for revenue, recruitment, and the science of man. It collected the legibility it needed and the prestige of scientific authority along with it.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, colonial_census_administration, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(jati_practice_norm__colonial_census_reading, colonial_census_administration, beneficiary).

% Inherited the schedules and converted them into constitutional lists (Scheduled Castes, Scheduled Tribes, Other Backward Classes) that now allocate reserved seats, government posts, and welfare. It is bound by the categories it administers: revision requires legislation, courts, and commissions, and mobilization around the lists constrains any change. It obtains a legible, allocatable population in exchange for political entanglement in the categories.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, postcolonial_administrative_state, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(jati_practice_norm__colonial_census_reading, postcolonial_administrative_state, beneficiary).

% Staffed the census, the courts, and the professions; their textual familiarity made their own rank the obvious standard of precedence. They can use the schedule for administrative and educational advantage, and can contest rankings through petition, a move available mainly to those with documented status.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, literate_upper_jati_elites, beneficiary,
    organized, biographical, mobile, national).

% Their rank was written into the official table and traveled with them into schools, courts, and employment. They bear formalized stigma and, later, receive targeted benefits administered through the same labels, which ties access to the category. Exit would mean renouncing the identity through conversion or migration, both costly and incomplete while the category allocates rights.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, low_ranked_jati_communities, payer,
    powerless, generational, identity_locked, local).

% Groups that fit neither the varna scheme nor the later schedules: exterior and depressed classes, nomadic and denotified communities. They carry the stigma of being outside the table without receiving its benefits, and their main route to recognition is to petition for inclusion, which requires documentary capacity they lack.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, unclassified_communities, payer,
    powerless, generational, trapped, local).

% Councils that once adjudicated boundary disputes, marriage rules, and rank among neighbors. Their decisions are now overridden or ignored by courts and administrative lists, so their authority holds only where the state does not need to intervene. They can adapt by advocating a group's official status, but they cannot set the boundary themselves.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, local_caste_assemblies, payer,
    moderate, biographical, constrained, local).

% Their marriage mobility defines jati boundaries, so they bear the policing that maintains the categories: honor sanctions, restricted education, and the consequences of crossing the line. The official table records the group but not them, and they hold no seat in the classifications that govern their lives.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, women_bound_by_jati_endogamy, payer,
    powerless, biographical, constrained, local).

% Reformers and Dalit organizers argued that enumeration converted negotiable rank into a fixed ladder and that being counted was not being represented. They were outside the classificatory design; their interventions entered mainly as petitions against a group's rank or as demands for separate electorates, which the administration treated as one more claim to adjudicate.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, anti_caste_reform_movement, excluded,
    organized, generational, constrained, national).

% Historians and anthropologists analyzing the apparatus from outside it. They document the shift from fluid local jati to enumerated categories but neither bear nor collect the constraint's costs; their accounts feed the scholarly contest over whether the census reified or merely recorded.
narrative_ontology:constraint_stakeholder(jati_practice_norm__colonial_census_reading, social_anthropologists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jati_practice_norm__colonial_census_reading, postcolonial_administrative_state).
narrative_ontology:fixing_cost_class(jati_practice_norm__colonial_census_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, cross-local nomenclature that lets courts, revenue officials, recruiters, schools, and welfare administrators refer to the same social groups across regionally incommensurable terminologies, and later allocates constitutional benefits through a common list.
% TRANSFER_FUNCTION: Moves boundary-defining authority from local assemblies and ritual specialists to the administrative state, and moves reserved posts, educational seats, and welfare benefits toward listed groups, while concentrating fixed rank and stigma on groups placed low in the table or left outside it.
% ABSENT_VOICES: Local caste assemblies, women bound by marriage norms, and unclassified communities were not parties to the census's category design. Anti-caste movements petitioned but were structurally outside the classificatory conversation, and their objections were treated as rank claims rather than as objections to ranking itself.
% DISAPPEARANCE_RATIONALE: If the schedules and the enumeration apparatus vanished overnight, reservation quotas, targeted welfare, criminal-tribe designations, and the party systems organized around listed categories would lose their legal referent. Local boundary negotiation would reassert, but courts, commissions, and millions of claimants would have to rebuild categories from scratch.
% FOUNDING_PROBLEM: The colonial state needed mutually exclusive, enumerable social categories to levy revenue, adjudicate personal law, recruit soldiers and clerks, and describe a population whose local groupings were fluid, overlapping, and terminologically regional.
% FOUNDING_PROBLEM_CORROBORATION: Colonial census reports attest the governance-legibility motive from inside the administration. Historians and anthropologists outside the benefiting set attest that the categories were reified rather than described. Dalit and anti-caste scholarship attests a different problem (ending ranked stigma) that the apparatus never served, and postcolonial administrators attest a new distributive mandate layered onto the old lists.
narrative_ontology:disappearance_verdict(jati_practice_norm__colonial_census_reading, world_rearranges).
narrative_ontology:founding_problem_status(jati_practice_norm__colonial_census_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jati_practice_norm__colonial_census_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jati_practice_norm__colonial_census_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jati_practice_norm__colonial_census_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jati_practice_norm__colonial_census_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jati_practice_norm__colonial_census_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jati_practice_norm__colonial_census_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is moderate: the apparatus does not directly extract labor or revenue from the groups it classifies, but it captures boundary-defining authority and converts it into administrative and distributive capacity. Suppression (0.48) is moderate because the categories are enforced by law (reservation eligibility, criminal-tribe designations, personal law) rather than by physical force, and local alternatives were never fully eliminated. Theater (0.45) is substantial: the scientific ethnographic justification was contested even inside the colonial administration and is now largely performative, while the distributive machinery it supports is real. Accessibility collapse (0.52) and resistance (0.42) describe surviving alternatives (conversion, migration, non-recognition, legal challenge) and real opposition. The measurement series share one time grid (0, 25, 50, 75, 100, 125, 150) so every tracked metric is authored at every examined point; the suppression series is included because the story tracks enforcement-capacity change across colonial codification, decolonization, and reservation expansion.
 *
 * PERSPECTIVAL GAP:
 *   From the administrative seats the arrangement is coordination: a population made legible and a constitutional distribution made possible. From low-ranked and unclassified communities the same arrangement is extraction: a rank written down and made heritable in law, with benefits administered through the label that stigmatizes. From local assemblies it is displacement: a jurisdiction they once held is now exercised by clerks and courts. The engine computes these seats separately from the declared power, exit, and role data; this story does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (colonial census administration, postcolonial administrative state, literate upper jati elites) sit near the beneficiary end: they collect legibility, posts, and distributive authority and can reshape the categories. Victims (low-ranked jati communities, unclassified communities, local caste assemblies, women bound by jati endogamy) sit toward the target end: they bear rank-fixing and boundary-policing costs with little control over the table. Low-ranked communities are declared identity_locked because the category is ascriptive and allocates rights, so renunciation is costly and incomplete; unclassified communities are trapped because they lack the documentary capacity to petition for inclusion. Literate elites are mobile because literacy is exactly the capacity the apparatus rewards.
 *
 * MANDATROPHY ANALYSIS:
 *   The apparatus's founding mandate, governance legibility for a colonial state, is dead in its original form: the revenue and recruitment functions that motivated the early schedules are gone. The arrangement nevertheless persists and expanded, because the postcolonial state found a new mandate in constitutional distribution and because listed groups and political parties now depend on the lists. This is why the story is claimed as tangled_rope rather than piton: a piton requires that no party profits enough to maintain it, and here concentrated beneficiaries actively maintain the categories. The founding_problem_status is contested for that reason, and the mismatch between a dead original mandate and a world that would rearrange on disappearance is exactly the capture signal the R5 consumer reads.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the jati_practice_norm kernel''s authority located: in colonial administrative enumeration (this reading), continuous local renegotiation, or fixed scriptural varna?',
    'Committer-axis question: each reading is authored as its own constraint. Compare the sibling constraints'' classifications for jati_practice_norm; the disagreement is structural and is not averaged across readings.',
    'If the localized_practice_reading is adopted, the same apparatus classifies as an external overlay on a locally coordinated norm rather than as the constraint itself; if the orthodox_textual_reading is adopted, the census becomes an instrument of a pre-existing ritual order.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (colonial_census_reading) of kernel jati_practice_norm; siblings are orthodox_textual_reading and localized_practice_reading.').

omega_variable(
    reification_vs_description,
    'Did the census apparatus freeze previously fluid categories, or did it record an already-rigid hierarchy?',
    'Comparison of pre-colonial regional jati terminologies and local assembly records with the census schedules; study of groups whose rank shifted between censuses and of groups that petitioned for reclassification.',
    'If the categories were already rigid, extraction is lower and the orthodox_textual_reading gains support; if they were fluid and were frozen, this reading''s extraction claim is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reification_vs_description, empirical, 'Whether enumeration reified or merely described jati boundaries.').

omega_variable(
    beneficiary_capture,
    'Did the administrative state or literate jati elites capture the classificatory rents?',
    'Analysis of employment patterns in the census bureaucracy and of reservation benefits by subgroup within listed categories.',
    'If elites captured the rents, gain_flow shifts from the state to literate elites and the constraint reads closer to pure extraction; if the state is the primary capturer, the tangled reading stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_capture, empirical, 'Which seat actually receives the extraction.').

omega_variable(
    postcolonial_continuation,
    'Is the postcolonial reservation apparatus a continuation of the colonial constraint or a distinct successor constraint?',
    'Epsilon-invariance test: if the referent shifts from governance legibility to distributive justice, the arrangements have different beneficiaries and should be decomposed into linked constraints.',
    'If distinct, the later measurements belong to a successor and this story should end at decolonization, lowering its interval-end extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(postcolonial_continuation, conceptual, 'Whether the colonial and postcolonial apparatuses are one constraint or two.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jati_practice_norm__colonial_census_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jati_tr_t0, jati_practice_norm__colonial_census_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(jati_tr_t25, jati_practice_norm__colonial_census_reading, theater_ratio, 25, 0.28).
narrative_ontology:measurement(jati_tr_t50, jati_practice_norm__colonial_census_reading, theater_ratio, 50, 0.36).
narrative_ontology:measurement(jati_tr_t75, jati_practice_norm__colonial_census_reading, theater_ratio, 75, 0.33).
narrative_ontology:measurement(jati_tr_t100, jati_practice_norm__colonial_census_reading, theater_ratio, 100, 0.4).
narrative_ontology:measurement(jati_tr_t125, jati_practice_norm__colonial_census_reading, theater_ratio, 125, 0.45).
narrative_ontology:measurement(jati_tr_t150, jati_practice_norm__colonial_census_reading, theater_ratio, 150, 0.45).

% Extraction over time
narrative_ontology:measurement(jati_be_t0, jati_practice_norm__colonial_census_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(jati_be_t25, jati_practice_norm__colonial_census_reading, base_extractiveness, 25, 0.47).
narrative_ontology:measurement(jati_be_t50, jati_practice_norm__colonial_census_reading, base_extractiveness, 50, 0.54).
narrative_ontology:measurement(jati_be_t75, jati_practice_norm__colonial_census_reading, base_extractiveness, 75, 0.52).
narrative_ontology:measurement(jati_be_t100, jati_practice_norm__colonial_census_reading, base_extractiveness, 100, 0.56).
narrative_ontology:measurement(jati_be_t125, jati_practice_norm__colonial_census_reading, base_extractiveness, 125, 0.58).
narrative_ontology:measurement(jati_be_t150, jati_practice_norm__colonial_census_reading, base_extractiveness, 150, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(jati_su_t0, jati_practice_norm__colonial_census_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(jati_su_t25, jati_practice_norm__colonial_census_reading, suppression_requirement, 25, 0.4).
narrative_ontology:measurement(jati_su_t50, jati_practice_norm__colonial_census_reading, suppression_requirement, 50, 0.46).
narrative_ontology:measurement(jati_su_t75, jati_practice_norm__colonial_census_reading, suppression_requirement, 75, 0.42).
narrative_ontology:measurement(jati_su_t100, jati_practice_norm__colonial_census_reading, suppression_requirement, 100, 0.5).
narrative_ontology:measurement(jati_su_t125, jati_practice_norm__colonial_census_reading, suppression_requirement, 125, 0.53).
narrative_ontology:measurement(jati_su_t150, jati_practice_norm__colonial_census_reading, suppression_requirement, 150, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jati_practice_norm__colonial_census_reading, identity_coordination).
narrative_ontology:affects_constraint(jati_practice_norm__colonial_census_reading, jati_practice_norm__orthodox_textual_reading).
narrative_ontology:affects_constraint(jati_practice_norm__colonial_census_reading, jati_practice_norm__localized_practice_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of kernel jati_practice_norm. The colonial_census_reading treats authoritative category-definition as external enumeration; the localized_practice_reading treats it as continuous local renegotiation; the orthodox_textual_reading derives it from fixed scriptural varna. The readings share a referent (jati boundary maintenance in South Asia) but differ structurally in who holds boundary-defining authority, producing different epsilon values and different beneficiary and victim sets. They are authored as separate constraints and linked here rather than averaged into one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
