% ============================================================================
% CONSTRAINT STORY: jewish_sovereignty_palestine__liberal_nationalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-30
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_sovereignty_palestine__liberal_nationalist_reading, []).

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
 *   constraint_id: jewish_sovereignty_palestine__liberal_nationalist_reading
 *   human_readable: Jewish National Self-Determination as Statehood in the Ancestral Homeland (Liberal Nationalist Reading)
 *   domain: political/nationalism
 *
 * SUMMARY:
 *   This is the liberal nationalist reading of the Jewish self-determination
 *   claim: the Jewish people are a nation like any other, and statehood in
 *   the ancestral homeland is a legitimate exercise of the collective right
 *   to self-determination. The reading is distinctive in treating Palestinian
 *   national self-determination as an equally valid claim, which commits it
 *   to partition, a binational framework, or a confederation rather than
 *   exclusive sovereignty. The arrangement it describes is the standing one:
 *   a Jewish-majority state with sovereign control over the homeland,
 *   exercising self-government for one nation while governing another
 *   population that does not consent. The reading therefore sits inside the
 *   structure it seeks to bound: it can justify the state, but it cannot make
 *   the extraction disappear by justifying it.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_sovereignty_palestine__liberal_nationalist_reading, 0.44).
domain_priors:suppression_score(jewish_sovereignty_palestine__liberal_nationalist_reading, 0.64).
domain_priors:theater_ratio(jewish_sovereignty_palestine__liberal_nationalist_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__liberal_nationalist_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__liberal_nationalist_reading, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__liberal_nationalist_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__liberal_nationalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__liberal_nationalist_reading, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_sovereignty_palestine__liberal_nationalist_reading, tangled_rope).
narrative_ontology:human_readable(jewish_sovereignty_palestine__liberal_nationalist_reading, "Jewish National Self-Determination as Statehood in the Ancestral Homeland (Liberal Nationalist Reading)").
narrative_ontology:topic_domain(jewish_sovereignty_palestine__liberal_nationalist_reading, "political/nationalism").

domain_priors:requires_active_enforcement(jewish_sovereignty_palestine__liberal_nationalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_sovereignty_palestine__liberal_nationalist_reading, '0e216204-54db-4c51-83b9-04b92113dcc3').
narrative_ontology:cs_kernel_codification('0e216204-54db-4c51-83b9-04b92113dcc3', formalized).
narrative_ontology:cs_authority_grounding('0e216204-54db-4c51-83b9-04b92113dcc3', distributed).
narrative_ontology:cs_reading_relation('0e216204-54db-4c51-83b9-04b92113dcc3', jewish_sovereignty_palestine__settler_colonial_reading, coexists_with).
narrative_ontology:cs_reading_relation('0e216204-54db-4c51-83b9-04b92113dcc3', jewish_sovereignty_palestine__religious_zionist_reading, influences).
narrative_ontology:cs_reading_relation('0e216204-54db-4c51-83b9-04b92113dcc3', jewish_sovereignty_palestine__cultural_zionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('0e216204-54db-4c51-83b9-04b92113dcc3', jewish_sovereignty_palestine__post_zionist_reading, influences).
narrative_ontology:cs_axiom('0e216204-54db-4c51-83b9-04b92113dcc3', foundational, jewish_self_determination_as_universal_national_right).
narrative_ontology:cs_axiom_status(jewish_self_determination_as_universal_national_right, holdable).
narrative_ontology:cs_axiom_grounding('0e216204-54db-4c51-83b9-04b92113dcc3', jewish_self_determination_as_universal_national_right, deontological).
narrative_ontology:cs_axiom('0e216204-54db-4c51-83b9-04b92113dcc3', foundational, palestinian_coequal_self_determination_requiring_compromise).
narrative_ontology:cs_axiom_status(palestinian_coequal_self_determination_requiring_compromise, holdable).
narrative_ontology:cs_axiom_grounding('0e216204-54db-4c51-83b9-04b92113dcc3', palestinian_coequal_self_determination_requiring_compromise, deontological).
narrative_ontology:cs_axiom('0e216204-54db-4c51-83b9-04b92113dcc3', secondary, statehood_as_legitimate_instrument_of_self_determination).
narrative_ontology:cs_axiom_status(statehood_as_legitimate_instrument_of_self_determination, holdable).
narrative_ontology:cs_axiom_grounding('0e216204-54db-4c51-83b9-04b92113dcc3', statehood_as_legitimate_instrument_of_self_determination, conventional).
narrative_ontology:cs_reference_frame('0e216204-54db-4c51-83b9-04b92113dcc3', rights_based_national_self_determination).
narrative_ontology:cs_drift_state('0e216204-54db-4c51-83b9-04b92113dcc3', post_1967_occupation_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0e216204-54db-4c51-83b9-04b92113dcc3', '').
narrative_ontology:cs_kernel_id(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_sovereignty_palestine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_collective_nation).
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__liberal_nationalist_reading, state_of_israel_institutions).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_national_movement).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_civilians_under_occupation).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_citizens_of_israel).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_refugees).
narrative_ontology:constraint_vindicates(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_collective_self_determination).
narrative_ontology:constraint_vindicates(jewish_sovereignty_palestine__liberal_nationalist_reading, universal_national_self_determination_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The Jewish people as the rights-bearing collective on whose behalf the self-determination claim is made. The arrangement delivers national institutions, a state that absorbs immigrants, a demographic majority in the territory, and a cultural and political center. Individual members can emigrate, but the collective claim is constitutive of the community's political identity, so exit is available to persons and not to the project.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_collective_nation, beneficiary,
    organized, generational, constrained, global).

% Administers the arrangement: controls borders and immigration, allocates land, operates the military administration of the occupied territories, maintains a Jewish majority through law and policy, and negotiates or refuses terms with Palestinian representatives. It cannot exit the arrangement it embodies, and reform would cost its constituencies enormously.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__liberal_nationalist_reading, state_of_israel_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Claims an equal right of self-determination and has built national institutions (PLO, Palestinian Authority, factions) but lacks sovereign control of territory or borders. It bears statelessness and negotiates from a position defined by the other party; its options are negotiation, resistance, or international legal action, each with heavy costs.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_national_movement, payer,
    organized, generational, constrained, national).

% Live under military administration, movement restrictions, checkpoints, permit regimes, and the Gaza blockade. They bear the day-to-day coercion of the arrangement with almost no formal channel to alter it; exit is largely closed by the controlling power, and whatever mobility exists is precarious.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_civilians_under_occupation, payer,
    powerless, biographical, trapped, regional).

% Hold citizenship and voting rights inside the state but are treated as a national minority rather than a partner in self-determination. They bear land and budget discrimination, the constitutional priority given to Jewish nationality, and security-crisis suspicion. They can vote, litigate, or move abroad, but community and property ties make exit costly.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_citizens_of_israel, payer,
    moderate, biographical, constrained, national).

% Descendants of the displaced population, dispersed across camps and states, without a recognized return option. They bear the inheritance of dispossession and are structurally absent from the negotiations that decide the terms of self-determination; their claim is repeatedly deferred to a final-status item that never arrives.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_refugees, payer,
    powerless, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(jewish_sovereignty_palestine__liberal_nationalist_reading, palestinian_refugees, excluded).

% The UN system, treaty bodies, and the International Court of Justice assess the competing self-determination claims and the legality of occupation and settlement. They issue resolutions and advisory opinions without controlling enforcement; their authority is interpretive and normative, and both parties cite them selectively.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__liberal_nationalist_reading, international_legal_institutions, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_collective_nation).
narrative_ontology:fixing_cost_class(jewish_sovereignty_palestine__liberal_nationalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes a national collective's self-government: a shared legal order, language, immigration absorption, defense, and a refuge for persecuted Jews. In the liberal reading it must also coordinate mutual recognition between two national movements that claim the same territory.
% TRANSFER_FUNCTION: Moves sovereignty, land, water, and security control from the Palestinian population to the Jewish collective and its state institutions; in the reading's compromise version it would also move mutual recognition and a bounded share of sovereignty to a Palestinian state.
% ABSENT_VOICES: Palestinian refugees are the largest absent voice: they would claim return and restitution but are excluded from the negotiating table by the state's refusal and by the structure of final-status talks. Also absent are diaspora Jewish dissenters who contest the equation of Jewish self-determination with statehood, and Palestinians in Gaza, who have no representation in the negotiations.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, the state's institutions, borders, immigration regime, and military administration would dissolve. Jewish self-determination would have to re-form in other institutions (a binational state, a cultural center, diaspora life), and Palestinian national institutions would gain sovereignty and demographic weight. The regional security order would reorganize around a very different distribution of power.
% FOUNDING_PROBLEM: Jewish statelessness and vulnerability to persecution: after emancipation and assimilation failed to protect European Jews, a national home with a right of refuge and self-government was to solve the problem of a people without a state.
% FOUNDING_PROBLEM_CORROBORATION: The state and mainstream Zionist historians attest the refuge problem as live, citing antisemitism data compiled by independent monitoring bodies outside the beneficiary set. Palestinian historians and post-Zionist historians attest a different genealogy: the founding problem was solved for Jews by producing a new stateless population, and the arrangement now persists on that displacement. International legal bodies document both the Jewish claim to a national home and the Palestinian claim to self-determination without resolving the status question.
narrative_ontology:disappearance_verdict(jewish_sovereignty_palestine__liberal_nationalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_sovereignty_palestine__liberal_nationalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_sovereignty_palestine__liberal_nationalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_sovereignty_palestine__liberal_nationalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_sovereignty_palestine__liberal_nationalist_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_sovereignty_palestine__liberal_nationalist_reading_tests).
:- end_tests(jewish_sovereignty_palestine__liberal_nationalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the arrangement's operation, not the reading's normative hope. Extractiveness is 0.44: the state delivers genuine coordination to the Jewish collective (self-government, refuge, language, security) while imposing displacement, occupation, and unequal citizenship on Palestinians. A moderate score reflects both the real coordination and the fact that the extraction is bounded by legal and democratic constraints rather than being total. Suppression is 0.64 because the arrangement is held by military administration, movement restrictions, and demographic policy that would not survive without coercion. Theater is 0.38 and rising: democratic and legal forms are real, but the nation-state law, settlement expansion, and military courts show a growing gap between the state's liberal self-presentation and its practice. Accessibility collapse is 0.45: alternatives such as partition or a binational state remain conceivable and are supported by parts of the international community. Resistance is 0.66, from the Palestinian population and from international civil society. The claimed type is tangled_rope because coordination and extraction are both real and enforcement is required to hold them together. The measurement series share one time grid (1948, 1967, 1993, 2005, 2015, 2026) so each metric is authored at every examined point. The fixing cost is judged prohibitive under current power distributions: removing the arrangement or partitioning it has repeatedly exceeded the political capacity of the actors who could do it, even when the normative case is granted.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary seats experience the arrangement as self-determination and refuge; the payer seats experience the same arrangement as occupation, dispossession, and unequal citizenship; the state experiences it as security and administration; the international observer experiences it as a legal dispute. These are not disagreements about facts alone: the same border is a guarantee from one side and a cage from the other. The engine computes each seat's classification from the structural data, and the divergence is the finding.
 *
 * DIRECTIONALITY LOGIC:
 *   The Jewish collective and the state institutions are the declared beneficiaries; their d sits near the beneficiary end because the arrangement subsidizes them with sovereignty, land, and demographic majority. The four Palestinian seats are declared victims and sit near the target end: the refugees and the civilians under occupation most sharply (trapped exit), the citizens and the national movement less sharply (constrained exit, some legal channels). The international legal institutions are an analytical observer, external to both sides. No overrides are needed: the beneficiary and victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested. If Jewish refuge and statelessness are still live problems, the arrangement retains a coordination core; if they are solved, the arrangement persists on inertia and the extraction becomes the main function. The reading's own commitment to Palestinian self-determination makes this question sharper: it cannot claim that the state is a temporary scaffold without a sunset, and it cannot claim that the state is pure coordination while the payer seats remain under military administration. The per-seat computation prevents the reading's normative language from being taken as the classification: the claim is tangled_rope, but the payer seats may compute closer to a snare while the beneficiary seats compute closer to a rope. That divergence is the measurement, not an error.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading (liberal_nationalist_reading) of the jewish_sovereignty_palestine kernel; where do the sibling readings differ structurally, and what would each change?',
    'Compile each reading as a separate constraint and compare extractiveness, beneficiary and victim declarations, exit options, and claimed type across the family.',
    'The religious_zionist reading would ground the claim theologically and widen the suppression of Palestinian claims; the cultural_zionist reading would remove the sovereignty requirement; the settler_colonial reading would invert the beneficiary and victim structure; the post_zionist reading would relocate legitimacy to civic equality. This reading''s moderate extractiveness is only interpretable against that spread.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of this reading among the kernel''s sibling readings.').

omega_variable(
    partition_versus_binational_framework,
    'Does recognizing Palestinians as co-equal self-determination claimants require partition into two states, a binational federal state, or a confederation?',
    'Negotiation and constitutional design, informed by comparative cases of shared-homeland national conflict (Bosnia, Cyprus, Northern Ireland, South Africa).',
    'Determines whether the extraction is bounded by a sovereign border (moderate extractiveness) or continues inside one state as structural domination (higher extractiveness).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(partition_versus_binational_framework, preference, 'Framework choice for resolving the two self-determination claims.').

omega_variable(
    moderate_extraction_calibration,
    'Is the 0.44 extractiveness estimate genuinely moderate because the arrangement is bounded by rights commitments, or does it understate a normalized occupation?',
    'Independent measurement of land, water, movement, and detention burdens on the Palestinian population, set against the coordination benefits delivered to the Jewish collective.',
    'If the estimate understates, the reading''s claim that the extraction is remediable through compromise is weaker and the divergence between beneficiary and payer seats is larger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(moderate_extraction_calibration, empirical, 'Calibration of the moderate extraction claim.').

omega_variable(
    founding_problem_obsolescence,
    'Is the founding problem (Jewish refuge and statelessness) still live, or has the arrangement outlived its mandate while persisting on institutional inertia?',
    'Independent assessment of antisemitism trends and alternative refuge arrangements, plus the R5 mismatch check between founding_problem_status and disappearance_verdict.',
    'If dead, the arrangement shifts toward a piton or snare reading; if live, the coordination component is vindicated and the tangled_rope claim is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_problem_obsolescence, empirical, 'Whether the founding problem remains live.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_sovereignty_palestine__liberal_nationalist_reading, 1948, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t1948, jewish_sovereignty_palestine__liberal_nationalist_reading, theater_ratio, 1948, 0.15).
narrative_ontology:measurement(jewi_tr_t1967, jewish_sovereignty_palestine__liberal_nationalist_reading, theater_ratio, 1967, 0.22).
narrative_ontology:measurement(jewi_tr_t1993, jewish_sovereignty_palestine__liberal_nationalist_reading, theater_ratio, 1993, 0.3).
narrative_ontology:measurement(jewi_tr_t2005, jewish_sovereignty_palestine__liberal_nationalist_reading, theater_ratio, 2005, 0.34).
narrative_ontology:measurement(jewi_tr_t2015, jewish_sovereignty_palestine__liberal_nationalist_reading, theater_ratio, 2015, 0.37).
narrative_ontology:measurement(jewi_tr_t2026, jewish_sovereignty_palestine__liberal_nationalist_reading, theater_ratio, 2026, 0.38).

% Extraction over time
narrative_ontology:measurement(jewi_be_t1948, jewish_sovereignty_palestine__liberal_nationalist_reading, base_extractiveness, 1948, 0.34).
narrative_ontology:measurement(jewi_be_t1967, jewish_sovereignty_palestine__liberal_nationalist_reading, base_extractiveness, 1967, 0.44).
narrative_ontology:measurement(jewi_be_t1993, jewish_sovereignty_palestine__liberal_nationalist_reading, base_extractiveness, 1993, 0.41).
narrative_ontology:measurement(jewi_be_t2005, jewish_sovereignty_palestine__liberal_nationalist_reading, base_extractiveness, 2005, 0.43).
narrative_ontology:measurement(jewi_be_t2015, jewish_sovereignty_palestine__liberal_nationalist_reading, base_extractiveness, 2015, 0.45).
narrative_ontology:measurement(jewi_be_t2026, jewish_sovereignty_palestine__liberal_nationalist_reading, base_extractiveness, 2026, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t1948, jewish_sovereignty_palestine__liberal_nationalist_reading, suppression_requirement, 1948, 0.58).
narrative_ontology:measurement(jewi_su_t1967, jewish_sovereignty_palestine__liberal_nationalist_reading, suppression_requirement, 1967, 0.72).
narrative_ontology:measurement(jewi_su_t1993, jewish_sovereignty_palestine__liberal_nationalist_reading, suppression_requirement, 1993, 0.66).
narrative_ontology:measurement(jewi_su_t2005, jewish_sovereignty_palestine__liberal_nationalist_reading, suppression_requirement, 2005, 0.7).
narrative_ontology:measurement(jewi_su_t2015, jewish_sovereignty_palestine__liberal_nationalist_reading, suppression_requirement, 2015, 0.66).
narrative_ontology:measurement(jewi_su_t2026, jewish_sovereignty_palestine__liberal_nationalist_reading, suppression_requirement, 2026, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_sovereignty_palestine__liberal_nationalist_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_sovereignty_palestine__settler_colonial_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_sovereignty_palestine__religious_zionist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_sovereignty_palestine__cultural_zionist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__liberal_nationalist_reading, jewish_sovereignty_palestine__post_zionist_reading).

% DUAL FORMULATION NOTE:
% The five readings of the jewish_sovereignty_palestine kernel are compiled as separate constraints, each with its own extractiveness, beneficiary and victim structure, and claimed type. The family links allow comparison across readings: the religious reading grounds the claim theologically, the cultural reading drops the sovereignty requirement, the post-Zionist reading relocates legitimacy to civic equality, and the settler-colonial reading inverts the beneficiary and victim structure. The liberal reading is the one that tries to keep both national claims valid at once.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
