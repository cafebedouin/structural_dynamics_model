% ============================================================================
% CONSTRAINT STORY: fourteenth_amendment_equal_protection__anti_caste_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fourteenth_amendment_equal_protection__anti_caste_reading, []).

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
 *   constraint_id: fourteenth_amendment_equal_protection__anti_caste_reading
 *   human_readable: Fourteenth Amendment Equal Protection Clause (anti-caste reading)
 *   domain: constitutional_law/civil_rights
 *
 * SUMMARY:
 *   This story models the Equal Protection Clause of the Fourteenth Amendment
 *   as the anti-caste tradition reads it: the guarantee is measured by
 *   whether a status hierarchy persists, and it obliges the state to
 *   dismantle racial, gender, and status hierarchy through corrective action
 *   rather than merely to refrain from explicit classification. On this
 *   reading the equality injury is the subordinated group's condition, not
 *   the state's state of mind; structural inequality is constitutionally
 *   cognizable; and remedial classification is part of what the guarantee
 *   requires. The referent is the standing arrangement under contest, the
 *   clause as it currently operates, assessed by this reading's own lights.
 *   The metrics describe that operation as substantially extractive for
 *   subordinated groups: high suppression through the purpose requirement and
 *   the narrowing of remedies, a rising performative share as equality
 *   rhetoric continues while hierarchy is maintained, and substantial
 *   resistance from movements, dissenters, and scholars.
 *
 * KEY AGENTS:
 *   - racially_subordinated_communities: primary target (powerless/constrained) - bears the costs of caste hierarchy; claims filtered by the purpose requirement
 *   - women_subordinated_by_gender_hierarchy: target (organized/constrained) - bears gender hierarchy under intermediate review
 *   - poverty_and_disability_status_minorities: target (powerless/trapped) - status classifications reviewed at the lowest tier
 *   - caste_advantaged_households: primary beneficiary (powerful/mobile) - holds the accumulated advantages the doctrine protects
 *   - supreme_court_interpretive_authority: agenda setter (institutional/constrained) - sets tiers, purpose requirement, and remedy rules
 *   - state_legislatures_and_agencies: agenda setter (institutional/constrained) - enforces classifications and holds remedial powers
 *   - remedial_program_administrators: payer (institutional/constrained) - liable for race- or gender-conscious remedies
 *   - disparate_impact_claimants: excluded (powerless/constrained) - effects-only claims kept out of court
 *   - international_human_rights_bodies: observer (analytical/analytical) - external review of compliance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fourteenth_amendment_equal_protection__anti_caste_reading, 0.82).
domain_priors:suppression_score(fourteenth_amendment_equal_protection__anti_caste_reading, 0.78).
domain_priors:theater_ratio(fourteenth_amendment_equal_protection__anti_caste_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__anti_caste_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__anti_caste_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__anti_caste_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fourteenth_amendment_equal_protection__anti_caste_reading, tangled_rope).
narrative_ontology:human_readable(fourteenth_amendment_equal_protection__anti_caste_reading, "Fourteenth Amendment Equal Protection Clause (anti-caste reading)").
narrative_ontology:topic_domain(fourteenth_amendment_equal_protection__anti_caste_reading, "constitutional_law/civil_rights").

domain_priors:requires_active_enforcement(fourteenth_amendment_equal_protection__anti_caste_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fourteenth_amendment_equal_protection__anti_caste_reading, 'b8247331-aa1e-4f8c-a9e7-6edd6d128041').
narrative_ontology:cs_kernel_codification('b8247331-aa1e-4f8c-a9e7-6edd6d128041', fixed_text).
narrative_ontology:cs_authority_grounding('b8247331-aa1e-4f8c-a9e7-6edd6d128041', lineage).
narrative_ontology:cs_interpretation_layer_present('b8247331-aa1e-4f8c-a9e7-6edd6d128041').
narrative_ontology:cs_reading_relation('b8247331-aa1e-4f8c-a9e7-6edd6d128041', fourteenth_amendment_equal_protection__formal_equality_reading, coexists_with).
narrative_ontology:cs_axiom('b8247331-aa1e-4f8c-a9e7-6edd6d128041', foundational, equality_injury_lies_in_group_subordination).
narrative_ontology:cs_axiom_status(equality_injury_lies_in_group_subordination, holdable).
narrative_ontology:cs_axiom_grounding('b8247331-aa1e-4f8c-a9e7-6edd6d128041', equality_injury_lies_in_group_subordination, deontological).
narrative_ontology:cs_axiom('b8247331-aa1e-4f8c-a9e7-6edd6d128041', foundational, remedial_state_action_is_constitutionally_obligatory).
narrative_ontology:cs_axiom_status(remedial_state_action_is_constitutionally_obligatory, holdable).
narrative_ontology:cs_axiom_grounding('b8247331-aa1e-4f8c-a9e7-6edd6d128041', remedial_state_action_is_constitutionally_obligatory, conventional).
narrative_ontology:cs_reference_frame('b8247331-aa1e-4f8c-a9e7-6edd6d128041', reconstruction_anti_caste_guarantee).
narrative_ontology:cs_drift_state('b8247331-aa1e-4f8c-a9e7-6edd6d128041', post_sffa_colorblind_consolidation, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('b8247331-aa1e-4f8c-a9e7-6edd6d128041', '').
narrative_ontology:cs_kernel_id(fourteenth_amendment_equal_protection__anti_caste_reading, fourteenth_amendment_equal_protection).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fourteenth_amendment_equal_protection__anti_caste_reading, caste_advantaged_households).
narrative_ontology:constraint_victim(fourteenth_amendment_equal_protection__anti_caste_reading, racially_subordinated_communities).
narrative_ontology:constraint_victim(fourteenth_amendment_equal_protection__anti_caste_reading, women_subordinated_by_gender_hierarchy).
narrative_ontology:constraint_victim(fourteenth_amendment_equal_protection__anti_caste_reading, poverty_and_disability_status_minorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(fourteenth_amendment_equal_protection__anti_caste_reading, remedial_program_administrators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bear the continuing costs of a status hierarchy built into policing, schooling, housing, credit, health, and voting. Their constitutional claims usually arrive as individual complaints that must prove a discriminatory motive in someone's mind; the injuries they describe are often structural and statistical, and those claims are dismissed before trial. Moving jurisdictions is possible in form, but the hierarchy travels with them; the practical avenues are litigation, organizing, and legislation.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, racially_subordinated_communities, payer,
    powerless, generational, constrained, national).

% Bear gender-based disadvantage in pay, care work, safety, and reproductive control. Gender classifications are reviewed at an intermediate tier that permits many distinctions; pregnancy exclusions, pay gaps, and violence have repeatedly fallen outside the guarantee's reach. They are comparatively organized, with movements and legal advocacy, but the remedies available to them are narrower than the harms they describe.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, women_subordinated_by_gender_hierarchy, payer,
    organized, generational, constrained, national).

% Bear the compounded costs of poverty and disability. Wealth-based classifications are reviewed at the lowest tier and are almost always upheld; disability classifications have been sustained even when they rest on prejudice or neglect. They have little litigation capacity, depend on statutes rather than constitutional claims for relief, and their services and benefits hinge on status determinations they cannot contest.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, poverty_and_disability_status_minorities, payer,
    powerless, biographical, trapped, national).

% Hold the accumulated advantages of a hierarchy: wealth, credentials, neighborhood, health, and the presumption of ordinary competence. The doctrine protects these holdings indirectly, by refusing remedies aimed at the hierarchy while treating remedial classifications as the constitutional problem. Their options are wide: they relocate, litigate, and shape the political process freely.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, caste_advantaged_households, beneficiary,
    powerful, generational, mobile, national).

% Sets the meaning of the guarantee for the whole country: the tiers of review, the purpose requirement, the standing and state-action rules, and what counts as a remedy. Its legitimacy rests on presenting these choices as the text's own requirements. It can change doctrine, but only within what the legal culture and the political environment will accept.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, supreme_court_interpretive_authority, agenda_setter,
    institutional, generational, constrained, national).

% Make and enforce the laws that classify people, and also hold the remedial powers (desegregation, procurement, school funding, policing) that this reading says the guarantee obliges them to use. They are the defendant in most cases and the potential agent of most remedies. Their incentives run toward deference: courts rarely second-guess them, and remedial action exposes them to litigation.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, state_legislatures_and_agencies, agenda_setter,
    institutional, biographical, constrained, national).

% Universities, school districts, and contracting agencies that use race- or gender-conscious means to remedy hierarchy. Under the current doctrine they carry legal liability for doing so: their programs must survive strict scrutiny and are routinely struck down, and they absorb litigation costs and political attack. They are not victims of hierarchy, but they pay for the remedial function this reading treats as required.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, remedial_program_administrators, payer,
    institutional, biographical, constrained, national).

% Come to court with evidence that a policy burdens their group disproportionately and no evidence of anyone's purpose. Under the purpose requirement their claims are dismissed at the threshold, and after the narrowing of statutory routes several have no statutory alternative either. They would testify to the structure of the injury, but they are not in the conversation the courts actually hold.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, disparate_impact_claimants, excluded,
    powerless, biographical, constrained, national).

% Review United States compliance with equality obligations from outside the constitutional order (the CERD and CEDAW committees, the Inter-American Commission, special rapporteurs). They read reports, hear testimony from subordinated communities, and issue recommendations that carry no domestic legal force. They neither collect nor pay; they analyze.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__anti_caste_reading, international_human_rights_bodies, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fourteenth_amendment_equal_protection__anti_caste_reading, caste_advantaged_households).
narrative_ontology:fixing_cost_class(fourteenth_amendment_equal_protection__anti_caste_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one justiciable standard of equal treatment that citizens can invoke against their own government, together with the adjudicative machinery (courts, burdens, remedies) for deciding when the state has subordinated a class of persons.
% TRANSFER_FUNCTION: As this reading reads current operation: moves the burden of proving unconstitutional subordination onto the subordinated claimant through the purpose requirement; moves remedial resources away from subordinated groups when race- or gender-conscious programs are invalidated; and moves interpretive authority over the meaning of equality to the judiciary.
% ABSENT_VOICES: Claimants whose injuries are effects-only, people who are incarcerated or disenfranchised, non-citizens outside the courts' alienage doctrine, and the poor, whose status has been declared non-suspect. They would argue that equality be measured by group status, but the purpose requirement and the tiers keep their claims out of the conversation.
% DISAPPEARANCE_RATIONALE: If the guarantee and its machinery vanished overnight, state and local governments would be freed of the only general federal constraint on status-based lawmaking. Remedial decrees, consent decrees, redistricting rules, and the constitutional basis of much voting-rights enforcement would lose their anchor, and arrangements would reorganize around whatever the political majorities chose.
% FOUNDING_PROBLEM: After chattel slavery, state law re-imposed a legal caste system on freed people through Black Codes, unequal criminal punishment, and exclusion from civil and political rights. Section 1 was written by the 39th Congress to guarantee equal protection against state-imposed caste.
% FOUNDING_PROBLEM_CORROBORATION: The 39th Congress's own debates attest the anti-caste purpose (Bingham, Trumbull, Sumner). From outside the benefiting parties: Reconstruction historians, the NAACP's litigation record, the CERD and CEDAW committees' reviews of United States compliance, and the testimony of subordinated communities all attest that caste-like subordination persists. No corroborating source outside the beneficiary set attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(fourteenth_amendment_equal_protection__anti_caste_reading, world_rearranges).
narrative_ontology:founding_problem_status(fourteenth_amendment_equal_protection__anti_caste_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fourteenth_amendment_equal_protection__anti_caste_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fourteenth_amendment_equal_protection__anti_caste_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fourteenth_amendment_equal_protection__anti_caste_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fourteenth_amendment_equal_protection__anti_caste_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fourteenth_amendment_equal_protection__anti_caste_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fourteenth_amendment_equal_protection__anti_caste_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.82 at the end of the interval: the arrangement's operation imposes large ongoing costs on subordinated groups while distributing benefits upward. Suppression is 0.78: coercion here is mostly doctrinal rather than violent - standing, purpose, state action, qualified immunity, and remedial prohibitions close exits that the political system would otherwise offer - though it was openly violent in the Jim Crow era and the measurements track that enforcement capacity. Accessibility collapse is 0.62 rather than higher because dissenting opinions, state constitutional provisions, and statutory regimes (Title VII, the Fair Housing Act, the ADA, Voting Rights Act section 2) keep the alternative visible. Resistance is 0.70 because the arrangement has been fought at every stage. Theater ratio is 0.55: equality is announced continuously while the dismantling function is only partly performed. The claimed type is tangled rope: the clause does real coordination work and is enforced asymmetrically toward the incumbents. The claim and the metrics are authored independently, and the engine computes the per-seat types. The measurement series run on one shared grid (1868, 1896, 1954, 1976, 1989, 2001, 2013, 2023, 2026) so every metric is authored at every examined time point; 1868 is the ratification baseline and 2026 is the interval end. Fixing cost is prohibitive: the fix requires constitutional amendment or a doctrinal reversal against entrenched institutional interests, and the benefit of fixing is diffuse while the cost is concentrated on a few litigants.
 *
 * PERSPECTIVAL GAP:
 *   From the Court's seat the doctrine looks like a principled system of tiers, purposes, and remedies, each choice defensible in isolation. From the subordinated groups' seat the same doctrine looks like a filter engineered to keep their injuries out of court: they experience the purpose requirement as a demand to prove someone's state of mind, and remedial prohibitions as the state forbidding the only effective remedy. From the incumbents' seat it is background order, invisible because it costs them nothing. From the remedial administrators' seat it is liability for doing what the guarantee requires. The engine computes these divergences from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Caste-advantaged households are the structural beneficiaries: the doctrine's narrowness protects their holdings and their remedial advantage, and their wide exit options (mobile households, powerful, national scope) push d toward the beneficiary end. Subordinated groups are targets: they bear the costs, their exit is constrained or trapped, and they are powerless or only organized, so their d sits near the target end. The Court and the state legislatures are agenda setters: neither collects the extraction nor bears it, and their constrained exit keeps them near symmetric. Remedial program administrators are payers whose d is high despite institutional power, because the doctrine turns their remedial action into liability. International bodies sit at the analytical seat: they neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification matters because the clause is neither a genuine rope nor a pure extraction device. Treating it as pure extraction would miss the real coordination it performs - desegregation, statutory scaffolding, the availability of a justiciable equality standard - and would mislabel its own history of success. Treating it as a rope would miss the asymmetric enforcement: the same purpose and remedy doctrines that are defended as neutral principles consistently operate against one set of parties. The tangled-rope classification holds both facts, and the per-seat computation is where the asymmetry shows up: payer seats should compute as more extractive than the agenda-setter seat. The constraint is also not an atrophied institution maintained by inertia: the current majority actively repudiates the anti-caste reading, which is an active exercise of function rather than theater alone. Mandate atrophy is therefore not declared, and the founding problem is assessed as live.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (anti_caste_reading) of the kernel fourteenth_amendment_equal_protection. Where is the disagreement with the sibling formal_equality_reading located, and what would the sibling change structurally?',
    'Comparative structural analysis of the sibling story: compare the equality-injury referent (state intent versus group status), the beneficiary set for remedial programs, and the cognizability of structural inequality.',
    'If the readings are compressed into one constraint, epsilon is unstable across the measurement basis, an epsilon-invariance failure; keeping the readings as separate family members preserves a stable epsilon for each.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel committer structure: one reading of a contested kernel, with the sibling relation routed here.').

omega_variable(
    intent_requirement_effects,
    'Does the discriminatory-purpose requirement reduce discrimination, or relocate it into structural channels that are never litigated?',
    'Compare outcome disparities under intent-only regimes against disparate-impact regimes (Title VII, Fair Housing Act, Voting Rights Act section 2) on the same outcomes.',
    'If intent-only regimes leave disparities intact, the extraction is structural and the authored suppression is justified; if purpose review is effective, epsilon is overstated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intent_requirement_effects, empirical, 'Whether purpose review curbs or merely relocates subordination.').

omega_variable(
    status_class_openness,
    'Is status in the anti-caste reading a closed list (race, gender) or an open one that reaches poverty, disability, alienage, sexual orientation, and incarceration?',
    'Doctrinal analysis of suspect-class criteria plus comparison with constitutional orders that treat socioeconomic status as a ground of review.',
    'An open list raises epsilon and expands the victim set; a closed list leaves the poverty seat outside the constraint''s reach.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(status_class_openness, conceptual, 'Whether status hierarchy is a closed or an open list.').

omega_variable(
    remedial_program_directionality,
    'In remedial programs, is the cost borne by the subordinated beneficiaries or by excluded non-beneficiaries?',
    'Outcome data on who actually gains and loses from race-conscious admissions, contracting, and desegregation orders.',
    'The expected structural delta (high epsilon for remedial programs) depends on this: if remedial programs extract from subordinated groups, this reading''s directionality inverts; if they extract from incumbents, it is as authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(remedial_program_directionality, empirical, 'Who bears the cost of remedial state action.').

omega_variable(
    intersectional_aggregation,
    'Does per-axis accounting (race, gender, status separately) capture the subordination experienced at their intersections?',
    'Intersectional test cases: comparing outcomes for people who carry two or more subordinated statuses against the sum of the single-axis accounts.',
    'If not, the victim set understates the extraction and the beneficiary set understates the incumbency at the intersections.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intersectional_aggregation, conceptual, 'Whether single-axis accounting misses compounded subordination.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fourteenth_amendment_equal_protection__anti_caste_reading, 1868, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(four_tr_t1868, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 1868, 0.15).
narrative_ontology:measurement(four_tr_t1896, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 1896, 0.35).
narrative_ontology:measurement(four_tr_t1954, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 1954, 0.3).
narrative_ontology:measurement(four_tr_t1976, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 1976, 0.42).
narrative_ontology:measurement(four_tr_t1989, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 1989, 0.47).
narrative_ontology:measurement(four_tr_t2001, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 2001, 0.5).
narrative_ontology:measurement(four_tr_t2013, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 2013, 0.52).
narrative_ontology:measurement(four_tr_t2023, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 2023, 0.54).
narrative_ontology:measurement(four_tr_t2026, fourteenth_amendment_equal_protection__anti_caste_reading, theater_ratio, 2026, 0.55).

% Extraction over time
narrative_ontology:measurement(four_be_t1868, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 1868, 0.88).
narrative_ontology:measurement(four_be_t1896, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 1896, 0.95).
narrative_ontology:measurement(four_be_t1954, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 1954, 0.85).
narrative_ontology:measurement(four_be_t1976, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 1976, 0.78).
narrative_ontology:measurement(four_be_t1989, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 1989, 0.77).
narrative_ontology:measurement(four_be_t2001, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 2001, 0.79).
narrative_ontology:measurement(four_be_t2013, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 2013, 0.81).
narrative_ontology:measurement(four_be_t2023, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 2023, 0.82).
narrative_ontology:measurement(four_be_t2026, fourteenth_amendment_equal_protection__anti_caste_reading, base_extractiveness, 2026, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(four_su_t1868, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 1868, 0.85).
narrative_ontology:measurement(four_su_t1896, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 1896, 0.95).
narrative_ontology:measurement(four_su_t1954, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 1954, 0.85).
narrative_ontology:measurement(four_su_t1976, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 1976, 0.7).
narrative_ontology:measurement(four_su_t1989, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 1989, 0.71).
narrative_ontology:measurement(four_su_t2001, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 2001, 0.73).
narrative_ontology:measurement(four_su_t2013, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 2013, 0.75).
narrative_ontology:measurement(four_su_t2023, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 2023, 0.77).
narrative_ontology:measurement(four_su_t2026, fourteenth_amendment_equal_protection__anti_caste_reading, suppression_requirement, 2026, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fourteenth_amendment_equal_protection__anti_caste_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fourteenth_amendment_equal_protection__anti_caste_reading, fourteenth_amendment_equal_protection__formal_equality_reading).

% DUAL FORMULATION NOTE:
% The kernel fourteenth_amendment_equal_protection decomposes by epsilon-invariance into two readings: the anti-caste reading (this story) and the formal-equality reading. Both share the referent, the clause as it operates, but assess it from different premises, so their epsilon, beneficiary sets, and remedial-program directionality differ. They are separate constraints linked as a family, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
