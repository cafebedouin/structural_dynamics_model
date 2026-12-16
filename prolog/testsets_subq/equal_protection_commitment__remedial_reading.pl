% ============================================================================
% CONSTRAINT STORY: equal_protection_commitment__remedial_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equal_protection_commitment__remedial_reading, []).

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
 *   constraint_id: equal_protection_commitment__remedial_reading
 *   human_readable: Equal Protection as Anti-Caste Remedial Commitment (Remedial Reading)
 *   domain: constitutional_law/political_philosophy/social_policy
 *
 * SUMMARY:
 *   The Fourteenth Amendment's equal protection clause is a persisting
 *   commitment that different parties read differently; this constraint is
 *   the remedial reading of it. On this reading the clause is an anti-caste
 *   commitment: it forbids the state to perpetuate a system of hereditary
 *   subordination and therefore permits, and may require, race-conscious
 *   measures designed to dismantle that system. The referent for the metrics
 *   is the standing arrangement the reading describes: a constitutional rule
 *   under which state actors classify by race for remedial purposes while
 *   non-preferred applicants bear the allocative cost. Its structural
 *   signature is that the beneficiary/victim structure inverts with observer
 *   position: implementing agencies and remedial recipients appear as
 *   beneficiaries, excluded applicants as payers, and the caste-subordinated
 *   communities appear both as the intended recipients and as the class that
 *   bears the stigma and the burden of proving discrimination. The reading
 *   has been progressively narrowed by the courts that administer it, so its
 *   theater ratio rises while its enforcement capacity decays.
 *
 * KEY AGENTS:
 *   - caste_subordinated_communities: Intended recipients (powerless/constrained) - the class the reading exists to serve; delivery is partial and the stigma is theirs
 *   - remedial_program_recipients: Direct beneficiaries (moderate/constrained) - obtain the allocated positions
 *   - remedial_implementing_agencies: Administrators and beneficiaries (institutional/constrained) - design, defend and draw authority from the programs
 *   - race_conscious_excluded_applicants: Payers (organized/mobile) - bear the allocative cost and fund the challenges
 *   - federal_judiciary: Agenda setters (institutional/analytical) - define and have narrowed the boundary
 *   - civil_rights_litigation_organizations: Organized beneficiaries (organized/constrained) - standing and funding derive from the remedial apparatus
 *   - poverty_class_claimants: Excluded (powerless/trapped) - caste-like disadvantage outside a race-only doctrine
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_commitment__remedial_reading, 0.55).
domain_priors:suppression_score(equal_protection_commitment__remedial_reading, 0.65).
domain_priors:theater_ratio(equal_protection_commitment__remedial_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_commitment__remedial_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(equal_protection_commitment__remedial_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(equal_protection_commitment__remedial_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_commitment__remedial_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(equal_protection_commitment__remedial_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_commitment__remedial_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_commitment__remedial_reading, "Equal Protection as Anti-Caste Remedial Commitment (Remedial Reading)").
narrative_ontology:topic_domain(equal_protection_commitment__remedial_reading, "constitutional_law/political_philosophy/social_policy").

domain_priors:requires_active_enforcement(equal_protection_commitment__remedial_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_commitment__remedial_reading, 'de4de256-eb25-4299-99ee-6ad9e0318437').
narrative_ontology:cs_kernel_codification('de4de256-eb25-4299-99ee-6ad9e0318437', fixed_text).
narrative_ontology:cs_authority_grounding('de4de256-eb25-4299-99ee-6ad9e0318437', lineage).
narrative_ontology:cs_interpretation_layer_present('de4de256-eb25-4299-99ee-6ad9e0318437').
narrative_ontology:cs_reading_relation('de4de256-eb25-4299-99ee-6ad9e0318437', equal_protection_commitment__colorblind_reading, forecloses).
narrative_ontology:cs_reading_relation('de4de256-eb25-4299-99ee-6ad9e0318437', equal_protection_commitment__diversity_reading, influences).
narrative_ontology:cs_axiom('de4de256-eb25-4299-99ee-6ad9e0318437', foundational, anti_caste_principle_controls_equal_protection).
narrative_ontology:cs_axiom_status(anti_caste_principle_controls_equal_protection, holdable).
narrative_ontology:cs_axiom_grounding('de4de256-eb25-4299-99ee-6ad9e0318437', anti_caste_principle_controls_equal_protection, deontological).
narrative_ontology:cs_axiom('de4de256-eb25-4299-99ee-6ad9e0318437', foundational, race_conscious_remediation_permissible_to_dismantle_subordination).
narrative_ontology:cs_axiom_status(race_conscious_remediation_permissible_to_dismantle_subordination, holdable).
narrative_ontology:cs_axiom_grounding('de4de256-eb25-4299-99ee-6ad9e0318437', race_conscious_remediation_permissible_to_dismantle_subordination, instrumental).
narrative_ontology:cs_axiom('de4de256-eb25-4299-99ee-6ad9e0318437', secondary, congressional_remedial_discretion_is_deferential).
narrative_ontology:cs_axiom_status(congressional_remedial_discretion_is_deferential, overridden).
narrative_ontology:cs_axiom_grounding('de4de256-eb25-4299-99ee-6ad9e0318437', congressional_remedial_discretion_is_deferential, conventional).
narrative_ontology:cs_reference_frame('de4de256-eb25-4299-99ee-6ad9e0318437', anti_subordination_equal_protection).
narrative_ontology:cs_drift_state('de4de256-eb25-4299-99ee-6ad9e0318437', post_sffa_jurisprudence, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('de4de256-eb25-4299-99ee-6ad9e0318437', '').
narrative_ontology:cs_kernel_id(equal_protection_commitment__remedial_reading, equal_protection_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_commitment__remedial_reading, caste_subordinated_communities).
narrative_ontology:constraint_beneficiary(equal_protection_commitment__remedial_reading, remedial_program_recipients).
narrative_ontology:constraint_beneficiary(equal_protection_commitment__remedial_reading, remedial_implementing_agencies).
narrative_ontology:constraint_victim(equal_protection_commitment__remedial_reading, race_conscious_excluded_applicants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(equal_protection_commitment__remedial_reading, civil_rights_litigation_organizations).
narrative_ontology:constraint_vindicates(equal_protection_commitment__remedial_reading, anti_caste_principle).
narrative_ontology:constraint_vindicates(equal_protection_commitment__remedial_reading, remedial_obligation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The class for whom the clause was written: people whose disadvantage is transmitted across generations through segregated schooling, wealth gaps and carceral concentration. Remedial programs deliver access to a fraction of the class, and the same programs mark the class as requiring preference; members must often establish group membership and sometimes specific discrimination to qualify. Exit from the underlying condition is generational, not individual.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__remedial_reading, caste_subordinated_communities, beneficiary,
    powerless, generational, constrained, national).

% Individual students, contractors, employees and voters who obtain a scarce position through a remedial program. They receive the seat, contract or district the program allocates, contingent on the program surviving review and on their ability to document eligibility. Their alternative is the race-neutral queue; leaving the remedial route means competing there without the offset for past exclusion.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__remedial_reading, remedial_program_recipients, beneficiary,
    moderate, biographical, constrained, national).

% School boards under desegregation orders, admissions offices, contracting officers and civil rights divisions that design, administer and defend race-conscious programs. They draw budget, staff and discretion from the remedial apparatus and carry the litigation risk when programs are challenged. They can narrow or abandon a program without leaving their function; statutory schemes and consent decrees keep them in the business of remediation.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__remedial_reading, remedial_implementing_agencies, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(equal_protection_commitment__remedial_reading, remedial_implementing_agencies, beneficiary).

% Applicants, contractors and voters outside a preferred group who lose a scarce position to a remedial program. They bear the immediate cost of exclusion from a specific allocation and have built litigation organizations that pursue challenges through the courts. Their exits are real: other institutions, other markets, the political process, and litigation, one route of which has now succeeded at the Supreme Court.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__remedial_reading, race_conscious_excluded_applicants, payer,
    organized, biographical, mobile, national).

% The courts that define the boundary of permissible race-conscious state action and review every program. They administer the standard determining whether a remedial measure survives and have progressively narrowed it; their authority to do so is itself a stake in the contest.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__remedial_reading, federal_judiciary, agenda_setter,
    institutional, generational, analytical, national).

% The bar and advocacy organizations whose standing, funding and institutional purpose derive from the remedial apparatus. They bring and defend claims; they lose ground when the doctrine narrows, and no single program is the source of their existence, but their leverage is.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__remedial_reading, civil_rights_litigation_organizations, beneficiary,
    organized, biographical, constrained, national).

% Poor people of every race whose subordination is transmitted by class rather than by racial classification. The doctrine recognizes only racial classification, so they have no claim under it even when their disadvantage is caste-like and intergenerational. They would object that the anti-caste principle has been narrowed to a race-only remedy, but they are not parties to the litigation.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__remedial_reading, poverty_class_claimants, excluded,
    powerless, generational, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_commitment__remedial_reading, remedial_program_recipients).
narrative_ontology:fixing_cost_class(equal_protection_commitment__remedial_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single adjudicative standard for when the state may classify by race, letting courts, legislatures, agencies and employers resolve competing claims on scarce positions without each jurisdiction inventing its own rule, and giving the losers of an allocation a forum rather than a faction fight.
% TRANSFER_FUNCTION: Moves scarce positions (school places, contracts, jobs, legislative representation) toward members of groups shown to have suffered state-enforced subordination, and moves administrative discretion and legal authority toward the agencies that implement the programs; the costs fall on non-preferred applicants and on taxpayers who fund the litigation.
% ABSENT_VOICES: The caste-subordinated who never become claimants; poor people of all races whose disadvantage is class-transmitted and who sit outside a race-only doctrine; and the excluded applicants' future counterparts, who will live under whichever rule survives. The poverty-class claimants are present in the argument but absent from the doctrine.
% DISAPPEARANCE_RATIONALE: If the remedial commitment vanished overnight, dozens of consent decrees, statutory enforcement programs, contracting set-asides and admissions practices would have to be renegotiated within a term; the litigation bar would lose its docket; the allocation of scarce positions would shift immediately; and the anti-caste rationale would lose its constitutional foothold, leaving equal protection as a prohibition without a remedy.
% FOUNDING_PROBLEM: State-enforced racial caste survived formal emancipation: after Reconstruction the clause was read to permit segregation, disenfranchisement and exclusion, so the people it was written for obtained no remedy from it. The remedial reading was built to make the clause an obligation to dismantle the caste that formal equality left standing.
% FOUNDING_PROBLEM_CORROBORATION: The remedial account is corroborated outside the beneficiary set by historians of Reconstruction and by independent empirical work on persistent segregation and wealth gaps. The opposing account, that the founding problem is substantially addressed and the remaining remedy is itself caste-like, is corroborated by the Supreme Court's 2023 admissions decision, by state referenda banning preferences (California, Michigan, Washington), and by social-science findings that class-based measures can substitute for race-based ones.
narrative_ontology:disappearance_verdict(equal_protection_commitment__remedial_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_commitment__remedial_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_commitment__remedial_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_commitment__remedial_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_commitment__remedial_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_commitment__remedial_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(equal_protection_commitment__remedial_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(equal_protection_commitment__remedial_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55, mid-range, because the remedial constraint is a real transfer with real costs but no concentrated rent: positions move to recipients, authority moves to implementing agencies, and the burden falls on a dispersed class of non-preferred applicants. Suppression is 0.65: participation is compulsory (a constitutional rule binds every jurisdiction) and the remedial route is the only constitutional route to redress, but alternatives are not fully closed (race-neutral measures, statutory claims, political remedies), so collapse is partial (0.58) and resistance is high (0.72) from challengers, states and the Court majority. Theater is 0.55: the doctrine recites a permissive standard ('compelling interest', 'narrowly tailored') while the programs that survive are few, so a growing share of the ritual is the performance of remedial commitment without the delivery. The grid is shared by all three metrics at T = 0, 9, 18, 27, 36, 45 (1978-2023, one unit per year): extractiveness drifts up as the remaining programs concentrate the burden, theater rises as the recited standard decouples from outcomes, and suppression_requirement declines as enforcement capacity decays from the desegregation-era peak. gain_flow names remedial_program_recipients because the transfer's terminal seat is the recipient of the allocated position, not the agency that administers it. fixing_cost is prohibitive because the doctrinal core can be reversed in one opinion (and was) while the statutory and institutional apparatus (Â§2 litigation, consent decrees, academy admissions, tribal preferences) must be dismantled case by case. The claim (tangled_rope) and the metrics are authored independently; if the engine computes a snare from these numbers, that divergence is the measurement, not an error.
 *
 * PERSPECTIVAL GAP:
 *   From the implementing agency's seat the constraint is a mandate with real authority and budget; from the excluded applicant's seat the same rule is a racial allocation of a scarce good with no individualized showing of harm; from the caste-subordinated communities' seat it is both the only constitutional remedy on offer and a stigma that requires them to present themselves as victims to qualify; from the poverty-class claimant's seat it is a doctrine that narrowed 'caste' to 'race' and left them outside. The engine computes these divergences from the declared role/power/exit data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: caste_subordinated_communities (intended recipients; powerless, constrained exit, so d sits low but not at zero because delivery is partial and the stigma is borne by them), remedial_program_recipients (moderate, constrained, d near the beneficiary end), remedial_implementing_agencies (institutional, constrained, d low). Targets: race_conscious_excluded_applicants (organized, mobile, so d is high but damped by mobility and by their litigation success). The civil rights litigators sit near the beneficiary end because the apparatus supplies standing and funding. The federal judiciary sits near symmetric: it wields the constraint while its legitimacy is consumed by the contest. Poverty-class claimants are excluded rather than governed: the remedy's absence governs them.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the anti-caste mandate has outlived its function. The remedial reading's own answer is no: the subordination it targets persists in measurable form. The administering Court's answer, since 2023, is substantially yes for race-conscious remedy: the founding problem is treated as addressed by formal equality plus case-specific proof. The structural evidence is mixed, which is why the constraint is authored as tangled_rope rather than piton: some sectors (consent decrees in districts that have not sought unitary status, contracting programs, statutory voting-rights enforcement) are maintained by institutional inertia and look piton-like, while others remain contested transfers that still concentrate benefits and costs and look snare-like from the excluded seat. The classification prevents mislabeling in both directions: calling the whole thing pure extraction would erase the genuine coordination function (one adjudicative standard), and calling it pure coordination would erase the asymmetric burden and the bureaucratically captured authority.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of equal_protection_commitment (remedial_reading): where do the sibling readings locate the disagreement, and what would change if the authority adopted one of them?',
    'Authoritative adjudication (a Supreme Court opinion) or constitutional amendment settling which reading governs, plus comparative analysis of the constraint sets generated by colorblind_reading and diversity_reading.',
    'Under colorblind_reading the beneficiary/victim structure inverts: state race-classification becomes the harmful act and remedial recipients become the favored class. Under diversity_reading the beneficiary set narrows toward educational institutions and the anti-caste principle is demoted to a non-controlling rationale.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-structure uncertainty: the remedial reading is one of three readings of the equal protection kernel; the disagreement is located at the permissibility of race-conscious state action and at the clause''s benchmark (classification versus subordination).').

omega_variable(
    beneficiary_victim_inversion,
    'Is the beneficiary/victim structure of race-conscious remediation observer-relative: does the same program that benefits caste-subordinated communities burden them with stigma and dependency while costing excluded applicants?',
    'Outcome data for remedial recipients (attainment, wealth, health) compared with race-neutral alternatives; measures of stigma and self-efficacy among recipients; cost accounting for excluded applicants.',
    'If burdens on the nominal beneficiaries exceed delivered benefits, directionality toward caste_subordinated_communities shifts from beneficiary toward target and the classification moves toward snare; if benefits dominate, tangled_rope is stable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_victim_inversion, empirical, 'Whether the remedial constraint inverts beneficiary/victim position depending on the observer seat.').

omega_variable(
    caste_referent_scope,
    'Does ''caste'' in the reading refer only to racial caste, or also to intergenerational class subordination?',
    'Textual and historical analysis of Reconstruction-era usage (''class legislation'', ''caste''); comparison with other constitutional anti-discrimination regimes; assessment of whether class-based measures would satisfy the reading.',
    'A race-only referent leaves poverty-class claimants outside the remedial regime, as the doctrine currently does; a class-inclusive referent widens the beneficiary set and makes the race-limited doctrine a partial implementation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(caste_referent_scope, conceptual, 'Scope of the caste referent: racial classification only, or class subordination as well.').

omega_variable(
    remedial_efficacy,
    'Do race-conscious measures reduce caste subordination more than available race-neutral alternatives?',
    'Natural experiments comparing states that banned preferences (California, Michigan, Washington) with states that retained them, on enrollment, income and neighborhood outcomes; comparison with class-based alternatives.',
    'If race-neutral measures achieve similar outcomes, the extraction component dominates and the constraint computes closer to snare; if race-conscious measures are substantially more effective, the coordination function is confirmed and tangled_rope stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(remedial_efficacy, empirical, 'Whether race-conscious remediation outperforms race-neutral alternatives.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_commitment__remedial_reading, 0, 45).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_commitment__remedial_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(equa_tr_t9, equal_protection_commitment__remedial_reading, theater_ratio, 9, 0.3).
narrative_ontology:measurement(equa_tr_t18, equal_protection_commitment__remedial_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(equa_tr_t27, equal_protection_commitment__remedial_reading, theater_ratio, 27, 0.41).
narrative_ontology:measurement(equa_tr_t36, equal_protection_commitment__remedial_reading, theater_ratio, 36, 0.48).
narrative_ontology:measurement(equa_tr_t45, equal_protection_commitment__remedial_reading, theater_ratio, 45, 0.55).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_commitment__remedial_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(equa_be_t9, equal_protection_commitment__remedial_reading, base_extractiveness, 9, 0.5).
narrative_ontology:measurement(equa_be_t18, equal_protection_commitment__remedial_reading, base_extractiveness, 18, 0.51).
narrative_ontology:measurement(equa_be_t27, equal_protection_commitment__remedial_reading, base_extractiveness, 27, 0.53).
narrative_ontology:measurement(equa_be_t36, equal_protection_commitment__remedial_reading, base_extractiveness, 36, 0.54).
narrative_ontology:measurement(equa_be_t45, equal_protection_commitment__remedial_reading, base_extractiveness, 45, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equal_protection_commitment__remedial_reading, suppression_requirement, 0, 0.78).
narrative_ontology:measurement(equa_su_t9, equal_protection_commitment__remedial_reading, suppression_requirement, 9, 0.76).
narrative_ontology:measurement(equa_su_t18, equal_protection_commitment__remedial_reading, suppression_requirement, 18, 0.73).
narrative_ontology:measurement(equa_su_t27, equal_protection_commitment__remedial_reading, suppression_requirement, 27, 0.7).
narrative_ontology:measurement(equa_su_t36, equal_protection_commitment__remedial_reading, suppression_requirement, 36, 0.67).
narrative_ontology:measurement(equa_su_t45, equal_protection_commitment__remedial_reading, suppression_requirement, 45, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_commitment__remedial_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(equal_protection_commitment__remedial_reading, equal_protection_commitment__colorblind_reading).
narrative_ontology:affects_constraint(equal_protection_commitment__remedial_reading, equal_protection_commitment__diversity_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the equal_protection_commitment kernel: each reading instantiates a different constraint with its own Îµ, beneficiary/victim structure and type. The remedial reading's Îµ (0.55) is high for an ostensibly interpretive constraint because the beneficiary/victim structure inverts with observer position: state implementers and remedial recipients appear as beneficiaries while excluded applicants appear as payers, and the same transfer reads as caste-dismantling or caste-creating depending on the seat.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
