% ============================================================================
% CONSTRAINT STORY: equality_clause_scope__expansive_universalist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-08
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equality_clause_scope__expansive_universalist, []).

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
 *   constraint_id: equality_clause_scope__expansive_universalist
 *   human_readable: Equality Clause Scope (Expansive Universalist Reading)
 *   domain: constitutional_law/political_philosophy/civil_rights_history
 *
 * SUMMARY:
 *   The equality clause fixes a scope: who counts as covered by the
 *   constitutional commitment to equal protection. Under the expansive
 *   universalist reading, equality is a self-evident universal truth applying
 *   to every human person, and the historical exclusions are hypocrisy to be
 *   corrected rather than evidence of the clause's meaning. This reading
 *   therefore declares a universal beneficiary set and a low legitimacy
 *   threshold for rights expansion through judicial interpretation. The
 *   arrangement it describes is not pure coordination: the same clause that
 *   grants everyone equal standing is administered by an interpretive
 *   authority that decides who is protected, and the seats left outside the
 *   protected class carry the cost. The metrics describe that actual
 *   operation; the claimed type is the tangled structure the reading's own
 *   account implies.
 *
 * KEY AGENTS:
 *   - constitutional_court: Primary administrator (institutional/constrained) - fixes scope and distributes protection across every other seat
 *   - universal_human_persons: Declared universal beneficiary (moderate/constrained) - holds a diffuse coordination benefit it cannot convert into control
 *   - rights_claimants: Direct beneficiary (moderate/constrained) - receives protection when claims succeed, bears litigation cost either way
 *   - historically_excluded_communities: Primary target (powerless/trapped) - bears residual classification across generations
 *   - incarcerated_persons: Secondary target (powerless/trapped) - thinnest protection under the heaviest coercion
 *   - non_citizen_residents: Excluded voice (powerless/constrained) - governed by the interpretation, absent from the conversation
 *   - legislatures: Constrained participant (organized/constrained) - bears the clause while holding the amendment route
 *   - constitutional_scholars: Analytical observer (analytical/analytical) - reconstructs meaning and supplies arguments
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equality_clause_scope__expansive_universalist, 0.58).
domain_priors:suppression_score(equality_clause_scope__expansive_universalist, 0.48).
domain_priors:theater_ratio(equality_clause_scope__expansive_universalist, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equality_clause_scope__expansive_universalist, extractiveness, 0.58).
narrative_ontology:constraint_metric(equality_clause_scope__expansive_universalist, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(equality_clause_scope__expansive_universalist, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equality_clause_scope__expansive_universalist, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(equality_clause_scope__expansive_universalist, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equality_clause_scope__expansive_universalist, tangled_rope).
narrative_ontology:human_readable(equality_clause_scope__expansive_universalist, "Equality Clause Scope (Expansive Universalist Reading)").
narrative_ontology:topic_domain(equality_clause_scope__expansive_universalist, "constitutional_law/political_philosophy/civil_rights_history").

domain_priors:requires_active_enforcement(equality_clause_scope__expansive_universalist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equality_clause_scope__expansive_universalist, '504c0a4c-4236-4552-824e-254e9fc3d363').
narrative_ontology:cs_kernel_codification('504c0a4c-4236-4552-824e-254e9fc3d363', fixed_text).
narrative_ontology:cs_authority_grounding('504c0a4c-4236-4552-824e-254e9fc3d363', practice).
narrative_ontology:cs_interpretation_layer_present('504c0a4c-4236-4552-824e-254e9fc3d363').
narrative_ontology:cs_reading_relation('504c0a4c-4236-4552-824e-254e9fc3d363', equality_clause_scope__restrictive_originalist, forecloses).
narrative_ontology:cs_reading_relation('504c0a4c-4236-4552-824e-254e9fc3d363', equality_clause_scope__progressive_textualist, influences).
narrative_ontology:cs_axiom('504c0a4c-4236-4552-824e-254e9fc3d363', foundational, equality_applies_to_all_humans_regardless_of_historical_exclusion).
narrative_ontology:cs_axiom_status(equality_applies_to_all_humans_regardless_of_historical_exclusion, holdable).
narrative_ontology:cs_axiom_grounding('504c0a4c-4236-4552-824e-254e9fc3d363', equality_applies_to_all_humans_regardless_of_historical_exclusion, deontological).
narrative_ontology:cs_axiom('504c0a4c-4236-4552-824e-254e9fc3d363', foundational, judicial_expansion_of_equality_rights_is_legitimate).
narrative_ontology:cs_axiom_status(judicial_expansion_of_equality_rights_is_legitimate, holdable).
narrative_ontology:cs_axiom_grounding('504c0a4c-4236-4552-824e-254e9fc3d363', judicial_expansion_of_equality_rights_is_legitimate, conventional).
narrative_ontology:cs_axiom('504c0a4c-4236-4552-824e-254e9fc3d363', secondary, separate_but_equal_satisfies_equality).
narrative_ontology:cs_axiom_status(separate_but_equal_satisfies_equality, overridden).
narrative_ontology:cs_axiom_grounding('504c0a4c-4236-4552-824e-254e9fc3d363', separate_but_equal_satisfies_equality, empirically_contingent).
narrative_ontology:cs_reference_frame('504c0a4c-4236-4552-824e-254e9fc3d363', universal_moral_equality).
narrative_ontology:cs_drift_state('504c0a4c-4236-4552-824e-254e9fc3d363', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('504c0a4c-4236-4552-824e-254e9fc3d363', '').
narrative_ontology:cs_kernel_id(equality_clause_scope__expansive_universalist, equality_clause_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equality_clause_scope__expansive_universalist, universal_human_persons).
narrative_ontology:constraint_beneficiary(equality_clause_scope__expansive_universalist, rights_claimants).
narrative_ontology:constraint_victim(equality_clause_scope__expansive_universalist, historically_excluded_communities).
narrative_ontology:constraint_victim(equality_clause_scope__expansive_universalist, incarcerated_persons).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(equality_clause_scope__expansive_universalist, legislatures).
narrative_ontology:constraint_victim(equality_clause_scope__expansive_universalist, rights_claimants).
narrative_ontology:constraint_vindicates(equality_clause_scope__expansive_universalist, equal_moral_status_of_all_persons).
narrative_ontology:constraint_vindicates(equality_clause_scope__expansive_universalist, judicial_guardianship_of_fundamental_rights).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Fixes the scope of the clause: decides who is similarly situated, which classifications demand justification, and how much deference the other branches receive. Its rulings distribute protection and burden across every other seat, and its legitimacy depends on the clause remaining authoritative. It cannot exit the interpretive role, though it can revise doctrine, and under this reading its authority grows each time it expands the protected class.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).

% Enact the statutes the clause reviews and hold the amendment power that could revise the text. They bear the clause's constraint on their policy choices, and their formal exit is Article V amendment, which is slow, supermajoritarian, and rarely used. Under this reading their preferred classifications are exactly what the clause exists to check.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, legislatures, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(equality_clause_scope__expansive_universalist, legislatures, agenda_setter).

% The reading's declared beneficiary set: every human person holds a standing claim to equal moral status, a shared vocabulary for contesting classification, and the residual sovereignty of the demos that can amend the text. The benefit is diffuse and cannot be converted into control by any individual; its content is administered by the court, and persons experience it only through institutions they do not direct.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, universal_human_persons, beneficiary,
    moderate, civilizational, constrained, universal).

% Bring particular claims that the clause covers them. When they win they receive protection and a legal footing for later claimants; either way they spend years, money, and exposure, and a loss can narrow the class for everyone after them. Exit means abandoning the claim or leaving the jurisdiction.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, rights_claimants, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(equality_clause_scope__expansive_universalist, rights_claimants, payer).

% Stood outside the protected class for most of the clause's history and still bear classifications the current doctrine tolerates. The burden travels with them across generations and jurisdictions, so exit is not available; their protection improves only when the court's scope expands, which they cannot compel.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, historically_excluded_communities, payer,
    powerless, generational, trapped, national).

% Subject to the state's heaviest coercive power, where the clause's protection is at its thinnest and many conditions of confinement are treated as outside the equality inquiry. They cannot exit the relationship, and their claims are judged by the same institution that has already narrowed them.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, incarcerated_persons, payer,
    powerless, biographical, trapped, national).

% Governed by the jurisdiction's law but outside the political community that authorizes it. The universalist premise would include them; the interpretive process gives them no seat, and their claims are weighed against the government's immigration authority. They could in principle leave, but leaving is not a remedy for the classification.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, non_citizen_residents, excluded,
    powerless, biographical, constrained, national).

% Reconstruct the clause's meaning from text, history, and doctrine, and supply the arguments that courts and litigants use. They neither collect from the arrangement nor bear its classifications; their standing rests on the credibility of their accounts, and their work is where the scope question is argued most explicitly.
narrative_ontology:constraint_stakeholder(equality_clause_scope__expansive_universalist, constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Constitutes one publicly binding standard of equal standing: it lets a plural society settle disputes about who is similarly situated without recurring to force, and it requires government to justify classifications to the people it governs rather than assuming them.
% TRANSFER_FUNCTION: Moves legal protection, standing, and the burden of justification. Protection and standing flow to those whose claims the court recognizes; the burden of justification flows onto whoever would classify persons. Costs flow the other way: claimants spend time, money, and exposure, and the seats left outside the protected class carry the classification itself.
% ABSENT_VOICES: Non-citizen residents, incarcerated persons, and the unrepresented poor would object that the universalist premise stops at the courtroom door: they are governed by the clause's interpretation without any part in producing it. Their objections enter as briefs filed by others rather than as parties, because the excluded seat is structurally outside the conversation that defines its scope.
% DISAPPEARANCE_RATIONALE: Every statute, administrative classification, and districting arrangement that rests on equal-protection review would be reopened; state governments would regain classification discretion immediately; claimants would lose their cause of action; and the court would lose a central source of its authority. The moral claim could survive as a principle, but the arrangement that carries it would not.
% FOUNDING_PROBLEM: After emancipation, a legal order organized around exclusion had to say who counted as a rights-holder and how a minority could be protected from majoritarian power; the clause constitutionalized equal protection and gave the federal government a basis to enforce it against the states.
% FOUNDING_PROBLEM_CORROBORATION: Congressional debate records attest the problem as it was stated in enactment. Because this reading's beneficiary set is universal, no contemporary attestation is fully outside the benefiting parties; the closest independent corroboration comes from parties the arrangement does not control: state governments that keep contesting federal enforcement, claimants whose petitions are denied, comparative constitutional courts facing the same classification questions, and civil-society organizations documenting the gap between formal and substantive equality. The court's own attestations are not independent, since it administers the arrangement.
narrative_ontology:disappearance_verdict(equality_clause_scope__expansive_universalist, world_rearranges).
narrative_ontology:founding_problem_status(equality_clause_scope__expansive_universalist, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equality_clause_scope__expansive_universalist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equality_clause_scope__expansive_universalist, 'none', 1).
narrative_ontology:epsilon_provenance(equality_clause_scope__expansive_universalist, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equality_clause_scope__expansive_universalist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(equality_clause_scope__expansive_universalist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(equality_clause_scope__expansive_universalist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the arrangement's actual operation, not the reading's aspiration. Extractiveness is 0.58: the clause distributes protection unevenly, and the same doctrine that announces universal equality tolerates classifications of incarcerated persons, non-citizens, and the poor. Suppression is 0.48: the interpretive settlement is backed by state authority and Article V is the only exit, but open contestation is permitted. Theater is 0.45: formal-equality announcements coexist with doctrinal carve-outs. Accessibility collapse is 0.40: alternative readings, statutory routes, and amendment remain available, so alternatives do not fully collapse. Resistance is 0.55: the expansive reading is actively contested by critics who treat the historical application as binding. The measurement series runs on one shared grid: extractiveness is highest at the founding exclusions, falls with Reconstruction and the mid-century expansion, and rises again through the recent retrenchment; the final point equals the base value.
 *
 * PERSPECTIVAL GAP:
 *   The court and the excluded seats are the same structure seen from opposite ends. From the court's seat the clause is a coordination commitment whose scope it expands case by case; from the incarcerated or excluded seat the same clause is the machinery that decides they are not similarly situated. The universal beneficiary seat sits between them: it receives a real benefit that it cannot convert into any control over scope. The reading's universalism is not refuted by this gap; it is the reading's own account of a general benefit with concentrated costs.
 *
 * DIRECTIONALITY LOGIC:
 *   Under this reading the beneficiary declarations move d. universal_human_persons and rights_claimants collect the clause's coordination benefit, so their directionality sits toward the beneficiary end, though rights_claimants pay litigation costs and land nearer the middle. historically_excluded_communities and incarcerated_persons bear the residual classifications the doctrine tolerates and cannot exit, so their d sits near the full-target end despite being nominally inside the universal beneficiary set. constitutional_court is neither a declared beneficiary nor a victim: it administers scope, so its d is not the beneficiary extreme even though nothing extracts from it. legislatures bear the constraint while holding the amendment route, which keeps them off the target end. No override is declared because the beneficiary/victim declarations already carry the asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is not atrophied: the founding problem - a legal order that classified persons and had to justify itself - is still live, so no mandatrophy resolution is declared. What has atrophied are particular exclusionary doctrines: carve-outs for incarcerated persons, non-citizens, and the poor persist by institutional inertia rather than by anyone's active defense, which is why those seats read as trapped while the court reads as agenda-setting. Keeping the coordination function and the extraction in one tangled classification prevents two errors: calling the clause pure extraction because its costs are concentrated (it does coordinate), and calling it pure coordination because its benefits are general (the costs are real).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_vs_posited_commitment,
    'Is universal equality a moral truth discoverable independently of the constitutional text, or a posited commitment whose content is fixed by institutional practice?',
    'Compare this reading''s practical conclusions against a jurisprudence that takes the text''s historical application as fixed: if the universalist conclusions can be derived without the clause, the constraint is a natural-law limit; if they depend on the clause''s authority, it is a posited commitment.',
    'If natural, the residual exclusions are enforcement failures rather than extraction and the extractiveness measure should fall toward zero; if posited, the tangled structure is the right frame and the interpretive seats carry real extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_posited_commitment, conceptual, 'Whether the equality principle''s force is natural or institutional.').

omega_variable(
    kernel_reading_localization,
    'Where is the disagreement between the readings of this kernel actually located: in the scope of the protected class, in who holds interpretive authority, or in the fixity of the historical application?',
    'Author each sibling reading as its own constraint story, compare their beneficiary/victim sets and authority groundings, and observe which structural element varies while the others hold.',
    'If the disagreement is about authority, the kernel is a judicial-supremacy question and this reading''s low threshold for judicial expansion is the contested premise; if it is about the protected class, the kernel is a personhood question and the court seat is secondary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_localization, conceptual, 'Where the kernel contest is structurally located.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the sibling readings change structurally if they were instantiated instead?',
    'Diff the three readings'' structures: protected-class scope, authority grounding, and the legitimacy threshold for judicial expansion. The restrictive reading narrows the protected class and raises the threshold; the progressive textualist keeps the universal class but relocates the agenda-setting seat toward legislatures.',
    'Under the restrictive reading the excluded seats move from victim to outside-the-scope entirely, changing their directionality from target to out-of-frame; under the progressive reading the court''s d rises toward the target end as its agenda-setting power is contested.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'How sibling readings would redistribute the structure.').

omega_variable(
    judicial_expansion_legitimacy,
    'Is low-threshold judicial expansion of equality rights a legitimate discharge of the clause or a usurpation of democratic self-government?',
    'Normative question; it can only be tested against the reading''s own premise that equality is self-evident. A reading holding that premise must explain why majoritarian procedures cannot be final authority over self-evident truths.',
    'If expansion is illegitimate, the court seat flips from agenda-setter to a captured beneficiary of the arrangement and the constraint''s character moves toward pure extraction; if legitimate, the court remains an agenda-setter and the tangled structure stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(judicial_expansion_legitimacy, preference, 'Legitimacy of countermajoritarian rights expansion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equality_clause_scope__expansive_universalist, 1776, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t1776, equality_clause_scope__expansive_universalist, theater_ratio, 1776, 0.75).
narrative_ontology:measurement(equa_tr_t1868, equality_clause_scope__expansive_universalist, theater_ratio, 1868, 0.65).
narrative_ontology:measurement(equa_tr_t1896, equality_clause_scope__expansive_universalist, theater_ratio, 1896, 0.8).
narrative_ontology:measurement(equa_tr_t1954, equality_clause_scope__expansive_universalist, theater_ratio, 1954, 0.5).
narrative_ontology:measurement(equa_tr_t1973, equality_clause_scope__expansive_universalist, theater_ratio, 1973, 0.35).
narrative_ontology:measurement(equa_tr_t2007, equality_clause_scope__expansive_universalist, theater_ratio, 2007, 0.42).
narrative_ontology:measurement(equa_tr_t2022, equality_clause_scope__expansive_universalist, theater_ratio, 2022, 0.48).
narrative_ontology:measurement(equa_tr_t2026, equality_clause_scope__expansive_universalist, theater_ratio, 2026, 0.45).

% Extraction over time
narrative_ontology:measurement(equa_be_t1776, equality_clause_scope__expansive_universalist, base_extractiveness, 1776, 0.92).
narrative_ontology:measurement(equa_be_t1868, equality_clause_scope__expansive_universalist, base_extractiveness, 1868, 0.78).
narrative_ontology:measurement(equa_be_t1896, equality_clause_scope__expansive_universalist, base_extractiveness, 1896, 0.88).
narrative_ontology:measurement(equa_be_t1954, equality_clause_scope__expansive_universalist, base_extractiveness, 1954, 0.72).
narrative_ontology:measurement(equa_be_t1973, equality_clause_scope__expansive_universalist, base_extractiveness, 1973, 0.52).
narrative_ontology:measurement(equa_be_t2007, equality_clause_scope__expansive_universalist, base_extractiveness, 2007, 0.56).
narrative_ontology:measurement(equa_be_t2022, equality_clause_scope__expansive_universalist, base_extractiveness, 2022, 0.63).
narrative_ontology:measurement(equa_be_t2026, equality_clause_scope__expansive_universalist, base_extractiveness, 2026, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t1776, equality_clause_scope__expansive_universalist, suppression_requirement, 1776, 0.85).
narrative_ontology:measurement(equa_su_t1868, equality_clause_scope__expansive_universalist, suppression_requirement, 1868, 0.7).
narrative_ontology:measurement(equa_su_t1896, equality_clause_scope__expansive_universalist, suppression_requirement, 1896, 0.8).
narrative_ontology:measurement(equa_su_t1954, equality_clause_scope__expansive_universalist, suppression_requirement, 1954, 0.65).
narrative_ontology:measurement(equa_su_t1973, equality_clause_scope__expansive_universalist, suppression_requirement, 1973, 0.4).
narrative_ontology:measurement(equa_su_t2007, equality_clause_scope__expansive_universalist, suppression_requirement, 2007, 0.45).
narrative_ontology:measurement(equa_su_t2022, equality_clause_scope__expansive_universalist, suppression_requirement, 2022, 0.5).
narrative_ontology:measurement(equa_su_t2026, equality_clause_scope__expansive_universalist, suppression_requirement, 2026, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equality_clause_scope__expansive_universalist, enforcement_mechanism).
narrative_ontology:affects_constraint(equality_clause_scope__expansive_universalist, equality_clause_scope__restrictive_originalist).
narrative_ontology:affects_constraint(equality_clause_scope__expansive_universalist, equality_clause_scope__progressive_textualist).

% DUAL FORMULATION NOTE:
% The equality_clause_scope kernel decomposes into three readings, each authored as a separate constraint with its own epsilon, beneficiary structure, and authority grounding. This story is the expansive_universalist reading and is linked to its sibling readings as a constraint family; the links record shared-kernel membership, not causal dependence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
