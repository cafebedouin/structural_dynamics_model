% ============================================================================
% CONSTRAINT STORY: second_amendment_arms_right__civic_republican_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_arms_right__civic_republican_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: second_amendment_arms_right__civic_republican_reading
 *   human_readable: Armed Citizenship as a Prerequisite of Republican Self-Governance
 *   domain: constitutional/political
 *
 * SUMMARY:
 *   The civic-republican reading holds that the arms right protects armed
 *   citizenship: the capacity of citizens to participate in self-governance
 *   requires that coercive capacity be distributed in the political body
 *   rather than monopolized by the state or dissolved into private
 *   consumption. The right is an office, not a licence, and it carries duties
 *   (training, qualification, service) together with immunities. Regulatory
 *   authority is legitimate only insofar as it serves civic participation,
 *   which constrains it differently from both a libertarian account and a
 *   state-centred one. The standing arrangement this reading assesses still
 *   contains organized militia institutions and their funding, a permanent
 *   professional military, a commercial arms sector, an administrative
 *   disqualification regime, and an interpretive apparatus that decides the
 *   right's scope. From this seat the arrangement looks like a genuine
 *   coordination structure that has been substantially captured: the civic
 *   language remains, the civic practice has thinned, and the membership
 *   boundary is enforced by status.
 *
 * KEY AGENTS:
 *   - citizen_militia_members: primary right-holder and duty-bearer (moderate/constrained) â dual beneficiary, holds the civic right while bearing service and qualification obligations
 *   - state_militia_establishments: organized institutional seat (organized/constrained) â administers the organized militia and collects the funding and statutory authority the civic tradition supplies
 *   - federal_arms_regulatory_authority: regulatory agenda-setter (institutional/constrained) â sets qualification, registration, and disqualification rules
 *   - constitutional_courts: interpretive agenda-setter (institutional/analytical) â decides the right's scope and therefore who may claim it
 *   - standing_executive_military: institutional beneficiary (institutional/constrained) â holds the coercive capacity the militia tradition was meant to disperse
 *   - arms_manufacturers: commercial beneficiary (organized/mobile) â collects from the arrangement regardless of which account of the right prevails
 *   - civically_excluded_persons: primary target (powerless/trapped) â bears the membership boundary through status disqualification
 *   - communities_bearing_armed_violence: cost-bearing target (powerless/trapped) â carries the harms of a dispersed arsenal without a voice in its distribution
 *   - civic_republican_theorists: analytical observer (analytical/analytical) â reconstructs the tradition and supplies interpretation without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_arms_right__civic_republican_reading, 0.42).
domain_priors:suppression_score(second_amendment_arms_right__civic_republican_reading, 0.48).
domain_priors:theater_ratio(second_amendment_arms_right__civic_republican_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_arms_right__civic_republican_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(second_amendment_arms_right__civic_republican_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(second_amendment_arms_right__civic_republican_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_arms_right__civic_republican_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(second_amendment_arms_right__civic_republican_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_arms_right__civic_republican_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_arms_right__civic_republican_reading, "Armed Citizenship as a Prerequisite of Republican Self-Governance").
narrative_ontology:topic_domain(second_amendment_arms_right__civic_republican_reading, "constitutional/political").

domain_priors:requires_active_enforcement(second_amendment_arms_right__civic_republican_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_arms_right__civic_republican_reading, 'bedf9c65-95fc-449a-9270-06ababae3acc').
narrative_ontology:cs_kernel_codification('bedf9c65-95fc-449a-9270-06ababae3acc', fixed_text).
narrative_ontology:cs_authority_grounding('bedf9c65-95fc-449a-9270-06ababae3acc', lineage).
narrative_ontology:cs_interpretation_layer_present('bedf9c65-95fc-449a-9270-06ababae3acc').
narrative_ontology:cs_reading_relation('bedf9c65-95fc-449a-9270-06ababae3acc', second_amendment_arms_right__individual_right_reading, influences).
narrative_ontology:cs_reading_relation('bedf9c65-95fc-449a-9270-06ababae3acc', second_amendment_arms_right__collective_right_reading, coexists_with).
narrative_ontology:cs_axiom('bedf9c65-95fc-449a-9270-06ababae3acc', foundational, armed_citizenship_prerequisite_for_self_governance).
narrative_ontology:cs_axiom_status(armed_citizenship_prerequisite_for_self_governance, holdable).
narrative_ontology:cs_axiom_grounding('bedf9c65-95fc-449a-9270-06ababae3acc', armed_citizenship_prerequisite_for_self_governance, deontological).
narrative_ontology:cs_axiom('bedf9c65-95fc-449a-9270-06ababae3acc', secondary, regulatory_authority_bounded_by_civic_participation).
narrative_ontology:cs_axiom_status(regulatory_authority_bounded_by_civic_participation, holdable).
narrative_ontology:cs_axiom_grounding('bedf9c65-95fc-449a-9270-06ababae3acc', regulatory_authority_bounded_by_civic_participation, conventional).
narrative_ontology:cs_reference_frame('bedf9c65-95fc-449a-9270-06ababae3acc', citizen_militia_republicanism).
narrative_ontology:cs_drift_state('bedf9c65-95fc-449a-9270-06ababae3acc', contemporary_professionalized_force_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bedf9c65-95fc-449a-9270-06ababae3acc', '').
narrative_ontology:cs_kernel_id(second_amendment_arms_right__civic_republican_reading, second_amendment_arms_right).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__civic_republican_reading, citizen_militia_members).
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__civic_republican_reading, state_militia_establishments).
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__civic_republican_reading, standing_executive_military).
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__civic_republican_reading, arms_manufacturers).
narrative_ontology:constraint_victim(second_amendment_arms_right__civic_republican_reading, civically_excluded_persons).
narrative_ontology:constraint_victim(second_amendment_arms_right__civic_republican_reading, communities_bearing_armed_violence).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(second_amendment_arms_right__civic_republican_reading, citizen_militia_members).
narrative_ontology:constraint_vindicates(second_amendment_arms_right__civic_republican_reading, self_governance_requires_distributed_coercive_capacity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% They are the citizens in whom the right is supposed to reside: they may keep and bear arms as members of the political community, and they owe service, training, and qualification in return. Their standing is an office rather than a private licence, and it can be lost through disqualification. Exit is not really available, since opting out means opting out of the duties of citizenship, and the organized militia is the only remaining venue in which the office is exercised at all.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, citizen_militia_members, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_arms_right__civic_republican_reading, citizen_militia_members, payer).

% The organized militia administers the training, armories, and command through which armed citizenship is still practised. It receives federal and state funding, and it is simultaneously the institution the civic tradition points to and a force whose mission is set by a professional military. Its officers have careers and budgets to protect.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, state_militia_establishments, agenda_setter,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_arms_right__civic_republican_reading, state_militia_establishments, beneficiary).

% Congress and its enforcement agency set the qualification, registration, taxation, and prohibited-person rules that determine who may lawfully bear arms. On this reading its authority is legitimate only insofar as it serves civic participation, but the machinery it administers can as easily shrink that participation, and its institutional standing grows with each rule it adds.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, federal_arms_regulatory_authority, agenda_setter,
    institutional, generational, constrained, national).

% The courts decide what the right means, and therefore who may claim it and what regulation survives. They are bound by text and precedent yet exercise genuine interpretive discretion, and their authority depends on the other seats accepting their judgments.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, constitutional_courts, agenda_setter,
    institutional, generational, analytical, national).

% The permanent professional forces concentrate the coercive capacity that the militia tradition was meant to disperse. They receive the budget, the personnel, and the strategic authority, while the civic rationale for armed citizenship survives largely as ceremony around them.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, standing_executive_military, beneficiary,
    institutional, generational, constrained, global).

% They make and sell the weapons armed citizenship requires. They collect the commercial gains whether the right is exercised as a civic duty or as private consumption, and they can move production or markets; they have no stake in which account of the right prevails.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, arms_manufacturers, beneficiary,
    organized, biographical, mobile, global).

% People disqualified from bearing arms by criminal record, adjudicated mental status, or immigration status, and historically by race and sex. They bear exclusion from the body of the armed citizenry, which for them is not a right denied but a membership denied; their exit is blocked because the disqualification is a status, not a choice.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, civically_excluded_persons, payer,
    powerless, biographical, trapped, national).

% People who live with the consequences of a dispersed private arsenal: homicide, suicide, and household accident fall unevenly on them. They are nominally members of the civic body the right protects, but they carry costs without participating in the decisions that produce them.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, communities_bearing_armed_violence, payer,
    powerless, biographical, trapped, local).

% Historians and political theorists who reconstruct the militia tradition from founding-era texts and compare it with contemporary practice. They neither collect from nor pay for the arrangement; they supply the interpretation on which the other seats rely.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__civic_republican_reading, civic_republican_theorists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_arms_right__civic_republican_reading, arms_manufacturers).
narrative_ontology:fixing_cost_class(second_amendment_arms_right__civic_republican_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes common defense through the armed citizenry rather than a standing force, and forms the civic capacities (training, discipline, mutual obligation) that self-governance requires; it also settles who belongs to the political community by settling who may bear arms.
% TRANSFER_FUNCTION: Moves coercive capacity and civic standing between the citizen body, the states' militia establishments, and the federal military; and moves the material gains of arms production to manufacturers and the administrative gains of regulation to the regulatory authority.
% ABSENT_VOICES: People excluded from armed citizenship are absent from the conversation that defines it; their objection is that a right framed as the mark of self-governance is also the machinery for deciding who is not a self-governing member. Communities bearing armed violence are similarly absent from the doctrine that decides how dispersed the arsenal should be.
% DISAPPEARANCE_RATIONALE: If the constitutional protection of armed citizenship vanished overnight, the militia institutions and their funding, the regulatory apparatus built around them, the commercial arms sector, and the constitutional doctrine would all have to reorganize; the professional military would be the only institution left holding the coercive capacity the arrangement distributed.
% FOUNDING_PROBLEM: How a republic secures itself without a standing army it must fear: the citizen-militia tradition answered by making defense a duty of the whole political body, so that the same force that repels enemies is a check on the state.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the revolutionary and founding eras corroborate the problem from outside the benefiting parties by documenting the standing-army fear in the state declarations and ratification debates; the state constitutional texts of 1776 attest it directly. Whether the problem is still live is disputed: the professional military attests that it is obsolete, civic republican scholars attest that it has only changed form, and no source attests that it has been solved.
narrative_ontology:disappearance_verdict(second_amendment_arms_right__civic_republican_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_arms_right__civic_republican_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_arms_right__civic_republican_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_arms_right__civic_republican_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_arms_right__civic_republican_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_arms_right__civic_republican_reading_tests).
:- end_tests(second_amendment_arms_right__civic_republican_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.42): the arrangement asks real duties from the citizen and returns a civic function that is only partly real, so training and qualification are genuine coordination work that doubles as a membership filter. Suppression is somewhat higher (0.48) because the disqualification regime and the regulatory machinery are backed by force and by status rather than by consent. Theatricality is high-moderate (0.46): the organized militia exists, but its civic role is set by a professional military and much of the civic language around the right is ceremonial. Accessibility collapse is low-moderate (0.38) because alternative accounts of the right and alternative institutional forms (state defense forces, universal service) remain available and discussable. Resistance is substantial (0.58) because commercial and individualist uses of the right push back against duties and qualification, and because excluded persons contest the membership boundary. The interval indexes years from 1791 to 2026 and all three series share one grid, so every metric has an authored value at every examined point; suppression rises with the growth of the regulatory state and eases slightly as that authority has been contested in litigation.
 *
 * PERSPECTIVAL GAP:
 *   From the citizen-militia seat the arrangement is a genuine office with real duties and a diminished but real civic return; from the excluded seat the same arrangement is the machinery of membership denial; from the manufacturer seat it is a demand generator that requires no civic commitment at all; from the military seat it is a ceremonial justification for capacity it already holds. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The manufacturers, the militia establishments, and the standing military sit near the beneficiary end: they collect from the arrangement (revenue, budgets, authority), and manufacturers are mobile enough to leave. The excluded and the violence-bearing communities sit near the target end: they bear the costs, are trapped by status or locality, and have no exit. Citizen-militia members are the difficult case: they are declared beneficiaries because the right is theirs, but they bear the duty and cannot exit, so the automatic derivation from beneficiary plus constrained exit would place them too near the beneficiary end; the authored override for the moderate power atom (d = 0.45) corrects that toward symmetry. The regulatory and judicial seats are agenda setters rather than beneficiaries: they administer the arrangement, and their directionality reflects the authority they exercise over the others.
 *
 * MANDATROPHY ANALYSIS:
 *   The militia's founding problem may be dead while the arrangement persists, which is exactly the mandatrophic pattern: the civic justification continues to legitimate institutions (organized militia, arms commerce, regulatory apparatus) whose functions have changed. But the classification must not overcall. The coordination function is not nothing, and the state defense forces and constitutional culture still do some of the work. Treating the arrangement as pure extraction would mislabel a real coordination function as cover; treating it as pure coordination would miss the exclusions and the commercial capture. The tangled classification keeps both parts visible, and the founding-problem status is left contested rather than dead because the corroborating sources disagree about it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Is this constraint the whole arms right, or one reading of a kernel that other readings instantiate differently?',
    'Family-level comparison: each reading is compiled as its own constraint and compared on extractiveness, beneficiary set, and seat classification.',
    'If the readings converge structurally, the kernel is under-determined at the text level and the readings are observer variants; if they diverge, each is a distinct constraint and cross-reading inference is invalid.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'This story is one reading (civic_republican_reading) of the kernel second_amendment_arms_right.').

omega_variable(
    locus_of_disagreement_right_holder,
    'Where do the readings of this kernel actually diverge: the identity of the right-holder, the scope of regulatory authority, or only the justification offered for the right?',
    'Structural diff across the three readings'' beneficiary sets, exit options, and directionality data.',
    'If the divergence is only justificatory, the readings can share one structural constraint; if it lies in right-holder identity, they are different constraints with different victim sets and different regulatory consequences.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(locus_of_disagreement_right_holder, conceptual, 'Location of the real disagreement among readings of the arms-right kernel.').

omega_variable(
    militia_atrophy_naturalness,
    'Is the decline of the citizen militia a natural consequence of military technology and scale, or a constructed outcome that benefits identifiable agents?',
    'Comparative institutional history of states with and without professionalized forces, plus analysis of who captures the budget and authority that would otherwise support militia institutions.',
    'If constructed, the arrangement is a false summit with beneficiaries and the civic justification is cover; if natural, the civic function has genuinely migrated and the arrangement is mostly transitional support for a function that no longer exists.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(militia_atrophy_naturalness, empirical, 'Whether militia decline is natural or beneficiary-driven.').

omega_variable(
    exclusion_constitutive_or_incidental,
    'Is exclusion from armed citizenship constitutive of the civic-republican ideal, or incidental to it and correctable?',
    'Historical analysis of militia membership rules alongside normative reconstruction of republican theory: whether a fully inclusive armed citizenship is coherent.',
    'If constitutive, the victims are structural to the reading and extractiveness is higher than authored; if incidental, the exclusions are a contingent policy failure rather than a feature of the ideal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_constitutive_or_incidental, conceptual, 'Whether exclusion is built into the civic-republican reading.').

omega_variable(
    training_qualification_extraction,
    'Are training and qualification requirements coordination (competence for common defense) or extraction (filters that decide membership and support the regulatory apparatus)?',
    'Comparison of outcomes across jurisdictions with different qualification regimes: whether requirements track competence or track exclusion.',
    'Shifts the extractiveness of the arrangement and the directionality of the citizen seat; a purely extractive finding would move the regulatory authority toward the target end for citizens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(training_qualification_extraction, empirical, 'Whether qualification requirements coordinate or extract.').

omega_variable(
    regulatory_authority_bound,
    'How much regulatory authority does a civic-participation norm actually leave, compared with a libertarian or a state-centered reading?',
    'Doctrinal analysis of what regulation a civic-participation standard would permit: registration, training mandates, storage rules, insurance.',
    'Determines whether this reading supports substantial regulation, and therefore whether the regulatory seat is a constrained administrator or an effective beneficiary of the reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regulatory_authority_bound, conceptual, 'The regulatory space left by the civic-participation norm.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_arms_right__civic_republican_reading, 0, 235).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t0, second_amendment_arms_right__civic_republican_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(seco_tr_t40, second_amendment_arms_right__civic_republican_reading, theater_ratio, 40, 0.22).
narrative_ontology:measurement(seco_tr_t80, second_amendment_arms_right__civic_republican_reading, theater_ratio, 80, 0.3).
narrative_ontology:measurement(seco_tr_t120, second_amendment_arms_right__civic_republican_reading, theater_ratio, 120, 0.38).
narrative_ontology:measurement(seco_tr_t160, second_amendment_arms_right__civic_republican_reading, theater_ratio, 160, 0.44).
narrative_ontology:measurement(seco_tr_t200, second_amendment_arms_right__civic_republican_reading, theater_ratio, 200, 0.48).
narrative_ontology:measurement(seco_tr_t235, second_amendment_arms_right__civic_republican_reading, theater_ratio, 235, 0.46).

% Extraction over time
narrative_ontology:measurement(seco_be_t0, second_amendment_arms_right__civic_republican_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(seco_be_t40, second_amendment_arms_right__civic_republican_reading, base_extractiveness, 40, 0.31).
narrative_ontology:measurement(seco_be_t80, second_amendment_arms_right__civic_republican_reading, base_extractiveness, 80, 0.36).
narrative_ontology:measurement(seco_be_t120, second_amendment_arms_right__civic_republican_reading, base_extractiveness, 120, 0.4).
narrative_ontology:measurement(seco_be_t160, second_amendment_arms_right__civic_republican_reading, base_extractiveness, 160, 0.43).
narrative_ontology:measurement(seco_be_t200, second_amendment_arms_right__civic_republican_reading, base_extractiveness, 200, 0.44).
narrative_ontology:measurement(seco_be_t235, second_amendment_arms_right__civic_republican_reading, base_extractiveness, 235, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t0, second_amendment_arms_right__civic_republican_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(seco_su_t40, second_amendment_arms_right__civic_republican_reading, suppression_requirement, 40, 0.3).
narrative_ontology:measurement(seco_su_t80, second_amendment_arms_right__civic_republican_reading, suppression_requirement, 80, 0.38).
narrative_ontology:measurement(seco_su_t120, second_amendment_arms_right__civic_republican_reading, suppression_requirement, 120, 0.44).
narrative_ontology:measurement(seco_su_t160, second_amendment_arms_right__civic_republican_reading, suppression_requirement, 160, 0.5).
narrative_ontology:measurement(seco_su_t200, second_amendment_arms_right__civic_republican_reading, suppression_requirement, 200, 0.52).
narrative_ontology:measurement(seco_su_t235, second_amendment_arms_right__civic_republican_reading, suppression_requirement, 235, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_arms_right__civic_republican_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_arms_right__civic_republican_reading, second_amendment_arms_right__individual_right_reading).
narrative_ontology:affects_constraint(second_amendment_arms_right__civic_republican_reading, second_amendment_arms_right__collective_right_reading).

% DUAL FORMULATION NOTE:
% The arms right decomposes into structurally distinct readings of one kernel. This story is the civic-republican member of the family: it locates the right in armed citizenship, while the sibling readings locate it in pre-political individual liberty and in state militia authority. Their extractiveness, beneficiary sets, and seat classifications differ, so they are separate constraints linked for contamination propagation rather than one constraint viewed from several angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(second_amendment_arms_right__civic_republican_reading, moderate, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
