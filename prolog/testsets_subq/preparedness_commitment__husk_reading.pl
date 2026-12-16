% ============================================================================
% CONSTRAINT STORY: preparedness_commitment__husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_commitment__husk_reading, []).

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
 *   constraint_id: preparedness_commitment__husk_reading
 *   human_readable: Preparedness as Memorial Performance (husk reading of the preparedness commitment)
 *   domain: disaster_preparedness/institutional_memory/commitment_systems
 *
 * SUMMARY:
 *   This story is the husk reading of the preparedness commitment: the
 *   standing arrangement of drills, exercises, accreditation, after-action
 *   reports, and public-awareness campaigns that constitutes institutional
 *   disaster preparedness. On this reading the arrangement preserves the
 *   forms of past lessons while failing to transfer operational competence:
 *   exercises are scripted against the institution's own procedures,
 *   evaluation rewards documented compliance, and the real adaptive test
 *   arrives only in a novel event, where rehearsed routines fail. The story
 *   does not deny a coordination residue (shared incident-command vocabulary,
 *   mutual-aid commitments, statutory authority); it locates the extraction
 *   in the conversion of public budget, responder time, and political
 *   legitimacy into institutional mandate while risk remains with hazard-zone
 *   communities. The claim and the metrics are authored independently: the
 *   claim is tangled_rope (hybrid coordination/extraction) while the authored
 *   metrics describe high theater and substantial extraction, which the
 *   engine may compute as a more extractive type per seat.
 *
 * KEY AGENTS:
 *   - emergency_management_agency: agenda setter and partial beneficiary (institutional power / constrained exit) - administers the drill cycle and renews its mandate through it
 *   - preparedness_consulting_firms: beneficiary (organized power / mobile exit) - paid to design and certify the exercises
 *   - elected_officials: beneficiary (powerful power / mobile exit) - claim credit while operational accountability is assigned downward
 *   - drill_accreditation_bodies: agenda setter (organized power / constrained exit) - maintain the standards that certify form
 *   - frontline_responders: payer (moderate power / constrained exit) - drill on their own time, face the real event, bear career risk for dissent
 *   - local_communities_in_hazard_zones: payer and excluded (powerless power / trapped exit) - carry the physical risk the performance does not reduce
 *   - dissenting_practitioners: excluded (moderate power / constrained exit) - document the transfer gap without standards authority
 *   - hazard_risk_researchers: analytical observer (analytical power / analytical exit) - study the gap without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_commitment__husk_reading, 0.62).
domain_priors:suppression_score(preparedness_commitment__husk_reading, 0.55).
domain_priors:theater_ratio(preparedness_commitment__husk_reading, 0.72).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_commitment__husk_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(preparedness_commitment__husk_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(preparedness_commitment__husk_reading, theater_ratio, 0.72).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_commitment__husk_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(preparedness_commitment__husk_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_commitment__husk_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_commitment__husk_reading, "Preparedness as Memorial Performance (husk reading of the preparedness commitment)").
narrative_ontology:topic_domain(preparedness_commitment__husk_reading, "disaster_preparedness/institutional_memory/commitment_systems").

domain_priors:requires_active_enforcement(preparedness_commitment__husk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_commitment__husk_reading, '549acb34-af4e-4165-bcec-37822e4737da').
narrative_ontology:cs_kernel_codification('549acb34-af4e-4165-bcec-37822e4737da', formalized).
narrative_ontology:cs_authority_grounding('549acb34-af4e-4165-bcec-37822e4737da', extraction).
narrative_ontology:cs_interpretation_layer_present('549acb34-af4e-4165-bcec-37822e4737da').
narrative_ontology:cs_reading_relation('549acb34-af4e-4165-bcec-37822e4737da', preparedness_commitment__competence_reading, influences).
narrative_ontology:cs_reading_relation('549acb34-af4e-4165-bcec-37822e4737da', preparedness_commitment__hybrid_reading, coexists_with).
narrative_ontology:cs_axiom('549acb34-af4e-4165-bcec-37822e4737da', foundational, retention_without_transfer_is_memorial).
narrative_ontology:cs_axiom_status(retention_without_transfer_is_memorial, holdable).
narrative_ontology:cs_axiom_grounding('549acb34-af4e-4165-bcec-37822e4737da', retention_without_transfer_is_memorial, empirically_contingent).
narrative_ontology:cs_axiom('549acb34-af4e-4165-bcec-37822e4737da', secondary, compliance_selects_for_legibility_over_capacity).
narrative_ontology:cs_axiom_status(compliance_selects_for_legibility_over_capacity, holdable).
narrative_ontology:cs_axiom_grounding('549acb34-af4e-4165-bcec-37822e4737da', compliance_selects_for_legibility_over_capacity, instrumental).
narrative_ontology:cs_reference_frame('549acb34-af4e-4165-bcec-37822e4737da', memorial_retention_framework).
narrative_ontology:cs_drift_state('549acb34-af4e-4165-bcec-37822e4737da', post_novel_hazard_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('549acb34-af4e-4165-bcec-37822e4737da', '').
narrative_ontology:cs_kernel_id(preparedness_commitment__husk_reading, preparedness_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_commitment__husk_reading, emergency_management_agency).
narrative_ontology:constraint_beneficiary(preparedness_commitment__husk_reading, preparedness_consulting_firms).
narrative_ontology:constraint_beneficiary(preparedness_commitment__husk_reading, elected_officials).
narrative_ontology:constraint_victim(preparedness_commitment__husk_reading, frontline_responders).
narrative_ontology:constraint_victim(preparedness_commitment__husk_reading, local_communities_in_hazard_zones).
narrative_ontology:constraint_vindicates(preparedness_commitment__husk_reading, incident_command_interoperability).
narrative_ontology:constraint_vindicates(preparedness_commitment__husk_reading, statutory_due_diligence_through_documentation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the drill calendar, standards, grant conditions, and after-action reporting for the preparedness system. Its budget and mandate are renewed by visible program activity, and it is the seat that both writes the exercise script and evaluates the response to it. It cannot exit the mandate; it can only keep demonstrating compliance or absorb the blame when the next novel event exceeds the script.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, emergency_management_agency, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(preparedness_commitment__husk_reading, emergency_management_agency, beneficiary).

% Design and deliver tabletop exercises, certification packages, training curricula, and after-action templates under contract. Revenue tracks the compliance cycle rather than any measured change in response capability, and their staff can move to other clients or sectors if the cycle turns. They are the clearest recipients of preparedness spending that is not itself exposed to disaster risk.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, preparedness_consulting_firms, beneficiary,
    organized, biographical, mobile, national).

% Point to funded drills, accreditation, and public-awareness campaigns as evidence of preparedness. They set budgets and hold oversight, but responsibility for operational failure is routinely assigned downward to agencies and responders. Their horizon is the election cycle, and they can leave office without carrying the consequences of the arrangement.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, elected_officials, beneficiary,
    powerful, immediate, mobile, national).

% Maintain the standards against which exercises and jurisdictions are certified. Their authority rests on the standards being operationally meaningful, so their own standing is bound to the exercise format they audit. They are peers of the agency rather than its subordinate, and they can tighten documentation requirements without ever testing an unscripted response.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, drill_accreditation_bodies, agenda_setter,
    organized, generational, constrained, national).

% Fire, EMS, public-health, and emergency staff who attend mandatory drills on top of shifts, then face the actual event with the equipment and staffing the drill did not require. Their operational judgment is solicited in after-action reviews but rarely changes the next script. Leaving the profession is the only real exit, and dissent carries career risk.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, frontline_responders, payer,
    moderate, biographical, constrained, regional).

% Residents of flood, fire, and industrial-exposure areas who are told, through drills and public campaigns, that the system is ready. They bear the physical risk that the exercises do not reduce, and relocation is rarely available. Community input exists as consultation, not as authority over exercise design.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, local_communities_in_hazard_zones, payer,
    powerless, immediate, trapped, local).
narrative_ontology:stakeholder_secondary_role(preparedness_commitment__husk_reading, local_communities_in_hazard_zones, excluded).

% Responders, researchers, and local emergency managers who argue that scripted exercises do not transfer to novel events. They are heard in after-action sessions but not in standards-setting; their funding is discretionary, and public criticism of the exercise cycle can end a career. Some have left public service while continuing to document the gap.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, dissenting_practitioners, excluded,
    moderate, biographical, constrained, regional).

% Study the relationship between exercise compliance and performance in real events, and document cases where rehearsed jurisdictions did worse under novel conditions. They neither collect from the arrangement nor pay its costs directly; their findings are cited by both the agency and its critics and are rarely decisive for the drill calendar.
narrative_ontology:constraint_stakeholder(preparedness_commitment__husk_reading, hazard_risk_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_commitment__husk_reading, emergency_management_agency).
narrative_ontology:fixing_cost_class(preparedness_commitment__husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared incident-command vocabulary, statutory response authority, mutual-aid commitments, and a common exercise calendar so that otherwise independent agencies can act together in the recurrent hazard classes they have already seen.
% TRANSFER_FUNCTION: Moves public budget, off-shift responder time, and political legitimacy toward the preparedness apparatus (agency mandate, accreditation, contracts), and moves residual risk outward onto hazard-zone communities that are told the system is ready.
% ABSENT_VOICES: Hazard-zone residents, disaster survivors, and dissenting responders would argue that the drills rehearse the institution's own script rather than the failure modes of the actual hazard. They are present only as consulted parties in after-action reviews; standards-setting, exercise design, and budget authority remain with the agency and the accreditation bodies.
% DISAPPEARANCE_RATIONALE: The agency and political officials attest that losing the preparedness commitment would leave jurisdictions without coordination, mutual aid, or legal authority in the next event. Critics counter that most of what would vanish is ceremonial, that routine incident command is maintained by professional practice rather than by drill compliance, and that freed resources would build more capability. The parties disagree because they measure different parts of the arrangement: the interoperability residue is load-bearing, the memorial performance is not.
% FOUNDING_PROBLEM: Large disasters are rare, high-consequence, and exceed any single jurisdiction's capacity, so the lessons of past failures must be preserved across generations and interagency response must be rehearsed before the event rather than improvised during it.
% FOUNDING_PROBLEM_CORROBORATION: Professional responder associations, disaster historians, and independent risk researchers attest outside the benefiting parties that the underlying problem persists, since each novel event re-exposes coordination gaps. The agency attests it from the benefiting seat; dissenting practitioners attest it while disputing whether the arrangement addresses it, noting that the same gaps recur in after-action reports across decades.
narrative_ontology:disappearance_verdict(preparedness_commitment__husk_reading, contested).
narrative_ontology:founding_problem_status(preparedness_commitment__husk_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_commitment__husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_commitment__husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_commitment__husk_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_commitment__husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(preparedness_commitment__husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(preparedness_commitment__husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: the arrangement consumes public budget, off-shift responder labor, and institutional legitimacy, and the consumption is not proportional to demonstrated capability gain; it is bounded well below 1.0 because the routine-incident coordination it houses is real and would have to be replaced. Suppression 0.55: coercion is present but indirect - accreditation requirements, grant conditions, liability exposure, and career penalties for public dissent; it is not higher because participation is also sustained by professional identity (see suppression_mechanism_ambiguity). Theater 0.72: exercise design, evaluation, and after-action formats are scripted against the institution's own procedures, so most activity reproduces the script rather than testing it; the ratio is below 1.0 because mutual-aid coordination and occasional unscripted scenarios do surface real gaps. Accessibility collapse 0.45: alternatives (unscripted training, community-based preparedness, professional-judgment models) exist and are sometimes funded, but the certification regime makes them hard to sustain as the dominant mode. Resistance 0.40: responders, researchers, and some local managers push back, but the resistance is dispersed and career-risky relative to the institution. The measurement series share one grid (0,4,8,12,16,20,24) so every metric is authored at every examined time point; suppression_requirement is tracked because the story's dynamic is compliance hardening after each novel-event failure, not a static enforcement picture.
 *
 * PERSPECTIVAL GAP:
 *   From the agency seat the arrangement is a coordination system it maintains under statutory constraint, and the drill cycle is the only auditable way to demonstrate readiness to a legislature that funds it; the agency's own view is closer to symmetric. From the responder seat the same structure consumes off-shift time and discounts operational knowledge, and from the community seat it delivers assurance without capability while the physical risk stays local. The consulting firms and elected officials sit near the beneficiary end with little exposure to the failure mode. The engine should compute the agency's seat as partly captured rather than fully beneficiary (see the directionality override), and the community seat as the most target-like.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the emergency-management agency (mandate and budget), the preparedness consulting firms (contract revenue), and elected officials (credit without accountability). Victims: frontline responders (labor, discounted judgment, career risk) and hazard-zone communities (physical risk and false assurance). The agency is declared a beneficiary because it collects mandate and budget, but its exit is constrained and it absorbs blame for failures it does not fully control, so the derived d (around 0.15, near-full beneficiary) understates its exposure; the institutional override sets d=0.30. Responders and communities have constrained or trapped exits, which pushes their d toward 1.0; the communities are trapped and powerless, so they sit nearest the full-target end. The consulting firms are mobile and insulated, so they sit nearest the beneficiary end without an override.
 *
 * MANDATROPHY ANALYSIS:
 *   The preparedness mandate has not disappeared; its operational function has atrophied at the adaptive frontier while its certifying function has grown. That could be mislabeled as pure snare (the coordination story is cover) or as genuine rope (the drills do coordinate). The story claims tangled_rope because both are true: a real coordination residue (incident command, mutual aid, statutory authority for recurring events) coexists with asymmetric extraction (budget, labor, and risk transfer) that requires active enforcement through accreditation and grant conditions. It is not claimed as piton because the extraction is captured: the consulting industry and the agency's mandate are concentrated beneficiaries, not diffuse inertia. R5: the founding problem is live while the disappearance verdict is contested, so no dead-mandate capture flag is warranted; the dispute is over which parts would rearrange.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This story instantiates husk_reading of the preparedness_commitment kernel; what structural element separates it from competence_reading and hybrid_reading, and would a sibling reading change the classification?',
    'Author the sibling readings as separate epsilon-invariant stories over the same referent and compare their structural data: competence_reading would declare responder communities as net beneficiaries with low extraction; hybrid_reading would split the arrangement into a stabilizing memorial layer and a functional competence layer. Comparative measurement of novel-event performance against drill compliance discriminates between them.',
    'If competence_reading is correct, extractiveness should fall toward rope-level and theater_ratio toward 0.3; if hybrid_reading is correct, the memorial layer is stabilizing rather than substituting and the extraction is confined to the certification layer; if husk_reading is correct, the extraction is intrinsic to the form-compliance cycle and the D5 break appears as competence collapse under novel stress.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel-reading under-determination: husk vs. competence vs. hybrid readings of the preparedness commitment.').

omega_variable(
    rehearsal_transfer_gap,
    'What is the actual transfer from scripted exercise compliance to performance in novel events?',
    'Outcome studies correlating drill participation with response metrics in unanticipated events, plus natural experiments from jurisdictions that replaced scripted exercises with unscripted ones.',
    'High transfer would refute the husk reading''s foundational axiom (retention_without_transfer_is_memorial) and push the arrangement toward rope; near-zero transfer would confirm that compliance measures legibility rather than capacity and support the husk classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rehearsal_transfer_gap, empirical, 'Whether rehearsed routines transfer to novel-stress performance.').

omega_variable(
    memorial_operational_separability,
    'Are the memorial/identity functions of preparedness routines separable from their operational protocol functions?',
    'Compare jurisdictions that separated commemoration and public education from operational training against those that fused them in a single exercise cycle; observe whether identity maintenance survives without the certification apparatus.',
    'If separable, the hybrid reading''s layered architecture is real and reform can keep the stabilizing memorial layer while rebuilding competence; if inseparable, the extraction rides on the coordination itself and the husk reading''s diagnosis is structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(memorial_operational_separability, conceptual, 'Whether memorial stabilization can be retained without the competence-claiming certification regime.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the compliance measured here sustained by structural coercion (mandates, grant conditions, career penalties) or internalized professional identity (drills as what a good responder does)?',
    'Post-removal trajectory: observe drill participation and dissent in jurisdictions that lifted mandates or changed grant conditions. If participation persists after removal, the mechanism is substantially internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and exit does not reduce participation; if structural, suppression drops with the mandates and the arrangement is more contingent than it appears.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized suppression mechanism in preparedness compliance.').

omega_variable(
    gain_capture_locus,
    'Do the arrangement''s gains accrue primarily to the administering agency (mandate and budget) or to the contract and certification industry (revenue)?',
    'Budget-incidence analysis tracing preparedness appropriations through agency overhead, contracts, and certification fees, with comparison across jurisdictions that use different contracting regimes.',
    'If the industry captures the gains, the arrangement is maintained by a mobile beneficiary and fixing_cost falls because the industry can be replaced; if the agency captures them, the agenda setter is itself captured and fixing_cost is prohibitive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_capture_locus, empirical, 'Locus of gain capture: agency mandate vs. contract industry.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_commitment__husk_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_commitment__husk_reading, theater_ratio, 0, 0.35).
narrative_ontology:measurement(prep_tr_t4, preparedness_commitment__husk_reading, theater_ratio, 4, 0.42).
narrative_ontology:measurement(prep_tr_t8, preparedness_commitment__husk_reading, theater_ratio, 8, 0.5).
narrative_ontology:measurement(prep_tr_t12, preparedness_commitment__husk_reading, theater_ratio, 12, 0.58).
narrative_ontology:measurement(prep_tr_t16, preparedness_commitment__husk_reading, theater_ratio, 16, 0.64).
narrative_ontology:measurement(prep_tr_t20, preparedness_commitment__husk_reading, theater_ratio, 20, 0.69).
narrative_ontology:measurement(prep_tr_t24, preparedness_commitment__husk_reading, theater_ratio, 24, 0.72).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_commitment__husk_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(prep_be_t4, preparedness_commitment__husk_reading, base_extractiveness, 4, 0.44).
narrative_ontology:measurement(prep_be_t8, preparedness_commitment__husk_reading, base_extractiveness, 8, 0.5).
narrative_ontology:measurement(prep_be_t12, preparedness_commitment__husk_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(prep_be_t16, preparedness_commitment__husk_reading, base_extractiveness, 16, 0.58).
narrative_ontology:measurement(prep_be_t20, preparedness_commitment__husk_reading, base_extractiveness, 20, 0.6).
narrative_ontology:measurement(prep_be_t24, preparedness_commitment__husk_reading, base_extractiveness, 24, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_commitment__husk_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(prep_su_t4, preparedness_commitment__husk_reading, suppression_requirement, 4, 0.36).
narrative_ontology:measurement(prep_su_t8, preparedness_commitment__husk_reading, suppression_requirement, 8, 0.42).
narrative_ontology:measurement(prep_su_t12, preparedness_commitment__husk_reading, suppression_requirement, 12, 0.47).
narrative_ontology:measurement(prep_su_t16, preparedness_commitment__husk_reading, suppression_requirement, 16, 0.5).
narrative_ontology:measurement(prep_su_t20, preparedness_commitment__husk_reading, suppression_requirement, 20, 0.53).
narrative_ontology:measurement(prep_su_t24, preparedness_commitment__husk_reading, suppression_requirement, 24, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_commitment__husk_reading, identity_coordination).
narrative_ontology:affects_constraint(preparedness_commitment__husk_reading, preparedness_commitment__competence_reading).
narrative_ontology:affects_constraint(preparedness_commitment__husk_reading, preparedness_commitment__hybrid_reading).

% DUAL FORMULATION NOTE:
% The preparedness commitment decomposes into three readings of one kernel: competence_reading (rehearsal maintains operational capacity), husk_reading (this story: rehearsal is memorial performance without competence transfer), and hybrid_reading (memorial elements stabilize commitment while competence elements maintain function). They share a kernel and a referent but differ in epsilon: the husk reading assesses the standing arrangement's adaptive capacity as low and its extraction as substantial, while the competence reading would assess the same arrangement as low-extraction genuine coordination. Each reading is a separate epsilon-invariant constraint, linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(preparedness_commitment__husk_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
