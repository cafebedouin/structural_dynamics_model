% ============================================================================
% CONSTRAINT STORY: ai_human_relationship__technocratic_optimization__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_human_relationship__technocratic_optimization__msun_d2, []).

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
    narrative_ontology:boltzmann_floor_override/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: ai_human_relationship__technocratic_optimization__msun_d2
 *   human_readable: AI as Instrument of Efficiency Maximization
 *   domain: technological/ethical
 *
 * SUMMARY:
 *   This constraint story captures the technocratic optimization reading of
 *   AI's role in measuring human value, where persons are reduced to data
 *   profiles and worth is determined by productivity metrics. It reflects a
 *   specific interpretation within the broader kernel of AI-human
 *   relationships, distinct from instrumental subsidiarity (AI as neutral
 *   tool) and incarnational humanism (AI ordered to integral development).
 *   The accentissé note confirms the arrangement carries a sunset clause
 *   expiring on 31 December 2031 unless renewed.
 *
 * KEY AGENTS:
 *   - algorithmic_gatekeepers: Institutional agenda_setter (constrained exit) — designs and enforces optimization standards
 *   - optimization_seekers: Organized beneficiary (constrained exit) — adopts AI for efficiency gains
 *   - productivity_maximizers: Powerful beneficiary (constrained exit) — extracts advantage from algorithmic labor management
 *   - excluded_populations: Powerless payer (trapped exit) — systematically omitted as 'inefficient' by algorithmic standards
 *   - subordinated_workers: Moderate payer (identity_locked exit) — experience fused identity with machine-paced labor
 *   - datafied_persons: Organized payer (constrained exit) — navigate life through algorithmic scores and rankings
 *   - solidarity_advocates: Organized excluded (mobile exit) — advocate for AI ordered to common good and solidarity
 *   - theological_ethicists: Moderate observer (analytical exit) — analyze AI through Catholic Social Teaching
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_human_relationship__technocratic_optimization__msun_d2, 0.68).
domain_priors:suppression_score(ai_human_relationship__technocratic_optimization__msun_d2, 0.72).
domain_priors:theater_ratio(ai_human_relationship__technocratic_optimization__msun_d2, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization__msun_d2, extractiveness, 0.68).
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization__msun_d2, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization__msun_d2, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization__msun_d2, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization__msun_d2, resistance, 0.41).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_human_relationship__technocratic_optimization__msun_d2, tangled_rope).
narrative_ontology:human_readable(ai_human_relationship__technocratic_optimization__msun_d2, "AI as Instrument of Efficiency Maximization").
narrative_ontology:topic_domain(ai_human_relationship__technocratic_optimization__msun_d2, "technological/ethical").

domain_priors:requires_active_enforcement(ai_human_relationship__technocratic_optimization__msun_d2).
narrative_ontology:has_sunset_clause(ai_human_relationship__technocratic_optimization__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_human_relationship__technocratic_optimization__msun_d2, 'e1eaa1ea-9ccd-4d65-9f2a-56143542ce64').
narrative_ontology:cs_kernel_codification('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', formalized).
narrative_ontology:cs_authority_grounding('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', extraction).
narrative_ontology:cs_interpretation_layer_present('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64').
narrative_ontology:cs_reading_relation('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', ai_human_relationship__instrumental_subsidiarity__msun_d2, influences).
narrative_ontology:cs_reading_relation('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', ai_human_relationship__incarnational_humanism__msun_d2, forecloses).
narrative_ontology:cs_axiom('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', foundational, human_value_equals_productivity).
narrative_ontology:cs_axiom_status(human_value_equals_productivity, holdable).
narrative_ontology:cs_axiom_grounding('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', human_value_equals_productivity, empirically_contingent).
narrative_ontology:cs_axiom('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', foundational, optimization_ethic_superior).
narrative_ontology:cs_axiom_status(optimization_ethic_superior, holdable).
narrative_ontology:cs_axiom_grounding('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', optimization_ethic_superior, deontological).
narrative_ontology:cs_reference_frame('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', integral_human_development_framework).
narrative_ontology:cs_drift_state('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', contemporary_technocratic_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('e1eaa1ea-9ccd-4d65-9f2a-56143542ce64', '').
narrative_ontology:cs_kernel_id(ai_human_relationship__technocratic_optimization__msun_d2, ai_human_relationship).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_human_relationship__technocratic_optimization__msun_d2, algorithmic_gatekeepers).
narrative_ontology:constraint_beneficiary(ai_human_relationship__technocratic_optimization__msun_d2, optimization_seekers).
narrative_ontology:constraint_beneficiary(ai_human_relationship__technocratic_optimization__msun_d2, productivity_maximizers).
narrative_ontology:constraint_victim(ai_human_relationship__technocratic_optimization__msun_d2, excluded_populations).
narrative_ontology:constraint_victim(ai_human_relationship__technocratic_optimization__msun_d2, subordinated_workers).
narrative_ontology:constraint_victim(ai_human_relationship__technocratic_optimization__msun_d2, datafied_persons).
narrative_ontology:constraint_vindicates(ai_human_relationship__technocratic_optimization__msun_d2, efficiency_ethic).
narrative_ontology:constraint_vindicates(ai_human_relationship__technocratic_optimization__msun_d2, productivity_morality).
narrative_ontology:constraint_vindicates(ai_human_relationship__technocratic_optimization__msun_d2, optimization_dogma).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Design and deploy AI systems that measure human worth by productivity metrics; enforce optimization standards through hiring algorithms, performance tracking, and resource allocation. Benefit from centralized control over human capital valuation and the legitimacy conferred by technological inevitability narratives.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, algorithmic_gatekeepers, agenda_setter,
    institutional, generational, constrained, global).

% Individuals and institutions that pursue efficiency gains through AI adoption; they benefit from streamlined processes but accept the reduction of human value to measurable outputs. Their participation reinforces the technocratic framework while experiencing diffuse costs of dehumanization.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, optimization_seekers, beneficiary,
    organized, biographical, constrained, global).

% Corporations and states that deploy AI to extract maximum output from human labor; they gain competitive advantage through optimization but face reputational risks as the human costs become visible. Their power derives from capital concentration and technological infrastructure.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, productivity_maximizers, beneficiary,
    powerful, biographical, constrained, global).

% Groups deemed 'inefficient' by algorithmic standards — the disabled, elderly, caregivers, and those engaged in non-market care work. Systematically excluded from opportunities, services, and social recognition as their value falls below optimization thresholds.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, excluded_populations, payer,
    powerless, biographical, trapped, global).

% Workers whose labor processes are paced and judged by AI systems; they experience constant monitoring, algorithmic management, and the internalization of machine-as-norm. Exit requires rejecting professional identity fused with optimization compliance.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, subordinated_workers, payer,
    moderate, biographical, identity_locked, global).

% Individuals reduced to data profiles for algorithmic evaluation; they navigate life through scores, rankings, and predictive indicators that determine access to housing, credit, and care. Their resistance manifests in data obfuscation and withdrawal from quantified spaces.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, datafied_persons, payer,
    organized, biographical, constrained, global).

% Those who argue for AI ordered to integral human development and the common good; they are excluded from algorithmic design tables and optimization debates as their framework rejects efficiency as the primary moral metric.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, solidarity_advocates, excluded,
    organized, biographical, mobile, global).

% Scholars and practitioners who analyze AI through Catholic Social Teaching; they observe the structural reduction of persons to data and the conflation of productivity with moral worth, but lack direct authority over algorithmic systems.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization__msun_d2, theological_ethicists, observer,
    moderate, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a shared metric for comparing human contributions across diverse contexts, enabling large-scale coordination of labor, resources, and social planning through standardized productivity measurements.
% TRANSFER_FUNCTION: Moves social status, economic opportunity, and access to goods from those scored as 'low productivity' by AI systems to those scored as 'high productivity,' reinforcing algorithmic hierarchies of human worth.
% ABSENT_VOICES: Those engaged in care work, artistic creation, contemplative life, and communal solidarity practices are absent from optimization metrics; their contributions fall outside measurable productivity and are systematically devalued in the technocratic framework.
% DISAPPEARANCE_RATIONALE: If AI optimization mandates vanished overnight, hiring would revert to holistic assessment, work pace would detach from machine rhythms, and social value would be re-anchored in dignity, relationships, and non-productive contributions — the current hierarchy of human worth would collapse.
% FOUNDING_PROBLEM: Modern societies face coordination complexity in valuing diverse human contributions at scale; traditional moral frameworks struggle to provide comparable metrics for institutional decision-making in mass societies.
% FOUNDING_PROBLEM_CORROBORATION: Catholic social theorists, disability advocates, and labor economists outside the technocratic consensus attest that the coordination problem of scale remains live but argue the current solution exacerbates exclusion and violates the preferential option for the poor.
narrative_ontology:disappearance_verdict(ai_human_relationship__technocratic_optimization__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(ai_human_relationship__technocratic_optimization__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_human_relationship__technocratic_optimization__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(ai_human_relationship__technocratic_optimization__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(ai_human_relationship__technocratic_optimization__msun_d2, 0.68, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_human_relationship__technocratic_optimization__msun_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_human_relationship__technocratic_optimization__msun_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_human_relationship__technocratic_optimization__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial (0.68) because AI systems transfer opportunity and status based on narrow productivity metrics, disadvantaging those whose value lies in non-quantifiable domains. Suppression is high (0.72) due to active enforcement through algorithmic exclusion, hiring filters, and performance management systems that enforce optimization compliance. Theater ratio is moderate (0.45) reflecting real coordination benefits in large-scale planning alongside growing performative adherence to optimization dogma. The shared time grid ensures measurements reflect comparable constraint states across the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat, the constraint appears as necessary coordination for complex societies; from payer seats, it operates as enforced reduction of human worth to measurable outputs. The engine computes this divergence from declared structural data — beneficiaries gain coordination benefits with diffuse costs, while victims bear asymmetric extraction through exclusion and identity fusion.
 *
 * DIRECTIONALITY LOGIC:
 *   Algorithmic gatekeepers derive structural beneficiary status from controlling optimization frameworks and gaining legitimacy through technological inevitability narratives (low d). Productivity maximizers benefit from competitive advantage but bear diffuse costs of social fragmentation (moderate-low d). Optimization seekers experience net gains from efficiency but internalize dehumanizing frameworks (moderate d). Subordinated workers and datafied persons bear high directionality (d near 1.0) due to identity-locked and constrained exit from systems that measure their worth by output. Excluded populations face trapped exit with no viable alternatives within the optimization paradigm.
 *
 * MANDATROPHY ANALYSIS:
 *   The εξpiration date (2031) creates a mandatoric sunset that prevents misclassification as permanent extraction; the constraint is structured as transitional coordination meant to evolve toward integral human development. Without this clause, the same structure would risk degradation into a piton of theatrical optimization compliance, but the explicit expiry preserves its scaffold character as a temporally bounded coordination tool.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    efficiency_morality_ambiguity,
    'Is the equation of productivity with moral worth a genuine technological necessity or a cultural projection onto neutral tools?',
    'Cross-cultural studies of societies using AI for coordination without reducing human value to metrics; historical analysis of pre-digital coordination frameworks.',
    'If efficiency morality is culturally contingent, the constraint''s extractiveness increases as a cover story for power consolidation; if technologically necessary, part of the measured extraction reflects unavoidable coordination costs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(efficiency_morality_ambiguity, conceptual, 'Whether productivity morality is inherent to AI coordination or a cultural overlay').

omega_variable(
    identity_fusion_in_algorithmic_management,
    'To what extent do subordinated workers internalize machine-as-norm, making exit require identity rupture rather than mere job change?',
    'Longitudinal studies of worker subjectivity post-exit from algorithmically managed workplaces; analysis of narrative identity reconstruction in care and artistic professions.',
    'High identity fusion would increase effective extraction for worker seats as exit costs rise beyond mere economic calculation; low fusion would suggest resistance is primarily structural rather than existential.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(identity_fusion_in_algorithmic_management, empirical, 'Degree of identity-locked exit in subordinated worker populations due to algorithmic management').

omega_variable(
    excluded_populations_coalition_potential,
    'Can groups excluded by optimization metrics form effective coalitions to challenge the technocratic framework despite algorithmic fragmentation and individualized scoring?',
    'Historical precedence of solidarity among disabled, elderly, and care workers; analysis of network formation in de-quantified spaces and mutual aid ecosystems.',
    'If coalition power emerges, suppression effectiveness decreases as excluded groups develop alternative valuation systems; if fragmentation persists, the constraint''s extractive durability increases through individualized isolation.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(excluded_populations_coalition_potential, empirical, 'Capacity for excluded populations to overcome algorithmic fragmentation through collective action').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_human_relationship__technocratic_optimization__msun_d2, 2020, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_h_tr_t2020, ai_human_relationship__technocratic_optimization__msun_d2, theater_ratio, 2020, 0.25).
narrative_ontology:measurement(ai_h_tr_t2023, ai_human_relationship__technocratic_optimization__msun_d2, theater_ratio, 2023, 0.3).
narrative_ontology:measurement(ai_h_tr_t2025, ai_human_relationship__technocratic_optimization__msun_d2, theater_ratio, 2025, 0.35).
narrative_ontology:measurement(ai_h_tr_t2027, ai_human_relationship__technocratic_optimization__msun_d2, theater_ratio, 2027, 0.4).
narrative_ontology:measurement(ai_h_tr_t2029, ai_human_relationship__technocratic_optimization__msun_d2, theater_ratio, 2029, 0.42).
narrative_ontology:measurement(ai_h_tr_t2031, ai_human_relationship__technocratic_optimization__msun_d2, theater_ratio, 2031, 0.45).

% Extraction over time
narrative_ontology:measurement(ai_h_be_t2020, ai_human_relationship__technocratic_optimization__msun_d2, base_extractiveness, 2020, 0.42).
narrative_ontology:measurement(ai_h_be_t2023, ai_human_relationship__technocratic_optimization__msun_d2, base_extractiveness, 2023, 0.51).
narrative_ontology:measurement(ai_h_be_t2025, ai_human_relationship__technocratic_optimization__msun_d2, base_extractiveness, 2025, 0.58).
narrative_ontology:measurement(ai_h_be_t2027, ai_human_relationship__technocratic_optimization__msun_d2, base_extractiveness, 2027, 0.63).
narrative_ontology:measurement(ai_h_be_t2029, ai_human_relationship__technocratic_optimization__msun_d2, base_extractiveness, 2029, 0.66).
narrative_ontology:measurement(ai_h_be_t2031, ai_human_relationship__technocratic_optimization__msun_d2, base_extractiveness, 2031, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(ai_h_su_t2020, ai_human_relationship__technocratic_optimization__msun_d2, suppression_requirement, 2020, 0.5).
narrative_ontology:measurement(ai_h_su_t2023, ai_human_relationship__technocratic_optimization__msun_d2, suppression_requirement, 2023, 0.55).
narrative_ontology:measurement(ai_h_su_t2025, ai_human_relationship__technocratic_optimization__msun_d2, suppression_requirement, 2025, 0.6).
narrative_ontology:measurement(ai_h_su_t2027, ai_human_relationship__technocratic_optimization__msun_d2, suppression_requirement, 2027, 0.64).
narrative_ontology:measurement(ai_h_su_t2029, ai_human_relationship__technocratic_optimization__msun_d2, suppression_requirement, 2029, 0.68).
narrative_ontology:measurement(ai_h_su_t2031, ai_human_relationship__technocratic_optimization__msun_d2, suppression_requirement, 2031, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_human_relationship__technocratic_optimization__msun_d2, information_standard).
narrative_ontology:boltzmann_floor_override(ai_human_relationship__technocratic_optimization__msun_d2, 0.02).
narrative_ontology:affects_constraint(ai_human_relationship__technocratic_optimization__msun_d2, ai_human_relationship__instrumental_subsidiarity__msun_d2).
narrative_ontology:affects_constraint(ai_human_relationship__technocratic_optimization__msun_d2, ai_human_relationship__incarnational_humanism__msun_d2).

% DUAL FORMULATION NOTE:
% The ai_human_relationship kernel decomposes into three structurally distinct constraint stories: technocratic_optimization (efficiency maximization), instrumental_subsidiarity (neutral tool regulated by law), and incarnational_humanism (AI ordered to integral human development). Each reading has distinct ε values, beneficiary/victim structures, and moral foundations — they are not measurement variants of a single claim but mutually exclusive frameworks for valuing human worth in AI-mediated societies.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
