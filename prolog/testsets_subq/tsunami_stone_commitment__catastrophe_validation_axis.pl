% ============================================================================
% CONSTRAINT STORY: tsunami_stone_commitment__catastrophe_validation_axis
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tsunami_stone_commitment__catastrophe_validation_axis, []).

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
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: tsunami_stone_commitment__catastrophe_validation_axis
 *   human_readable: Tsunami Stone Catastrophe Validation Axis
 *   domain: disaster_anthropology/institutional_memory
 *
 * SUMMARY:
 *   The tsunami stones are inscribed markers along Japan's northeast coast,
 *   raised after the 1896 Meiji and 1933 Showa tsunamis and, at some sites,
 *   older, warning residents not to build below a marked height. This
 *   constraint is the validation axis of that commitment: the claim that the
 *   2011 Tohoku tsunami supplied decisive, essentially binary evidence about
 *   whether the commitment works. At Aneyoshi (Miyako, Iwate) the hamlet
 *   above a 1933 stone survived while the shoreline below it was destroyed;
 *   at other sites the wave overtopped stones and the ground below them was
 *   lost. The marked line is a physical limit with zero degrees of freedom,
 *   which is why the axis is claimed as a mountain: the wave adjudicates
 *   regardless of who defends the stone or whether anyone enforces it. The
 *   metrics describe the institutional operation that surrounds the
 *   adjudication, and they are authored independently of the claim.
 *
 * KEY AGENTS:
 *   - stone_keeping_households: Primary beneficiary (powerless/constrained) - kept the line and survived above it
 *   - displaced_lowland_households: Primary payer (powerless/constrained) - lost homes below the line and now rebuild under zoning justified by it
 *   - prefectural_cultural_property_boards: Agenda setter (organized/mobile) - conserve the stones and control their interpretation
 *   - national_reconstruction_authority: Agenda setter (institutional/constrained) - funds seawalls and zoning, cites the stones as evidence
 *   - harbor_dependent_fisher_families: Excluded (powerless/constrained) - need the low shore but are not seated in the memorial conversation
 *   - tsunami_memorial_tourism_economy: Beneficiary (moderate/mobile) - earns from the validation narrative
 *   - disaster_memory_researchers: Analytical observer (analytical/analytical) - produce the elevation and inundation dataset
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tsunami_stone_commitment__catastrophe_validation_axis, 0.42).
domain_priors:suppression_score(tsunami_stone_commitment__catastrophe_validation_axis, 0.31).
domain_priors:theater_ratio(tsunami_stone_commitment__catastrophe_validation_axis, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, extractiveness, 0.42).
narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, suppression_requirement, 0.31).
narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, resistance, 0.44).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tsunami_stone_commitment__catastrophe_validation_axis, mountain).
narrative_ontology:human_readable(tsunami_stone_commitment__catastrophe_validation_axis, "Tsunami Stone Catastrophe Validation Axis").
narrative_ontology:topic_domain(tsunami_stone_commitment__catastrophe_validation_axis, "disaster_anthropology/institutional_memory").

domain_priors:requires_active_enforcement(tsunami_stone_commitment__catastrophe_validation_axis).
domain_priors:emerges_naturally(tsunami_stone_commitment__catastrophe_validation_axis).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tsunami_stone_commitment__catastrophe_validation_axis, 'db7d37a4-a78d-4559-a314-30c4729dfc38').
narrative_ontology:cs_kernel_codification('db7d37a4-a78d-4559-a314-30c4729dfc38', fixed_text).
narrative_ontology:cs_authority_grounding('db7d37a4-a78d-4559-a314-30c4729dfc38', expertise).
narrative_ontology:cs_interpretation_layer_present('db7d37a4-a78d-4559-a314-30c4729dfc38').
narrative_ontology:cs_reading_relation('db7d37a4-a78d-4559-a314-30c4729dfc38', tsunami_stone_commitment__behavioral_competence_reading, influences).
narrative_ontology:cs_reading_relation('db7d37a4-a78d-4559-a314-30c4729dfc38', tsunami_stone_commitment__commemorative_husk_reading, coexists_with).
narrative_ontology:cs_axiom('db7d37a4-a78d-4559-a314-30c4729dfc38', foundational, catastrophe_adjudicates_commitment).
narrative_ontology:cs_axiom_status(catastrophe_adjudicates_commitment, holdable).
narrative_ontology:cs_axiom_grounding('db7d37a4-a78d-4559-a314-30c4729dfc38', catastrophe_adjudicates_commitment, empirically_contingent).
narrative_ontology:cs_axiom('db7d37a4-a78d-4559-a314-30c4729dfc38', secondary, survival_above_line_is_attributable_to_norm).
narrative_ontology:cs_axiom_status(survival_above_line_is_attributable_to_norm, holdable).
narrative_ontology:cs_axiom_grounding('db7d37a4-a78d-4559-a314-30c4729dfc38', survival_above_line_is_attributable_to_norm, empirically_contingent).
narrative_ontology:cs_reference_frame('db7d37a4-a78d-4559-a314-30c4729dfc38', inscribed_inundation_limit_as_evidentiary_standard).
narrative_ontology:cs_drift_state('db7d37a4-a78d-4559-a314-30c4729dfc38', post_2011_engineered_reconstruction, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('db7d37a4-a78d-4559-a314-30c4729dfc38', '').
narrative_ontology:cs_kernel_id(tsunami_stone_commitment__catastrophe_validation_axis, tsunami_stone_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tsunami_stone_commitment__catastrophe_validation_axis, stone_keeping_households).
narrative_ontology:constraint_beneficiary(tsunami_stone_commitment__catastrophe_validation_axis, prefectural_cultural_property_boards).
narrative_ontology:constraint_beneficiary(tsunami_stone_commitment__catastrophe_validation_axis, tsunami_memorial_tourism_economy).
narrative_ontology:constraint_victim(tsunami_stone_commitment__catastrophe_validation_axis, displaced_lowland_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hamlets that kept the inscribed stones and built above the marked line, as at Aneyoshi, where the households above the 1933 stone survived 2011 while the shoreline below was destroyed. Their buildable ground is a narrow shelf and the harbor is far. They maintain the stones and retell the warning, and the 2011 event has publicly confirmed their ancestors' instruction.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__catastrophe_validation_axis, stone_keeping_households, beneficiary,
    powerless, generational, constrained, local).

% Households that lived on the flat, harbor-adjacent ground below the line and lost their homes in 2011. Reconstruction ground-raising and zoning now bound where they may rebuild, and the confirmed line is one argument for keeping the lowest ground out of residential use. They bear the cost of a boundary they did not draw and cannot easily contest.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__catastrophe_validation_axis, displaced_lowland_households, payer,
    powerless, biographical, constrained, local).

% Education boards and cultural property administrators who decide which stones are registered, how they are conserved and displayed, and what their plaques say. After 2011 their remit grew as the stones became evidence and heritage at once; they shape the public reading of what the catastrophe showed.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__catastrophe_validation_axis, prefectural_cultural_property_boards, agenda_setter,
    organized, generational, mobile, national).

% Ministry and agency bodies that fund seawalls, ground-raising, and reconstruction zoning. They cite the stones in planning documents as historical evidence while their engineering program answers the same risk with a different instrument. They decide whether the line becomes a legal boundary or a memorial.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__catastrophe_validation_axis, national_reconstruction_authority, agenda_setter,
    institutional, generational, constrained, national).

% Families whose work needs the shore below the line: slips, net grounds, drying and processing space. They would argue for controlled use of the low ground with evacuation infrastructure rather than residential exclusion, but the memorial and zoning conversation seats them only indirectly.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__catastrophe_validation_axis, harbor_dependent_fisher_families, excluded,
    powerless, biographical, constrained, local).

% Guesthouses, guides, publishers, and site managers who trade on the stones as heritage. The confirmed stones are the ones that draw visitors, and the story of the hamlet that survived is the product; they earn from the validation narrative without bearing the risk the line addresses.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__catastrophe_validation_axis, tsunami_memorial_tourism_economy, beneficiary,
    moderate, biographical, mobile, regional).

% Folklorists, historians, and engineers who catalogue the stones, survey their elevations, and compare them with inundation records. They produce the dataset that would make the test decisive or leave it anecdotal, and they neither live under the line nor earn from its confirmation.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__catastrophe_validation_axis, disaster_memory_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tsunami_stone_commitment__catastrophe_validation_axis, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Turns a century of inundation experience into a durable, locally legible line so that settlement placement can be decided from inherited measurement rather than from each generation's own reckoning, and gives reconstruction disputes a shared historical reference.
% TRANSFER_FUNCTION: Moves risk-avoidance cost from the future collective onto present households, who give up the flat harbor-adjacent ground; and moves interpretive authority from the dead inscribers to the institutions that now conserve and cite their testimony.
% ABSENT_VOICES: The households that lived below the line and died in 2011 cannot testify about what the test showed; harbor-dependent families, whose livelihoods need the low shore, are not seated in the memorial or zoning conversation; and the inscribers themselves can no longer say what they meant by the line.
% DISAPPEARANCE_RATIONALE: If the stones and the practice of citing them vanished, reconstruction would still rely on inundation records, but the moral authority of an ancestral line would be gone: Aneyoshi would be a narrow shelf rather than a proof, cultural property listings and memorial tourism would lose their object, and zoning debates would lose a reference that predates modern instrumentation.
% FOUNDING_PROBLEM: Coastal communities repeatedly rebuilt on the low ground after devastating tsunamis (1611, 1896, 1933) because flat harbor-adjacent land was the only livable ground; the stones were an attempt to make the memory of inundation outlast the generation that had experienced it.
% FOUNDING_PROBLEM_CORROBORATION: Prefectural inundation records, sediment studies of the 869 Jogan event, and the 2011 survey data attest independently of the stone-keeping communities that the low ground had been inundated before the stones were inscribed and again in 2011; that evidence comes from outside the beneficiary set. The narrower claim that the line itself saved the hamlets above it is corroborated mainly by the stone-keeping communities and local accounts, not yet by a site-by-site attribution study.
narrative_ontology:disappearance_verdict(tsunami_stone_commitment__catastrophe_validation_axis, world_rearranges).
narrative_ontology:founding_problem_status(tsunami_stone_commitment__catastrophe_validation_axis, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tsunami_stone_commitment__catastrophe_validation_axis, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tsunami_stone_commitment__catastrophe_validation_axis, 'none', 1).
narrative_ontology:epsilon_provenance(tsunami_stone_commitment__catastrophe_validation_axis, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tsunami_stone_commitment__catastrophe_validation_axis_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, ExtMetricName, E),
    domain_priors:suppression_score(tsunami_stone_commitment__catastrophe_validation_axis, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(tsunami_stone_commitment__catastrophe_validation_axis),
    narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(tsunami_stone_commitment__catastrophe_validation_axis, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(tsunami_stone_commitment__catastrophe_validation_axis_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the constraint's actual operation, independent of the mountain claim. Extractiveness 0.42: the axis binds coastal households to a line drawn by ancestors, costing flat harbor ground, maintenance labor, and post-2011 rebuilding options, while returning real protection. Suppression 0.31: the line is enforced mainly by norm and, after 2011, by zoning and heritage administration rather than by coercion. Theater 0.48: much post-2011 stone activity is commemorative curation, though the 2011 test itself was maximally functional. Accessibility collapse 0.38: building below the line with engineered defenses remained an available alternative and was widely taken. Resistance 0.44: stones have been relocated, ignored, and toppled. The temporal series runs on one shared grid (0, 30, 60, 90, 115, 120) so no metric is sampled on a different grid from the others; the 115 point marks 2011 and shows the extractiveness and suppression spike of displacement, while theater dips there because the test was functional and then rises as memorialization takes over.
 *
 * PERSPECTIVAL GAP:
 *   From the stone-keeping households the axis is protective: the catastrophe confirmed their ancestors and their ground is above the reachable wave. From the displaced lowland households the same axis is a boundary imposed after their loss, with the evidence of the wave used to justify keeping them off their former ground. From the heritage boards it is a mandate; from the reconstruction authority it is one argument among engineering ones; from the harbor families it is an exclusion they were not invited to contest. The engine computes these seat differences from role, power, and exit rather than from any authored verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the stone-keeping households (protected ground and vindicated authority), the cultural property boards (expanded mandate over interpretation), and the memorial tourism economy (revenue from the confirmed sites). The declared victim is the displaced lowland households, who bear the cost of a boundary they did not draw; harbor-dependent families bear costs too but are declared excluded because they are absent from the conversation rather than bound by a role in it. The catastrophe itself is indifferent: it is the mountain that the parties read.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the stones is the ancestral warning, and the question is whether it has outlived its function. This reading says no: the 2011 event showed the problem is live, which is why founding_problem_status is live and disappearance_verdict is world_rearranges. The classification guards against two mislabels. Treating the axis as pure coordination would hide the cost borne by lowland households and the institutional gains. Treating it as pure extraction would hide that the line encodes a real physical limit and that those who kept it were protected. The authored metrics put the constraint in the extractive middle while the claim remains mountain for the physical adjudication; that divergence is the measurement, not an error to reconcile.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_vs_constructed_validation,
    'Is the 2011 tsunami a natural adjudicator of the stone commitment, or a constructed validation read selectively into a geological event?',
    'Site-by-site comparison of stone elevation with measured 2011 inundation height across every documented stone, pre-registered before any survival claim is evaluated.',
    'If the line predicts survival and failure across sites, the mountain claim holds and the beneficiaries are incidental; if it does not, the validation is a narrative maintained by the parties that collect from it, and the constraint is extractive at the interpretive level.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_validation, empirical, 'Whether the catastrophe adjudicates the commitment or only appears to.').

omega_variable(
    kernel_reading_location,
    'This story is the catastrophe_validation_axis reading of the tsunami_stone_commitment kernel; where does it locate the commitment''s force relative to the behavioral_competence_reading and the commemorative_husk_reading?',
    'Cross-reading comparison of the three generated constraints: each is a separate epsilon-invariant story, and the disagreement is read off their differing beneficiary sets and metric profiles rather than averaged inside any one of them.',
    'If this reading''s evidence standard is accepted, the behavioral reading must show transmission actually determined compliance, and the husk reading must show survival was coincidental; if it is rejected, the stones remain a cultural form whose validation is post hoc.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: validation axis versus behavioral competence and commemorative decay.').

omega_variable(
    binary_evidence_indeterminacy,
    'Is the 2011 evidence actually binary, given that some stones were overtopped while some low-lying districts survived and some elevated districts were destroyed?',
    'Assemble all documented sites with stone elevation, inundation depth, and damage outcome into one table; test whether outcome is predicted by the line better than by terrain or distance.',
    'If outcomes are not separable by the line, the decisive-test framing is an artifact of surviving examples, and the extraction from lowland households is justified by weaker evidence than the narrative claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_evidence_indeterminacy, empirical, 'Whether the catastrophe provides binary or merely anecdotal validation.').

omega_variable(
    terrain_vs_norm_attribution,
    'At Aneyoshi and similar sites, is survival attributable to the norm of building above the line, or to bay geometry, elevation, and the absence of a harbor that would have drawn development?',
    'Hydrodynamic reconstruction of 2011 inundation at each hamlet under counterfactual settlement layouts, combined with archival records of where houses actually stood before the wave.',
    'If terrain explains the outcome, the stone-keeping households'' vindication is unearned, and the authority transferred to them and to the heritage apparatus rests on a confound.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(terrain_vs_norm_attribution, empirical, 'Whether the line or the landscape did the work.').

omega_variable(
    selective_citation_of_validated_sites,
    'Are stones that were overtopped or ignored cited as often as stones whose lines were respected, in memorial literature and in reconstruction planning documents?',
    'Citation analysis of post-2011 memorial publications, plaque texts, and municipal planning documents, coded by site outcome.',
    'If validated sites are cited preferentially, the memorial economy and the heritage boards are collecting from a curated record, and the constraint''s theater ratio is higher than the objects themselves suggest.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(selective_citation_of_validated_sites, empirical, 'Whether the record of the test is curated toward the validating cases.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tsunami_stone_commitment__catastrophe_validation_axis, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tsun_tr_t0, tsunami_stone_commitment__catastrophe_validation_axis, theater_ratio, 0, 0.08).
narrative_ontology:measurement(tsun_tr_t30, tsunami_stone_commitment__catastrophe_validation_axis, theater_ratio, 30, 0.16).
narrative_ontology:measurement(tsun_tr_t60, tsunami_stone_commitment__catastrophe_validation_axis, theater_ratio, 60, 0.26).
narrative_ontology:measurement(tsun_tr_t90, tsunami_stone_commitment__catastrophe_validation_axis, theater_ratio, 90, 0.36).
narrative_ontology:measurement(tsun_tr_t115, tsunami_stone_commitment__catastrophe_validation_axis, theater_ratio, 115, 0.3).
narrative_ontology:measurement(tsun_tr_t120, tsunami_stone_commitment__catastrophe_validation_axis, theater_ratio, 120, 0.48).

% Extraction over time
narrative_ontology:measurement(tsun_be_t0, tsunami_stone_commitment__catastrophe_validation_axis, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(tsun_be_t30, tsunami_stone_commitment__catastrophe_validation_axis, base_extractiveness, 30, 0.2).
narrative_ontology:measurement(tsun_be_t60, tsunami_stone_commitment__catastrophe_validation_axis, base_extractiveness, 60, 0.28).
narrative_ontology:measurement(tsun_be_t90, tsunami_stone_commitment__catastrophe_validation_axis, base_extractiveness, 90, 0.36).
narrative_ontology:measurement(tsun_be_t115, tsunami_stone_commitment__catastrophe_validation_axis, base_extractiveness, 115, 0.52).
narrative_ontology:measurement(tsun_be_t120, tsunami_stone_commitment__catastrophe_validation_axis, base_extractiveness, 120, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(tsun_su_t0, tsunami_stone_commitment__catastrophe_validation_axis, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(tsun_su_t30, tsunami_stone_commitment__catastrophe_validation_axis, suppression_requirement, 30, 0.11).
narrative_ontology:measurement(tsun_su_t60, tsunami_stone_commitment__catastrophe_validation_axis, suppression_requirement, 60, 0.15).
narrative_ontology:measurement(tsun_su_t90, tsunami_stone_commitment__catastrophe_validation_axis, suppression_requirement, 90, 0.2).
narrative_ontology:measurement(tsun_su_t115, tsunami_stone_commitment__catastrophe_validation_axis, suppression_requirement, 115, 0.34).
narrative_ontology:measurement(tsun_su_t120, tsunami_stone_commitment__catastrophe_validation_axis, suppression_requirement, 120, 0.31).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tsunami_stone_commitment__catastrophe_validation_axis, information_standard).
narrative_ontology:affects_constraint(tsunami_stone_commitment__catastrophe_validation_axis, tsunami_stone_commitment__behavioral_competence_reading).
narrative_ontology:affects_constraint(tsunami_stone_commitment__catastrophe_validation_axis, tsunami_stone_commitment__commemorative_husk_reading).

% DUAL FORMULATION NOTE:
% The tsunami stone commitment decomposes into three readings of one kernel: behavioral competence (the norm's live transmission), catastrophe validation (this story: the 2011 event as adjudication), and commemorative husk (the stones as decayed symbols). Each is a separate epsilon-invariant constraint and this story does not average their epsilon values. This reading supplies the evidence standard against which the other two are argued, which is why it links to both.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
