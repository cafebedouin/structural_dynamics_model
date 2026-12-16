% ============================================================================
% CONSTRAINT STORY: geneva_conventions_protective_scope__state_centric_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_geneva_conventions_protective_scope__state_centric_reading, []).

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
 *   constraint_id: geneva_conventions_protective_scope__state_centric_reading
 *   human_readable: State-Centric Reading of Geneva Protective Scope: the Article 4 Combatant-Status Gate
 *   domain: international_humanitarian_law/legal_theory/armed_conflict
 *
 * SUMMARY:
 *   The Geneva Conventions protect persons who fall into defined categories.
 *   Article 4 of the Third Convention recognizes members of the armed forces
 *   of a party, militia and volunteer corps satisfying four conditions
 *   (responsible command, a fixed distinctive sign, open carriage of arms,
 *   and operations in accordance with the laws of war), and a small number of
 *   related categories. On this reading, fighters who do not satisfy those
 *   criteria are outside the treaty's protective scope: they may be targeted
 *   while fighting, and when captured they are handled under domestic
 *   criminal or security law rather than under the prisoner-of-war regime.
 *   The reading treats the Conventions as a reciprocal compact among states
 *   and treats status as the administrable line that makes the compact work.
 *   It is the reading state military legal establishments generally apply,
 *   and the constraint described here is that standing arrangement: a
 *   protective apparatus whose benefits are conditioned on a status
 *   determination made by the parties themselves. The extractiveness authored
 *   here measures the burden borne by the excluded class, not the burden
 *   borne by state parties, which is why the same arrangement appears
 *   protective from one seat and extractive from another.
 *
 * KEY AGENTS:
 *   - state_party_governments: agenda setter (institutional/arbitrage) â ratify, interpret, and enforce the Conventions
 *   - state_armed_forces: primary beneficiary (organized/constrained) â receive combatant immunity and prisoner-of-war protection, bear compliance costs
 *   - unprivileged_belligerents: primary target (moderate/trapped) â excluded from prisoner-of-war status, targetable, subject to criminal or security detention
 *   - civilians_in_asymmetric_conflict_zones: secondary target (powerless/trapped) â protection depends on the direct-participation line drawn by the same status framework
 *   - non_state_armed_group_leadership: excluded (organized/constrained) â bound in practice, absent from interpretation
 *   - icrc_interpretive_authority: analytical observer (analytical/analytical) â documents the protective gap, lacks authority to change the criteria
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(geneva_conventions_protective_scope__state_centric_reading, 0.58).
domain_priors:suppression_score(geneva_conventions_protective_scope__state_centric_reading, 0.7).
domain_priors:theater_ratio(geneva_conventions_protective_scope__state_centric_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__state_centric_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__state_centric_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__state_centric_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__state_centric_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__state_centric_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(geneva_conventions_protective_scope__state_centric_reading, tangled_rope).
narrative_ontology:human_readable(geneva_conventions_protective_scope__state_centric_reading, "State-Centric Reading of Geneva Protective Scope: the Article 4 Combatant-Status Gate").
narrative_ontology:topic_domain(geneva_conventions_protective_scope__state_centric_reading, "international_humanitarian_law/legal_theory/armed_conflict").

domain_priors:requires_active_enforcement(geneva_conventions_protective_scope__state_centric_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(geneva_conventions_protective_scope__state_centric_reading, '415418c9-bdfc-44c9-b158-cd93f0bebfc5').
narrative_ontology:cs_kernel_codification('415418c9-bdfc-44c9-b158-cd93f0bebfc5', fixed_text).
narrative_ontology:cs_authority_grounding('415418c9-bdfc-44c9-b158-cd93f0bebfc5', lineage).
narrative_ontology:cs_interpretation_layer_present('415418c9-bdfc-44c9-b158-cd93f0bebfc5').
narrative_ontology:cs_reading_relation('415418c9-bdfc-44c9-b158-cd93f0bebfc5', geneva_conventions_protective_scope__universal_rights_reading, coexists_with).
narrative_ontology:cs_reading_relation('415418c9-bdfc-44c9-b158-cd93f0bebfc5', geneva_conventions_protective_scope__hybrid_proportionality_reading, influences).
narrative_ontology:cs_axiom('415418c9-bdfc-44c9-b158-cd93f0bebfc5', foundational, protective_scope_follows_combatant_status).
narrative_ontology:cs_axiom_status(protective_scope_follows_combatant_status, holdable).
narrative_ontology:cs_axiom_grounding('415418c9-bdfc-44c9-b158-cd93f0bebfc5', protective_scope_follows_combatant_status, conventional).
narrative_ontology:cs_axiom('415418c9-bdfc-44c9-b158-cd93f0bebfc5', foundational, treaty_obligations_bounded_by_state_consent).
narrative_ontology:cs_axiom_status(treaty_obligations_bounded_by_state_consent, holdable).
narrative_ontology:cs_axiom_grounding('415418c9-bdfc-44c9-b158-cd93f0bebfc5', treaty_obligations_bounded_by_state_consent, conventional).
narrative_ontology:cs_axiom('415418c9-bdfc-44c9-b158-cd93f0bebfc5', secondary, pow_status_requires_regular_army_membership).
narrative_ontology:cs_axiom_status(pow_status_requires_regular_army_membership, overridden).
narrative_ontology:cs_axiom_grounding('415418c9-bdfc-44c9-b158-cd93f0bebfc5', pow_status_requires_regular_army_membership, conventional).
narrative_ontology:cs_reference_frame('415418c9-bdfc-44c9-b158-cd93f0bebfc5', combatant_status_reciprocity).
narrative_ontology:cs_drift_state('415418c9-bdfc-44c9-b158-cd93f0bebfc5', contemporary_asymmetric_conflict_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('415418c9-bdfc-44c9-b158-cd93f0bebfc5', '').
narrative_ontology:cs_kernel_id(geneva_conventions_protective_scope__state_centric_reading, geneva_conventions_protective_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(geneva_conventions_protective_scope__state_centric_reading, state_armed_forces).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__state_centric_reading, unprivileged_belligerents).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__state_centric_reading, civilians_in_asymmetric_conflict_zones).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__state_centric_reading, state_armed_forces).
narrative_ontology:constraint_vindicates(geneva_conventions_protective_scope__state_centric_reading, reciprocity_as_compliance_mechanism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiate, ratify, and interpret the Conventions through military manuals, legal advisers, and diplomatic conferences. They decide which detainees receive prisoner-of-war status and which are handled under domestic criminal or security law, and they accept the treaty's obligations on the understanding that other states are bound reciprocally. Exit looks like denunciation, reservation, or reinterpretation, which a party can pursue unilaterally but rarely does, because the same treaty is the basis of its own soldiers' protection.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__state_centric_reading, state_party_governments, agenda_setter,
    institutional, generational, arbitrage, global).

% Obtain combatant immunity, prisoner-of-war protection, and repatriation rights when captured by another state party, and legal latitude against adversaries who do not meet the Article 4 criteria. They also bear compliance costs: uniforms, open carriage of arms, command responsibility, and law-of-war training. Leaving the arrangement means fighting without the reciprocity that protects their own captured personnel.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__state_centric_reading, state_armed_forces, beneficiary,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_protective_scope__state_centric_reading, state_armed_forces, payer).

% Fight in militias, insurgent formations, or liberation movements without the distinctive sign, command structure, or territorial base that Article 4 recognizes. They can be targeted while fighting, and if captured they are held outside prisoner-of-war protection, subject either to prosecution for participation in hostilities or to security detention. Their exits are to stop fighting, to be absorbed into a state's armed forces, or to remain exposed.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__state_centric_reading, unprivileged_belligerents, payer,
    moderate, biographical, trapped, regional).

% Live among non-state armed groups whose members lack combatant immunity. Their civilian protection depends on not taking direct part in hostilities, and the same status-based framework that classifies fighters classifies them: the line between civilian and participant is drawn in the first instance by the detaining or targeting power. They absorb strikes, sieges, displacement, and detention screening without a seat in the forum that defines the categories.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__state_centric_reading, civilians_in_asymmetric_conflict_zones, payer,
    powerless, biographical, trapped, local).

% Commands forces that are bound in practice by the laws of war and often formally committed to Common Article 3, but that are not treaty parties and have no seat at the interpretive table deciding whether their captured members are protected persons. They would argue that obligations have been applied to them without corresponding protections; their absence from the forum is itself part of the arrangement's structure.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__state_centric_reading, non_state_armed_group_leadership, excluded,
    organized, biographical, constrained, regional).

% Serves as the treaty's guardian and visiting institution: it publishes commentaries, advocates status determination for detainees, and visits prisoners, but its access depends on the consent and classification decisions of the detaining powers. It documents the protective gap without authority to alter the status criteria.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__state_centric_reading, icrc_interpretive_authority, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(geneva_conventions_protective_scope__state_centric_reading, state_armed_forces).
narrative_ontology:fixing_cost_class(geneva_conventions_protective_scope__state_centric_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a reciprocal compact among state armed forces: if you fight lawfully and are captured, you are treated as a prisoner of war rather than a criminal, and your state can expect the same treatment for its people. It also supplies a shared, administrable criterion for distinguishing combatants from civilians, which makes targeting decisions, detention review, and exchange of prisoners workable across parties.
% TRANSFER_FUNCTION: Moves legal protection and lethal exposure. Combatant immunity, prisoner-of-war status, and repatriation rights flow to the personnel of state parties; the risk of being targeted and of criminal or open-ended security detention flows to fighters who do not meet the status criteria, and through them to the civilians who live among them.
% ABSENT_VOICES: Non-state armed groups and their members have no seat at treaty interpretation: they are bound by Common Article 3 obligations without corresponding protective status. The ICRC and human rights bodies press for a status-independent floor but lack interpretive authority. The most absent are detainees whose status is never determined by a competent tribunal, whose case is settled administratively by the detaining power.
% DISAPPEARANCE_RATIONALE: If the state-centric reading vanished overnight, every status determination, detention review, targeting decision, and prosecution authority in contemporary armed conflict would need to be rebuilt: states would have to grant prisoner-of-war or equivalent status to non-state fighters, criminal-law bases for detention would lose their footing, and the reciprocity protecting state soldiers would need a different foundation. The military-legal architecture, not merely a doctrine, is organized around this reading.
% FOUNDING_PROBLEM: Inter-state war left captured soldiers at the mercy of the enemy, and the only workable protection was a reciprocal compact among states that required a clear, administrable criterion for who counts as a lawful combatant rather than a criminal.
% FOUNDING_PROBLEM_CORROBORATION: State parties attest the problem is live, citing the protective purpose of distinguishing combatants from civilians and the risk of legitimizing violence without accountability. The ICRC, human rights treaty bodies, and independent IHL scholarship attest that the reciprocity model was built for uniformed inter-state armies and no longer matches the dominant form of armed conflict. Non-state armed groups and detainee advocates attest that the framing now operates as a legal advantage rather than a protection.
narrative_ontology:disappearance_verdict(geneva_conventions_protective_scope__state_centric_reading, world_rearranges).
narrative_ontology:founding_problem_status(geneva_conventions_protective_scope__state_centric_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(geneva_conventions_protective_scope__state_centric_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(geneva_conventions_protective_scope__state_centric_reading, 'none', 1).
narrative_ontology:epsilon_provenance(geneva_conventions_protective_scope__state_centric_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(geneva_conventions_protective_scope__state_centric_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(geneva_conventions_protective_scope__state_centric_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(geneva_conventions_protective_scope__state_centric_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The scores describe a protective regime that does real work and concentrates its costs on a class defined out of the protection. Extractiveness is 0.58 at the interval's end: substantial, but lower than a universal-rights assessment of the same arrangement would be, because this reading counts lawful treatment of excluded fighters as lawful rather than as extraction, while still registering the loss of immunity, status review, and release prospects. Suppression is higher (0.70) because the status classification is administered by the detaining power itself, with limited judicial check, and because the excluded have no forum in which to contest the criteria. Theater is moderate (0.32): the protective machinery is largely functional, but a growing share of its operation is classification activity that produces paper status rather than protection. Accessibility collapse (0.52) and resistance (0.58) reflect that alternative readings remain doctrinally available and actively pressed, even though they are practically unavailable to a detainee. The temporal series run on one shared grid (1949, 1977, 1990, 2001, 2015, 2024) so every metric is authored at every examined point; the 2015 dip tracks judicial and ICRC pressure after Common Article 3 was applied to a non-international detention regime, and the 2024 recovery tracks the persistence of long-term detention without status determination.
 *
 * PERSPECTIVAL GAP:
 *   From the state parties' seat the arrangement is a coordination achievement: reciprocal protection for captured soldiers, a workable combatant/civilian distinction, and an incentive to comply. From the excluded fighter's seat the identical structure is a status filter administered by the adversary, where the determination of protection is made by the party that benefits from denying it. From the civilian's seat the structure is ambivalent: the combatant/civilian distinction is the source of their protection and also the source of their exposure when the line is drawn against them. The engine computes these divergences from the structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   State party governments sit near the beneficiary end: they write and interpret the rule and bear almost none of its costs (d low). State armed forces also sit near the beneficiary end, though less far: they collect immunity and protection, but pay compliance costs and depend on reciprocity holding (d low-to-moderate). Unprivileged belligerents sit near the full-target end: they bear the loss of immunity, targetability, and detention outside the prisoner-of-war regime, with trapped exit (d high). Civilians in the same zones sit near the full-target end as well, because the same status framework determines their protection and they cannot exit the theater (d high). The ICRC is analytical: it neither collects nor pays, and its access depends on the parties (d analytical). Non-state armed group leadership is a constrained excluded seat: bound by obligations, absent from interpretation.
 *
 * MANDATROPHY ANALYSIS:
 *   The protective mandate has not atrophied into pure theater: prisoner exchange and treatment in inter-state war still track the regime, and the combatant/civilian distinction still organizes targeting. What has drifted is the fit between the reciprocity model and the dominant conflict form. That is why the constraint is claimed as tangled rope rather than snare or piton: a snare claim would ignore the genuine protective service the regime delivers, and a rope claim would ignore that the service is financed by a class the regime defines out of protection. Calling it piton would overstate the theatricality; the classification machinery is functional, not vestigial, even where it produces status indeterminacy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'Where exactly does the state-centric reading diverge from the other readings of the Geneva protective scope: in the status criterion, in the treatment owed once status is denied, or in who authoritatively decides?',
    'Apply each reading to a fixed fact pattern (a captured non-state fighter in a non-international conflict) and compare the resulting obligations: status determination, detention basis, release, and targeting rules.',
    'If the divergence is confined to the status criterion, the readings are one kernel with different filters and this story''s extractiveness measures the filter. If the readings also differ on treatment owed outside status, they are partially independent constraints and should be linked rather than treated as one kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Locating the disagreement among status-based, universal, and proportionality readings.').

omega_variable(
    reciprocity_necessity,
    'Does the protective regime''s practical effectiveness depend on the combatant-status filter, or would protection without status preserve the coordination function?',
    'Compare treatment outcomes where non-state detainees received prisoner-of-war-equivalent treatment, or where Common Article 3 was applied without status determinations, against outcomes under status-based detention; examine whether state compliance with reciprocity survived extensions of protection.',
    'If the filter is dispensable, much of the measured extraction is rent and the reading moves toward the snare end. If the filter is load-bearing for reciprocity, the extraction is the price of the coordination and the tangled-rope classification is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reciprocity_necessity, empirical, 'Whether reciprocity requires combatant-status filtering.').

omega_variable(
    sibling_reading_delta,
    'What would the sibling readings change structurally in this constraint?',
    'Hold the fact pattern fixed and substitute each reading''s criterion. The universal_rights_reading attaches protection to personhood (Common Article 3 plus human rights law), removing the status filter. The hybrid_proportionality_reading attaches protection to conflict classification plus proportionality, making extractiveness conditional on whether the conflict is international and on the proportionality calculus.',
    'Under the universal reading, extraction for non-state fighters falls toward zero and state militaries lose their legal latitude; under the hybrid reading extraction becomes variable and can rise in non-international conflicts where the thinner Protocol II protections apply. The readings are therefore not interchangeable measurements of one quantity.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_delta, conceptual, 'Structural deltas the sibling readings would produce.').

omega_variable(
    status_determination_gap,
    'How many detainees in contemporary armed conflicts are held without a competent-tribunal determination of status under Article 5?',
    'Detaining-power records, ICRC visit data, habeas dockets, and administrative review statistics.',
    'Broad indeterminacy raises effective extraction above the treaty-text measure, because protection is decided in practice by the detaining power rather than by the Article 4 criteria. Complete, timely determination would lower it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(status_determination_gap, empirical, 'The practical gap between status criteria on paper and status determination in detention.').

omega_variable(
    authority_framing_ambiguity,
    'Is interpretive authority over the Conventions best framed as lineage (the text and its official commentary), practice (state conduct and opinio juris), or distributed (states, courts, and the ICRC producing competing readings)?',
    'Trace how a contested status question (for example, direct participation in hostilities) is actually settled: by ICRC interpretive guidance, by state military manuals, or by courts, and which settlement the parties treat as authoritative.',
    'If authority is distributed, this reading is one coalition''s interpretation rather than the text''s own, and its persistence depends on state power rather than textual fidelity, which shifts the measured extraction from the text to the coalition. If lineage, the reading is the text''s own and the drift is interpretive drift within a stable framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_framing_ambiguity, conceptual, 'Competing framings of who authoritatively interprets the Geneva protective scope.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(geneva_conventions_protective_scope__state_centric_reading, 1949, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gene_tr_t1949, geneva_conventions_protective_scope__state_centric_reading, theater_ratio, 1949, 0.14).
narrative_ontology:measurement(gene_tr_t1977, geneva_conventions_protective_scope__state_centric_reading, theater_ratio, 1977, 0.17).
narrative_ontology:measurement(gene_tr_t1990, geneva_conventions_protective_scope__state_centric_reading, theater_ratio, 1990, 0.21).
narrative_ontology:measurement(gene_tr_t2001, geneva_conventions_protective_scope__state_centric_reading, theater_ratio, 2001, 0.3).
narrative_ontology:measurement(gene_tr_t2015, geneva_conventions_protective_scope__state_centric_reading, theater_ratio, 2015, 0.26).
narrative_ontology:measurement(gene_tr_t2024, geneva_conventions_protective_scope__state_centric_reading, theater_ratio, 2024, 0.32).

% Extraction over time
narrative_ontology:measurement(gene_be_t1949, geneva_conventions_protective_scope__state_centric_reading, base_extractiveness, 1949, 0.36).
narrative_ontology:measurement(gene_be_t1977, geneva_conventions_protective_scope__state_centric_reading, base_extractiveness, 1977, 0.42).
narrative_ontology:measurement(gene_be_t1990, geneva_conventions_protective_scope__state_centric_reading, base_extractiveness, 1990, 0.48).
narrative_ontology:measurement(gene_be_t2001, geneva_conventions_protective_scope__state_centric_reading, base_extractiveness, 2001, 0.56).
narrative_ontology:measurement(gene_be_t2015, geneva_conventions_protective_scope__state_centric_reading, base_extractiveness, 2015, 0.53).
narrative_ontology:measurement(gene_be_t2024, geneva_conventions_protective_scope__state_centric_reading, base_extractiveness, 2024, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(gene_su_t1949, geneva_conventions_protective_scope__state_centric_reading, suppression_requirement, 1949, 0.45).
narrative_ontology:measurement(gene_su_t1977, geneva_conventions_protective_scope__state_centric_reading, suppression_requirement, 1977, 0.5).
narrative_ontology:measurement(gene_su_t1990, geneva_conventions_protective_scope__state_centric_reading, suppression_requirement, 1990, 0.56).
narrative_ontology:measurement(gene_su_t2001, geneva_conventions_protective_scope__state_centric_reading, suppression_requirement, 2001, 0.7).
narrative_ontology:measurement(gene_su_t2015, geneva_conventions_protective_scope__state_centric_reading, suppression_requirement, 2015, 0.64).
narrative_ontology:measurement(gene_su_t2024, geneva_conventions_protective_scope__state_centric_reading, suppression_requirement, 2024, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(geneva_conventions_protective_scope__state_centric_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(geneva_conventions_protective_scope__state_centric_reading, geneva_conventions_protective_scope__universal_rights_reading).
narrative_ontology:affects_constraint(geneva_conventions_protective_scope__state_centric_reading, geneva_conventions_protective_scope__hybrid_proportionality_reading).

% DUAL FORMULATION NOTE:
% The Geneva protective scope is one textual commitment with several defensible readings; the family decomposes it into readings that differ in where protection attaches (combatant status, personhood, or conflict classification plus proportionality). Each reading carries its own extractiveness, beneficiary/victim structure, and drift profile, and the readings are linked so contamination analysis can propagate between them. This reading is the upstream one: it is the institutional default against which the others are formulated.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
