% ============================================================================
% CONSTRAINT STORY: ai_risk_prioritization__near_term_harms_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_risk_prioritization__near_term_harms_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: ai_risk_prioritization__near_term_harms_reading
 *   human_readable: AI Risk Prioritization Regime (Near-Term Harms Reading)
 *   domain: technology_governance/ai_safety
 *
 * SUMMARY:
 *   This story is ONE READING of the contested kernel ai_risk_prioritization:
 *   the near_term_harms_reading. The referent is the standing AI risk
 *   prioritization arrangement - the shared agenda that decides which AI
 *   risks get measured, funded, staffed, and regulated - assessed by this
 *   reading's own lights. From this seat the arrangement's extractiveness is
 *   high (0.72): deployed systems already produce discrimination,
 *   displacement, and surveillance in populations that have no seat at the
 *   table, while the dominant frame directs the field's attention to systems
 *   that do not yet exist. The sibling reading of the same kernel
 *   (existential_risk_reading, constraint
 *   ai_risk_prioritization__existential_risk_reading) interprets the SAME
 *   referent with a far lower epsilon, because from its seat the arrangement
 *   is what stands between humanity and extinction. The two are not one
 *   constraint viewed from two angles: their victim sets (present
 *   marginalized populations vs. future persons), timescales (0-5 years vs.
 *   civilizational), and beneficiary structures differ, and their epsilon
 *   values differ by a wide margin. They are linked through
 *   network.affects_constraints as a constraint family.
 *
 * KEY AGENTS:
 *   - - frontier_ai_developers: agenda setter and primary collector (institutional/arbitrage) - writes the risk frameworks, receives deployment legitimacy, bears the least cost
 *   - - catastrophic_risk_research_institutes: agenda-adjacent beneficiary (organized/constrained) - staffing and funding flow from the future-model frame
 *   - - welfare_and_housing_claimants: primary target (powerless/trapped) - scored by deployed systems, no exit from assessment
 *   - - warehouse_and_gig_workers: target (powerless/constrained) - surveilled and displaced, uncounted as AI risk
 *   - - racialized_surveillance_targets: target (powerless/trapped) - direct coercive exposure to deployed systems
 *   - - fairness_accountability_researchers: target and rival claimant for resources (moderate/constrained) - documents the harms the agenda does not fund
 *   - - labor_unions_and_worker_centers: excluded organized voice (organized/constrained) - has standing in labor law, none in AI standard-setting
 *   - - national_ai_safety_institutes: institutional observer (institutional/constrained) - convenes the field but is mandated around frontier evaluation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_risk_prioritization__near_term_harms_reading, 0.72).
domain_priors:suppression_score(ai_risk_prioritization__near_term_harms_reading, 0.68).
domain_priors:theater_ratio(ai_risk_prioritization__near_term_harms_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_risk_prioritization__near_term_harms_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(ai_risk_prioritization__near_term_harms_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(ai_risk_prioritization__near_term_harms_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_risk_prioritization__near_term_harms_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_risk_prioritization__near_term_harms_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_risk_prioritization__near_term_harms_reading, tangled_rope).
narrative_ontology:human_readable(ai_risk_prioritization__near_term_harms_reading, "AI Risk Prioritization Regime (Near-Term Harms Reading)").
narrative_ontology:topic_domain(ai_risk_prioritization__near_term_harms_reading, "technology_governance/ai_safety").

domain_priors:requires_active_enforcement(ai_risk_prioritization__near_term_harms_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_risk_prioritization__near_term_harms_reading, '592fe948-3661-4dfb-b47a-9c9a8b970ac1').
narrative_ontology:cs_kernel_codification('592fe948-3661-4dfb-b47a-9c9a8b970ac1', distributed).
narrative_ontology:cs_authority_grounding('592fe948-3661-4dfb-b47a-9c9a8b970ac1', distributed).
narrative_ontology:cs_reading_relation('592fe948-3661-4dfb-b47a-9c9a8b970ac1', ai_risk_prioritization__existential_risk_reading, influences).
narrative_ontology:cs_axiom('592fe948-3661-4dfb-b47a-9c9a8b970ac1', foundational, present_harm_priority).
narrative_ontology:cs_axiom_status(present_harm_priority, holdable).
narrative_ontology:cs_axiom_grounding('592fe948-3661-4dfb-b47a-9c9a8b970ac1', present_harm_priority, empirically_contingent).
narrative_ontology:cs_axiom('592fe948-3661-4dfb-b47a-9c9a8b970ac1', foundational, justice_is_risk_mitigation).
narrative_ontology:cs_axiom_status(justice_is_risk_mitigation, holdable).
narrative_ontology:cs_axiom_grounding('592fe948-3661-4dfb-b47a-9c9a8b970ac1', justice_is_risk_mitigation, deontological).
narrative_ontology:cs_axiom('592fe948-3661-4dfb-b47a-9c9a8b970ac1', secondary, audit_alone_remediates_bias).
narrative_ontology:cs_axiom_status(audit_alone_remediates_bias, overridden).
narrative_ontology:cs_axiom_grounding('592fe948-3661-4dfb-b47a-9c9a8b970ac1', audit_alone_remediates_bias, instrumental).
narrative_ontology:cs_reference_frame('592fe948-3661-4dfb-b47a-9c9a8b970ac1', deployed_harm_accountability_baseline).
narrative_ontology:cs_drift_state('592fe948-3661-4dfb-b47a-9c9a8b970ac1', contemporary_frontier_ai_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('592fe948-3661-4dfb-b47a-9c9a8b970ac1', '').
narrative_ontology:cs_kernel_id(ai_risk_prioritization__near_term_harms_reading, ai_risk_prioritization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_risk_prioritization__near_term_harms_reading, frontier_ai_developers).
narrative_ontology:constraint_beneficiary(ai_risk_prioritization__near_term_harms_reading, catastrophic_risk_research_institutes).
narrative_ontology:constraint_victim(ai_risk_prioritization__near_term_harms_reading, welfare_and_housing_claimants).
narrative_ontology:constraint_victim(ai_risk_prioritization__near_term_harms_reading, warehouse_and_gig_workers).
narrative_ontology:constraint_victim(ai_risk_prioritization__near_term_harms_reading, racialized_surveillance_targets).
narrative_ontology:constraint_victim(ai_risk_prioritization__near_term_harms_reading, fairness_accountability_researchers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Builds and deploys frontier models, funds internal safety teams, and publishes the voluntary risk frameworks that define what counts as a serious AI risk. Gains regulatory and reputational cover from an agenda centered on future models, since scrutiny aimed at hypothetical systems does not constrain present products. Can move research, compute, and deployment across jurisdictions, so it is the least exposed seat to the arrangement's costs.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, frontier_ai_developers, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_risk_prioritization__near_term_harms_reading, frontier_ai_developers, beneficiary).

% Academic and nonprofit institutes whose funding, prestige, and hiring pipelines are tied to the future-model framing. They produce the technical literature that defines the risk agenda and staff the advisory bodies that allocate attention. Their stake in the frame makes exit costly: shifting to present-harm work would mean competing in an already crowded, less-funded field.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, catastrophic_risk_research_institutes, beneficiary,
    organized, generational, constrained, global).

% Subject to automated eligibility, fraud-scoring, and risk-ranking systems in benefits and housing allocation. Errors in these systems cost them benefits, housing, or custody, and they have standing to contest an individual decision but not the model that produced it. They cannot exit the systems that assess them, and they are not seated in any AI risk prioritization venue.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, welfare_and_housing_claimants, payer,
    powerless, biographical, trapped, national).

% Monitored by productivity and safety-scoring systems, and exposed to automation of their tasks. Their injuries, surveillance, and displacement are not counted as AI risk under the dominant framing, so no mitigation budget flows to them. They can change employers but not the class of systems that manages them.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, warehouse_and_gig_workers, payer,
    powerless, biographical, constrained, global).

% Subject to facial recognition, predictive policing, and risk assessment in policing and immigration enforcement. They bear the direct coercive consequences of deployed systems and have the least ability to avoid them. Their harms are documented by audits and litigation rather than by the risk assessment apparatus.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, racialized_surveillance_targets, payer,
    powerless, biographical, trapped, local).

% Produce the audits and empirical studies that document present harms. They compete for the same safety funding as future-risk work and are routinely described as doing 'not real safety', which caps their resources and their access to standards bodies. They would gain from a present-harm prioritization but currently pay the arrangement's attention budget.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, fairness_accountability_researchers, payer,
    moderate, biographical, constrained, national).

% Represent workers affected by deployment and surveillance. They have collective standing in labor law but no seat in AI risk standard-setting, where consultation typically runs through industry and academic bodies. They would argue that displacement and monitoring are already measurable risks rather than speculative ones.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, labor_unions_and_worker_centers, excluded,
    organized, biographical, constrained, national).

% Government bodies mandated to evaluate frontier models and advise on standards. Their authority is recent and their remits are organized largely around compute thresholds and frontier capability evaluations, while consumer, labor, and civil-rights harms fall to sectoral regulators with no AI-specific expertise. They can convene the other seats but cannot reallocate the agenda on their own.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__near_term_harms_reading, national_ai_safety_institutes, observer,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_risk_prioritization__near_term_harms_reading, frontier_ai_developers).
narrative_ontology:fixing_cost_class(ai_risk_prioritization__near_term_harms_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared risk agenda for a fast-moving technology: a common vocabulary for AI risk, evaluation methods for frontier models, incident-reporting norms, and a policy consensus that capability development warrants oversight. It lets labs, funders, regulators, and researchers work from one risk taxonomy instead of duplicating incompatible ones.
% TRANSFER_FUNCTION: Moves attention, talent, philanthropic and public funding, and regulatory legitimacy toward speculative future-model risk assessment, and in exchange grants deployment legitimacy to frontier developers who adopt voluntary safety commitments. Present-day harm remediation, labor protection, and surveillance limits receive what is left over.
% ABSENT_VOICES: People subject to automated decision systems, warehouse and gig workers, and surveilled communities are rarely seated in AI risk prioritization venues, and labor unions and worker centers are excluded from standard-setting consultations. They would argue that the risks in question are already realized, attributable, and measurable, and that the prioritization has made their harms invisible rather than safe.
% DISAPPEARANCE_RATIONALE: The arrangement has organized dependents: safety institutes, frontier safety teams, funders, and a research field built around future-model evaluation. If it vanished overnight, that funding and talent would have to reallocate, frontier deployment would lose its voluntary-commitment cover, and present-harm work (audits, worker protection, surveillance regulation) would gain both resources and policy attention. The resulting landscape would not be recognizable as the current AI safety field.
% FOUNDING_PROBLEM: AI systems were becoming consequential and no shared method existed for judging which risks from them mattered, how to measure those risks, or who was accountable for them. The prioritization regime was built to give a fast-moving field a common risk agenda and a set of safety norms.
% FOUNDING_PROBLEM_CORROBORATION: Frontier developers and catastrophic-risk institutes attest that the founding problem is still live and is fundamentally about future models. Civil-society AI justice coalitions, worker centers, and independent fairness researchers attest that it is answered for the speculative branch while the present-harm branch remains untouched. External corroboration for the present-harm side comes from the audit literature documenting measurable deployed-system harms and from sectoral regulators who process harm complaints without AI-specific authority; no party outside the benefiting set attests that the current allocation is proportioned to where the harm is.
narrative_ontology:disappearance_verdict(ai_risk_prioritization__near_term_harms_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_risk_prioritization__near_term_harms_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_risk_prioritization__near_term_harms_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_risk_prioritization__near_term_harms_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_risk_prioritization__near_term_harms_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_risk_prioritization__near_term_harms_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_risk_prioritization__near_term_harms_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_risk_prioritization__near_term_harms_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.72) is authored high because the arrangement transfers attention and money from harms that are measurable now to risks that are speculative on the relevant policy horizon, and because the transfer is not compensated to the populations bearing the present harms. Suppression (0.68) is high because the frame is maintained institutionally - funding gates, credibility norms, the routine description of present-harm work as 'not real safety' - rather than by participant preference. Theater (0.55) is moderate-high: voluntary commitments, red-teaming demonstrations, and published capability evaluations perform safety while binding deployment only weakly. Accessibility collapse (0.45) is moderate, not high: alternatives are not extinguished - sectoral regulators, audits, civil-society coalitions, and the EU-style statutory approach remain live - which is also why resistance (0.60) is substantial. The three measurement series share ONE time grid (0, 6, 12, 18, 24, 30; the first three points are observed record, the last three are projections of the same trajectory). suppression_requirement is authored because the enforcement capacity of the arrangement genuinely grew over the interval - evaluation institutes, compute thresholds, frontier safety frameworks - while staying oriented to the frontier frame. The leveled coercion grid is deliberately NOT authored: this story does not resolve coercion intensity separately at individual, organizational, class, and structural levels, and an absent grid is the honest state rather than a defect.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently from the same structure. From the frontier developer's position the arrangement is coordination it built and funds: shared evaluations, incident norms, a serious field. From the claimant's or surveillance target's position the same arrangement is an unaccountable scoring apparatus whose errors are final and whose designers are not in the room. From the fairness researcher's position it is a credibility gate that decides which evidence counts as safety. From the safety institute's position it is a mandate received, not chosen. The engine computes these divergences from power and exit; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: frontier developers (institutional, arbitrage exit) collect deployment legitimacy and can leave any jurisdiction; research institutes (organized, constrained) collect funding and prestige but are locked into the frame. Targets sit near the target end: claimants and surveillance subjects are powerless with trapped exit - the engine should place them closest to full-target directionality - while warehouse workers (constrained) and fairness researchers (moderate, constrained) sit somewhat less extreme. The excluded union seat is structurally outside the transfer, and the observer institute is neither collecting nor paying. No directionality overrides are authored because the beneficiary/victim declarations plus exit options already distinguish every seat; the two institutional seats differ by role rather than by an override the power atom could express.
 *
 * MANDATROPHY ANALYSIS:
 *   The claim is tangled_rope, not snare, because a genuine coordination function survives: a shared risk vocabulary, evaluation methodology, and incident-reporting norms are real goods that would be costly to rebuild, and the arrangement is not pure cover. But it is not rope either: the same structure concentrates the gains with developers and the future-risk establishment while the costs land on people who never entered the conversation, and it requires active enforcement (funding gates, institutional legitimacy, publication norms) to hold. The founding-problem status is authored 'contested' rather than 'dead' precisely so the mismatch consumer does not read this as a zombie: the parties genuinely dispute whether the founding problem is solved, and the near-term reading's answer is that it is solved for the speculative branch and untouched for the present one. If the coordination function atrophied entirely, the engine should compute this as snare; if the extraction were compensated or exited freely, as rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly do the near-term and existential readings of ai_risk_prioritization disagree structurally?',
    'Cross-reading comparison of the two stories'' beneficiary and victim declarations, time horizons, and authored epsilon over the same referent: if the disagreement is confined to priority weights, both readings share one constraint; if it changes the victim set and timescale, they are distinct constraints over a shared kernel.',
    'If the readings differ only in weighting, a single constraint with an observer axis would suffice; if they differ in victim set, they are separate constraints and epsilon must be authored per reading rather than averaged.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement between the near-term and existential readings.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the existential_risk_reading change structurally if it were the authored reading?',
    'Compare against the sibling story ai_risk_prioritization__existential_risk_reading: the expected changes are victim set (future persons rather than present populations), time horizon (civilizational), beneficiary set (humanity rather than developers), and a much lower epsilon for the same referent.',
    'If the sibling''s epsilon is near zero for the same referent, this reading''s 0.72 is reading-indexed and the two must never be merged into a single score.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between this reading and its sibling.').

omega_variable(
    harm_measurability_asymmetry,
    'Are present deployed-system harms measurable and attributable enough to ground prioritization, and are existential risks measurable enough to justify their current share?',
    'Audit and litigation records, injury and displacement statistics, and evaluation science for both risk classes, compared on the same evidence standard.',
    'If present harms are well-measured and existential risks are not, the current allocation runs against the evidence; if both are poorly measured, the disagreement is about values rather than evidence and the classification should shift toward the preference axis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(harm_measurability_asymmetry, empirical, 'Whether the evidence base supports the current allocation.').

omega_variable(
    substitution_vs_complementarity,
    'Are near-term harm mitigation and existential risk mitigation substitutes or complements?',
    'Evidence on whether interpretability, evaluation, and governance capacity built for one agenda transfers to the other, tracked across funded programs.',
    'If complements, the prioritization dispute is less zero-sum than either reading claims; if substitutes, the allocation is a direct transfer between victim groups and the extraction reading is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(substitution_vs_complementarity, empirical, 'Whether the two risk agendas trade off against each other.').

omega_variable(
    suppression_mechanism,
    'Is the marginalization of present-harm work structural (funding, institutional access) or internalized (researchers adopting the future-risk frame as the serious one)?',
    'Post-exit trajectory: follow researchers who move into present-harm work and observe whether the credibility penalty follows them; compare funding outcomes for identical proposals under different framings.',
    'If internalized, reallocating funding alone will not shift the agenda, and the suppression component of this story understates the constraint''s durability.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of present-harm work.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_risk_prioritization__near_term_harms_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_r_tr_t0, ai_risk_prioritization__near_term_harms_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(ai_r_tr_t0, observed).
narrative_ontology:measurement(ai_r_tr_t6, ai_risk_prioritization__near_term_harms_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement_basis(ai_r_tr_t6, observed).
narrative_ontology:measurement(ai_r_tr_t12, ai_risk_prioritization__near_term_harms_reading, theater_ratio, 12, 0.36).
narrative_ontology:measurement_basis(ai_r_tr_t12, observed).
narrative_ontology:measurement(ai_r_tr_t18, ai_risk_prioritization__near_term_harms_reading, theater_ratio, 18, 0.44).
narrative_ontology:measurement_basis(ai_r_tr_t18, projected).
narrative_ontology:measurement(ai_r_tr_t24, ai_risk_prioritization__near_term_harms_reading, theater_ratio, 24, 0.51).
narrative_ontology:measurement_basis(ai_r_tr_t24, projected).
narrative_ontology:measurement(ai_r_tr_t30, ai_risk_prioritization__near_term_harms_reading, theater_ratio, 30, 0.55).
narrative_ontology:measurement_basis(ai_r_tr_t30, projected).

% Extraction over time
narrative_ontology:measurement(ai_r_be_t0, ai_risk_prioritization__near_term_harms_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement_basis(ai_r_be_t0, observed).
narrative_ontology:measurement(ai_r_be_t6, ai_risk_prioritization__near_term_harms_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement_basis(ai_r_be_t6, observed).
narrative_ontology:measurement(ai_r_be_t12, ai_risk_prioritization__near_term_harms_reading, base_extractiveness, 12, 0.6).
narrative_ontology:measurement_basis(ai_r_be_t12, observed).
narrative_ontology:measurement(ai_r_be_t18, ai_risk_prioritization__near_term_harms_reading, base_extractiveness, 18, 0.66).
narrative_ontology:measurement_basis(ai_r_be_t18, projected).
narrative_ontology:measurement(ai_r_be_t24, ai_risk_prioritization__near_term_harms_reading, base_extractiveness, 24, 0.7).
narrative_ontology:measurement_basis(ai_r_be_t24, projected).
narrative_ontology:measurement(ai_r_be_t30, ai_risk_prioritization__near_term_harms_reading, base_extractiveness, 30, 0.72).
narrative_ontology:measurement_basis(ai_r_be_t30, projected).

% Suppression requirement over time
narrative_ontology:measurement(ai_r_su_t0, ai_risk_prioritization__near_term_harms_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement_basis(ai_r_su_t0, observed).
narrative_ontology:measurement(ai_r_su_t6, ai_risk_prioritization__near_term_harms_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement_basis(ai_r_su_t6, observed).
narrative_ontology:measurement(ai_r_su_t12, ai_risk_prioritization__near_term_harms_reading, suppression_requirement, 12, 0.48).
narrative_ontology:measurement_basis(ai_r_su_t12, observed).
narrative_ontology:measurement(ai_r_su_t18, ai_risk_prioritization__near_term_harms_reading, suppression_requirement, 18, 0.56).
narrative_ontology:measurement_basis(ai_r_su_t18, projected).
narrative_ontology:measurement(ai_r_su_t24, ai_risk_prioritization__near_term_harms_reading, suppression_requirement, 24, 0.63).
narrative_ontology:measurement_basis(ai_r_su_t24, projected).
narrative_ontology:measurement(ai_r_su_t30, ai_risk_prioritization__near_term_harms_reading, suppression_requirement, 30, 0.68).
narrative_ontology:measurement_basis(ai_r_su_t30, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_risk_prioritization__near_term_harms_reading, resource_allocation).
narrative_ontology:affects_constraint(ai_risk_prioritization__near_term_harms_reading, ai_risk_prioritization__existential_risk_reading).

% DUAL FORMULATION NOTE:
% Constraint family over the ai_risk_prioritization kernel: this near-term harms reading and the existential risk reading are two constraints with different epsilons over one referent. They are linked rather than merged because changing the observable from present deployed-system harm to future catastrophic potential changes epsilon by a wide margin - which by the epsilon-invariance principle means the observer is looking at two constraints, not one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
