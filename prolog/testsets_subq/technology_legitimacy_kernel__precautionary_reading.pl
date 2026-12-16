% ============================================================================
% CONSTRAINT STORY: technology_legitimacy_kernel__precautionary_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_technology_legitimacy_kernel__precautionary_reading, []).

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
 *   constraint_id: technology_legitimacy_kernel__precautionary_reading
 *   human_readable: Precautionary Technology-Legitimacy Criterion (Bounded and Reversible Within a Generation)
 *   domain: energy_policy/climate_mitigation/technology_governance
 *
 * SUMMARY:
 *   The constraint is a legitimacy criterion: a climate-mitigation technology
 *   is admissible only if its worst-case failure modes and legacy costs are
 *   bounded and reversible within a generation. It is one reading of the
 *   technology-legitimacy kernel; the sibling readings make dispatchable firm
 *   capacity or deployment speed the test instead. In operation the criterion
 *   is administered by regulators through permitting, environmental review
 *   and green-finance taxonomies, and interpreted by courts and advocacy
 *   networks. Its coordination core is real: long-tail technology risk is
 *   borne by parties who did not choose it, and a common admissibility test
 *   aligns authorization horizons with consequence horizons across
 *   jurisdictions. Its extraction is also real: the reversibility test is
 *   applied sequentially rather than comparatively, so a technology is judged
 *   against its own hypothetical worst case rather than against the worst
 *   case of what would replace it. That asymmetry moves renewables into the
 *   beneficiary set, excludes nuclear on waste-legacy grounds, and pushes
 *   reliability and cost burdens onto grid operators and households. Claim
 *   and metrics are authored independently: the constraint is claimed as a
 *   hybrid of genuine coordination and asymmetric extraction, and the metrics
 *   describe substantially extractive, actively enforced operation.
 *
 * KEY AGENTS:
 *   - environmental_regulators: agenda setter (institutional/constrained) â administers the admissibility test
 *   - precautionary_advocacy_networks: beneficiary and interpretive agenda setter (organized/mobile)
 *   - renewable_energy_incumbents: primary beneficiary (organized/mobile) â technologies that pass the reversibility test
 *   - nuclear_technology_developers: payer (powerful/constrained) â excluded on waste-legacy and accident-tail grounds
 *   - grid_reliability_operators: payer (institutional/constrained) â absorbs intermittency costs
 *   - energy_poor_households: payer (powerless/trapped) â tariff and reliability exposure
 *   - future_generations: payer and putative beneficiary (powerless/trapped) â cannot speak
 *   - nuclear_host_communities: excluded (powerless/constrained) â not in the room where reversibility is defined
 *   - comparative_risk_assessors: analytical observer (moderate/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(technology_legitimacy_kernel__precautionary_reading, 0.74).
domain_priors:suppression_score(technology_legitimacy_kernel__precautionary_reading, 0.76).
domain_priors:theater_ratio(technology_legitimacy_kernel__precautionary_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(technology_legitimacy_kernel__precautionary_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__precautionary_reading, suppression_requirement, 0.76).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__precautionary_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(technology_legitimacy_kernel__precautionary_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__precautionary_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(technology_legitimacy_kernel__precautionary_reading, tangled_rope).
narrative_ontology:human_readable(technology_legitimacy_kernel__precautionary_reading, "Precautionary Technology-Legitimacy Criterion (Bounded and Reversible Within a Generation)").
narrative_ontology:topic_domain(technology_legitimacy_kernel__precautionary_reading, "energy_policy/climate_mitigation/technology_governance").

domain_priors:requires_active_enforcement(technology_legitimacy_kernel__precautionary_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(technology_legitimacy_kernel__precautionary_reading, 'd7189082-28d7-4db7-8a4b-62619096c44e').
narrative_ontology:cs_kernel_codification('d7189082-28d7-4db7-8a4b-62619096c44e', fixed_text).
narrative_ontology:cs_authority_grounding('d7189082-28d7-4db7-8a4b-62619096c44e', lineage).
narrative_ontology:cs_interpretation_layer_present('d7189082-28d7-4db7-8a4b-62619096c44e').
narrative_ontology:cs_reading_relation('d7189082-28d7-4db7-8a4b-62619096c44e', technology_legitimacy_kernel__reliability_primacy_reading, influences).
narrative_ontology:cs_reading_relation('d7189082-28d7-4db7-8a4b-62619096c44e', technology_legitimacy_kernel__velocity_primacy_reading, coexists_with).
narrative_ontology:cs_axiom('d7189082-28d7-4db7-8a4b-62619096c44e', foundational, irreversibility_disqualifies_regardless_of_mitigation_benefit).
narrative_ontology:cs_axiom_status(irreversibility_disqualifies_regardless_of_mitigation_benefit, holdable).
narrative_ontology:cs_axiom_grounding('d7189082-28d7-4db7-8a4b-62619096c44e', irreversibility_disqualifies_regardless_of_mitigation_benefit, deontological).
narrative_ontology:cs_axiom('d7189082-28d7-4db7-8a4b-62619096c44e', foundational, legacy_horizon_is_one_generation).
narrative_ontology:cs_axiom_status(legacy_horizon_is_one_generation, holdable).
narrative_ontology:cs_axiom_grounding('d7189082-28d7-4db7-8a4b-62619096c44e', legacy_horizon_is_one_generation, conventional).
narrative_ontology:cs_reference_frame('d7189082-28d7-4db7-8a4b-62619096c44e', reversibility_bounded_legitimacy).
narrative_ontology:cs_drift_state('d7189082-28d7-4db7-8a4b-62619096c44e', contemporary_net_zero_planning, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('d7189082-28d7-4db7-8a4b-62619096c44e', '').
narrative_ontology:cs_kernel_id(technology_legitimacy_kernel__precautionary_reading, technology_legitimacy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__precautionary_reading, renewable_energy_incumbents).
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__precautionary_reading, precautionary_advocacy_networks).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__precautionary_reading, nuclear_technology_developers).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__precautionary_reading, grid_reliability_operators).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__precautionary_reading, energy_poor_households).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__precautionary_reading, future_generations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__precautionary_reading, future_generations).
narrative_ontology:constraint_vindicates(technology_legitimacy_kernel__precautionary_reading, precautionary_principle_doctrine).
narrative_ontology:constraint_vindicates(technology_legitimacy_kernel__precautionary_reading, intergenerational_equity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the admissibility test through permitting, environmental review and licensing. They decide, technology by technology, whether a worst case is bounded and a legacy reversible within a generation, so their discretion is the point where the criterion becomes an actual decision. They gain mandate and budget from the test's authority, cannot exit the role, and their judgments are reviewable by courts.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, environmental_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Environmental organizations, legal scholars and public-interest litigators who promote and defend the criterion. They collect legitimacy, funding and policy influence from its standing. They do not run it, but they supply most of the interpretive arguments regulators and courts use. Exit is easy for them individually and organizationally, which is why the criterion's persistence is not hostage to any single one of them.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, precautionary_advocacy_networks, beneficiary,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(technology_legitimacy_kernel__precautionary_reading, precautionary_advocacy_networks, agenda_setter).

% Solar, wind and storage developers and manufacturers whose products pass the reversibility test: modules are decommissioned, land is restored, and no waste outlives the institutions that produced it. They receive permitting priority, green-finance eligibility and public legitimacy relative to technologies that fail the test. They can redeploy capital to other markets, so the criterion's continuation is valuable to them but never existential.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, renewable_energy_incumbents, beneficiary,
    organized, generational, mobile, global).

% Utilities, vendors and state-owned enterprises whose technology is excluded or heavily conditioned by the test on grounds of waste legacy and accident tails. They bear the cost in lost green-finance access, longer licensing paths and a public legitimacy deficit. Their exit is constrained: capital is sunk, plants run for decades, and a reactor cannot be relocated. They argue the test is applied to their waste stream but not to the land, material and replacement legacies of the technologies it admits.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, nuclear_technology_developers, payer,
    powerful, generational, constrained, national).

% Transmission and distribution operators who must keep supply stable with the technology set the criterion admits. They absorb the cost of intermittency in storage, reserve margins, curtailment and interconnection queues, and they are held accountable for outages the exclusions make harder to prevent. They cannot exit the obligation to serve; they can only buy their way to reliability, and ratepayers fund it.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, grid_reliability_operators, payer,
    institutional, immediate, constrained, regional).

% Households for whom electricity is a large share of income, or who lack it altogether. They carry the near-term cost of the admitted technology set through system costs passed into tariffs, and they bear the reliability consequences. They have no voice in the assessment process and no exit from the tariff. In high-emitting regions they are also the people for whom dispatchable clean capacity is the fastest route out of biomass and coal.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, energy_poor_households, payer,
    powerless, immediate, trapped, regional).

% The parties the test is argued to protect and the parties who cannot speak in it. They inherit whatever waste the admitted technologies leave, and they also inherit the climate consequences of the capacity that the exclusions delay. Whether they are net beneficiaries or net payers depends on empirical questions no one has settled. They have no exit and no representation.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, future_generations, payer,
    powerless, generational, trapped, universal).
narrative_ontology:stakeholder_secondary_role(technology_legitimacy_kernel__precautionary_reading, future_generations, beneficiary).

% Communities near existing waste storage, mining and fuel-cycle sites. They would have a great deal to say about what counts as a manageable legacy, and they are not in the room where the criterion is interpreted. Their situation is the practical test case for the word reversible, and they are rarely consulted by either the advocacy networks or the regulators who use it.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, nuclear_host_communities, excluded,
    powerless, generational, constrained, local).

% Risk analysts, energy-system modelers and historians of technology who compare failure modes across technologies rather than one at a time. They testify, publish and model. Their central observation is that the test is applied sequentially rather than comparatively: a technology is judged against its own hypothetical worst case, not against the worst case of what would replace it. Their seat is analytical; they neither collect nor pay.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__precautionary_reading, comparative_risk_assessors, observer,
    moderate, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(technology_legitimacy_kernel__precautionary_reading, renewable_energy_incumbents).
narrative_ontology:fixing_cost_class(technology_legitimacy_kernel__precautionary_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one cross-jurisdictional admissibility test for technologies whose failure modes could be catastrophic and whose legacies outlive the decision-makers who authorize them. It aligns the time horizon of authorization with the time horizon of consequence, so that a single state or firm cannot impose irreversible costs on parties who never consented.
% TRANSFER_FUNCTION: Moves market access, permitting priority, green-finance eligibility and public legitimacy toward technologies whose decommissioning is tractable (solar, wind, storage) and away from those with multi-generational waste or accident tails (nuclear). It also moves near-term reliability and cost burdens onto grid operators and households, and moves forgone clean firm capacity onto the future as delayed decarbonization.
% ABSENT_VOICES: Future generations, who bear the irreversible costs either way and cannot speak; host communities near waste facilities; and the roughly one billion people without reliable electricity, for whom dispatchable clean capacity is the shortest path out of biomass and coal. Their objection reaches the conversation only indirectly, through nuclear developers and grid operators, who have a commercial stake and therefore a hearing.
% DISAPPEARANCE_RATIONALE: Permitting regimes, environmental impact review, green-finance taxonomies, insurance, liability allocation and treaty language all key off an admissibility test of this shape. Removing it overnight would reprice nuclear and large-infrastructure projects within weeks and reopen the question of who bears long-tail risk, which is currently answered by exclusion.
% FOUNDING_PROBLEM: Long-tail technology risk is borne by parties who did not choose it and cannot be compensated after the fact: waste that outlives institutions, accidents whose costs are unbounded in time and space. The criterion exists to make that asymmetry a decision rule rather than a footnote.
% FOUNDING_PROBLEM_CORROBORATION: The irreversibility problem itself is attested from outside the beneficiary set by IPCC risk assessments, IAEA waste-safety literature, insurance and liability scholarship, and comparative-risk analysts, all of whom document multi-generational waste and accident tails. What is contested is whether the applied criterion tracks that problem: comparative risk assessors and nuclear safety engineers note that spent-fuel inventories are monitored and retrievable, while dam, land-use and material legacies of admitted technologies are not obviously more reversible. The renewables industry, a beneficiary, attests the criterion's accuracy; no disinterested party attests the current exclusion set.
narrative_ontology:disappearance_verdict(technology_legitimacy_kernel__precautionary_reading, world_rearranges).
narrative_ontology:founding_problem_status(technology_legitimacy_kernel__precautionary_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(technology_legitimacy_kernel__precautionary_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(technology_legitimacy_kernel__precautionary_reading, 'none', 1).
narrative_ontology:epsilon_provenance(technology_legitimacy_kernel__precautionary_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(technology_legitimacy_kernel__precautionary_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(technology_legitimacy_kernel__precautionary_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(technology_legitimacy_kernel__precautionary_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.74 at the end of the interval) is high because the criterion allocates market access and legitimacy, not merely risk information: exclusion from the admitted set is enforced through permitting, finance and liability. Suppression (0.76) is higher still because the exclusion set persists through active regulatory machinery rather than participant preference, as the sustained resistance from nuclear developers and reliability operators shows. Theater (0.48) is moderate-high: bounded and reversible within a generation are rarely operationalized quantitatively, and most determinations are qualitative judgments made by the same regulators whose mandate the criterion expands. Accessibility collapse (0.52) is middling because technology-neutral and comparative-risk alternatives exist and are actively argued. Resistance (0.62) is substantial. The series runs on one shared grid of six time points from the criterion's codification in climate policy (t=0) to the contemporary net-zero planning era (t=30), so every tracked metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's and the advocacy network's seat the criterion is a prudent guard against catastrophic, uncompensable harm. From the nuclear developer's or grid operator's seat the same structure is an admissibility rule that preselects winners and assigns costs to parties who never consented to the selection. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Renewable incumbents and advocacy networks are declared beneficiaries: the criterion subsidizes them with legitimacy, finance access and permitting priority, so their directionality sits near the beneficiary end (lowest for the mobile incumbents, who can also leave). Nuclear developers, grid operators, energy-poor households and future generations are declared victims and sit toward the target end, with the trapped seats (households, future generations) nearer the full-target pole than the constrained institutional seats, because their exit is blocked rather than merely costly. Host communities are excluded rather than coordinated, and comparative risk assessors sit at the analytical midpoint by construction.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live: long-tail technology risk is real and uncompensated. The mandatrophy question is whether the applied criterion still tracks that problem or has become a legitimacy vocabulary for incumbent selection. The structural data support neither pure coordination nor pure extraction. Pure coordination is ruled out because the exclusion set correlates with concentrated market benefit and because the test is applied sequentially rather than comparatively. Pure extraction is ruled out because the reversibility property is genuine for admitted technologies, and because some admissibility rule would be needed under any conceivable arrangement. The hybrid classification is what the data support; the omega variables carry the unresolved part rather than resolving it by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this precautionary reading and its sibling readings located?',
    'Compare the three readings'' admissibility criteria over the same technology set: each ranks the same technologies differently, so the disagreement can be located at the criterion rather than at the physical facts.',
    'If the readings differ only in ranking criterion, the kernel is a genuine normative dispute and each reading is a legitimate constraint with its own epsilon. If they differ on the facts, one reading is empirically wrong and the kernel is not reading-relative.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement among the precautionary, reliability-primacy and velocity-primacy readings.').

omega_variable(
    sibling_reliability_structural_delta,
    'What would the reliability_primacy_reading change structurally if it were the operative reading?',
    'Author the sibling reading and compare beneficiary and victim sets: reliability primacy would admit dispatchable firm sources, moving nuclear into the beneficiary set and shifting victims toward consumers exposed to blackouts and curtailment.',
    'Under reliability primacy the directionality of nuclear developers flips from target to beneficiary and grid operators become less extractive; this reading''s exclusion set becomes that reading''s admitted set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reliability_structural_delta, conceptual, 'Structural delta of the sibling reliability-primacy reading.').

omega_variable(
    sibling_velocity_structural_delta,
    'What would the velocity_primacy_reading change structurally if it were the operative reading?',
    'Author the sibling reading and compare: velocity primacy admits technologies on deployment-rate grounds, so slow-to-build technologies leave the beneficiary set regardless of reversibility, and near-term energy-poor populations enter it as beneficiaries of faster capacity.',
    'Under velocity primacy the reversibility test is subordinated to the carbon budget, and long-tail legacy becomes an accepted cost rather than a disqualification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_velocity_structural_delta, conceptual, 'Structural delta of the sibling velocity-primacy reading.').

omega_variable(
    future_generations_beneficiary_or_victim,
    'Are future generations the beneficiaries the criterion protects, or the victims of the clean capacity it delays?',
    'Integrated assessment comparing the irreversible costs avoided by exclusion against the climate costs of slower decarbonization, under both high-innovation and low-innovation assumptions.',
    'If net beneficiaries, future generations belong in the beneficiary set and the extraction measure falls. If net payers, the protective framing is substantially a cover story and the classification moves toward pure extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(future_generations_beneficiary_or_victim, empirical, 'Net direction of the criterion''s effect on future generations.').

omega_variable(
    reversibility_operationalization,
    'Is ''bounded and reversible within a generation'' operationalized, or is it discretionary?',
    'Audit permitting and finance decisions for quantitative reversibility criteria and count how many determinations cite a measured bound rather than a qualitative judgment.',
    'If discretionary, theater is higher than authored and the regulator''s discretion, not the test, is the real object of the constraint. If operationalized, extraction is traceable to the test rather than the administrator.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reversibility_operationalization, empirical, 'Whether the reversibility test is measured or judged.').

omega_variable(
    nuclear_exclusion_symmetry,
    'Is the test applied symmetrically, given that nuclear waste is monitored and retrievable while the dam, land-use and material legacies of admitted technologies are not obviously more reversible?',
    'Comparative legacy assessment per unit of energy delivered, counting land, materials and decommissioning burden for each admitted and each excluded technology.',
    'If asymmetric, the exclusion set is not derived from the criterion and the constraint''s extraction is higher than the criterion''s own logic implies. If symmetric, the exclusion is the criterion''s honest consequence.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(nuclear_exclusion_symmetry, conceptual, 'Whether the reversibility test is applied symmetrically across technologies.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(technology_legitimacy_kernel__precautionary_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tech_tr_t0, technology_legitimacy_kernel__precautionary_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(tech_tr_t6, technology_legitimacy_kernel__precautionary_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(tech_tr_t12, technology_legitimacy_kernel__precautionary_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(tech_tr_t18, technology_legitimacy_kernel__precautionary_reading, theater_ratio, 18, 0.38).
narrative_ontology:measurement(tech_tr_t24, technology_legitimacy_kernel__precautionary_reading, theater_ratio, 24, 0.44).
narrative_ontology:measurement(tech_tr_t30, technology_legitimacy_kernel__precautionary_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(tech_be_t0, technology_legitimacy_kernel__precautionary_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(tech_be_t6, technology_legitimacy_kernel__precautionary_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(tech_be_t12, technology_legitimacy_kernel__precautionary_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(tech_be_t18, technology_legitimacy_kernel__precautionary_reading, base_extractiveness, 18, 0.64).
narrative_ontology:measurement(tech_be_t24, technology_legitimacy_kernel__precautionary_reading, base_extractiveness, 24, 0.7).
narrative_ontology:measurement(tech_be_t30, technology_legitimacy_kernel__precautionary_reading, base_extractiveness, 30, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(tech_su_t0, technology_legitimacy_kernel__precautionary_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(tech_su_t6, technology_legitimacy_kernel__precautionary_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(tech_su_t12, technology_legitimacy_kernel__precautionary_reading, suppression_requirement, 12, 0.56).
narrative_ontology:measurement(tech_su_t18, technology_legitimacy_kernel__precautionary_reading, suppression_requirement, 18, 0.64).
narrative_ontology:measurement(tech_su_t24, technology_legitimacy_kernel__precautionary_reading, suppression_requirement, 24, 0.7).
narrative_ontology:measurement(tech_su_t30, technology_legitimacy_kernel__precautionary_reading, suppression_requirement, 30, 0.76).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(technology_legitimacy_kernel__precautionary_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(technology_legitimacy_kernel__precautionary_reading, reliability_primacy_reading).
narrative_ontology:affects_constraint(technology_legitimacy_kernel__precautionary_reading, velocity_primacy_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of technology_legitimacy_kernel: the precautionary reading (admissibility by bounded and reversible worst case), the reliability-primacy reading (admissibility by dispatchable firm capacity) and the velocity-primacy reading (admissibility by deployability inside the carbon budget). Each reading carries its own epsilon, its own beneficiary and victim sets, and its own classification; they are linked here rather than merged, because measuring legitimacy one way yields a clearly different extraction profile than measuring it another way.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
