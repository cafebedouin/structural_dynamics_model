% ============================================================================
% CONSTRAINT STORY: human_transcendence_pathway__technocratic_vs_incarnational_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_human_transcendence_pathway__technocratic_vs_incarnational_reading, []).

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
 *   constraint_id: human_transcendence_pathway__technocratic_vs_incarnational_reading
 *   human_readable: Technocratic Optimization Regime over Human Limits
 *   domain: technology_ethics/political_theology/bioethics
 *
 * SUMMARY:
 *   At issue is the operative pathway to transcendence dominant in
 *   late-industrial societies: a regime of medicine, markets, and
 *   administration that treats human limits as engineering defects and
 *   allocates standing by measured optimized capacity. Its coordination
 *   function is genuine (disease treatment, assistive technology, pain
 *   relief, standardized outcome measurement); its extraction is equally real
 *   (longevity and enhancement advantages bought by wealthy households,
 *   revenue accruing to the firms that own the pipeline, exclusion of people
 *   whose bodies register as inefficiency). This constraint is the
 *   technocratic_vs_incarnational_reading of the human_transcendence_pathway
 *   kernel: it assesses that standing arrangement by holding it against the
 *   incarnational claim that transcendence is received as gift in
 *   vulnerability rather than manufactured by optimization. Following the
 *   kernel-reading referent rule, extractiveness is assessed on the
 *   technocratic arrangement under contest, not on the incarnational
 *   community's own practice. The claim and the metrics are authored
 *   independently: the regime's advocates present it as pure coordination,
 *   the authored claim is tangled_rope, and the metrics describe
 *   substantially extractive, actively enforced operation.
 *
 * KEY AGENTS:
 *   - enhancement_technology_firms: agenda-setter and primary beneficiary (institutional/arbitrage) - sets the optimization standard and collects its revenues
 *   - enhancement_capable_elites: primary beneficiary (powerful/mobile) - converts wealth into biological and positional advantage
 *   - competitive_state_administrations: agenda-setter and partial beneficiary (institutional/constrained) - administers the eligibility metrics and is disciplined by competitiveness
 *   - disabled_and_chronically_ill_people: primary target (powerless/constrained) - bears selection, normalization, and exclusion
 *   - aging_and_dying_people: target (powerless/trapped) - the limit the regime cannot optimize away
 *   - algorithmic_managed_workforce: target (moderate/constrained) - disciplined by optimization metrics, retains collective agency
 *   - incarnational_solidarity_communities: excluded counter-voice (organized/constrained) - practices gift-in-vulnerability outside the technical venues
 *   - catholic_social_teaching_authority: analytical observer (institutional/analytical) - articulates the incarnational anthropology publicly
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(human_transcendence_pathway__technocratic_vs_incarnational_reading, 0.72).
domain_priors:suppression_score(human_transcendence_pathway__technocratic_vs_incarnational_reading, 0.68).
domain_priors:theater_ratio(human_transcendence_pathway__technocratic_vs_incarnational_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(human_transcendence_pathway__technocratic_vs_incarnational_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(human_transcendence_pathway__technocratic_vs_incarnational_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(human_transcendence_pathway__technocratic_vs_incarnational_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(human_transcendence_pathway__technocratic_vs_incarnational_reading, tangled_rope).
narrative_ontology:human_readable(human_transcendence_pathway__technocratic_vs_incarnational_reading, "Technocratic Optimization Regime over Human Limits").
narrative_ontology:topic_domain(human_transcendence_pathway__technocratic_vs_incarnational_reading, "technology_ethics/political_theology/bioethics").

domain_priors:requires_active_enforcement(human_transcendence_pathway__technocratic_vs_incarnational_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(human_transcendence_pathway__technocratic_vs_incarnational_reading, '9be651da-155a-45ce-a0bb-44cc922d3194').
narrative_ontology:cs_kernel_codification('9be651da-155a-45ce-a0bb-44cc922d3194', distributed).
narrative_ontology:cs_authority_grounding('9be651da-155a-45ce-a0bb-44cc922d3194', distributed).
narrative_ontology:cs_reading_relation('9be651da-155a-45ce-a0bb-44cc922d3194', human_transcendence_pathway__babel_reading, influences).
narrative_ontology:cs_reading_relation('9be651da-155a-45ce-a0bb-44cc922d3194', human_transcendence_pathway__jerusalem_reading, coexists_with).
narrative_ontology:cs_axiom('9be651da-155a-45ce-a0bb-44cc922d3194', foundational, transcendence_is_received_as_gift_not_secured_by_optimization).
narrative_ontology:cs_axiom_status(transcendence_is_received_as_gift_not_secured_by_optimization, holdable).
narrative_ontology:cs_axiom_grounding('9be651da-155a-45ce-a0bb-44cc922d3194', transcendence_is_received_as_gift_not_secured_by_optimization, theological).
narrative_ontology:cs_axiom('9be651da-155a-45ce-a0bb-44cc922d3194', foundational, vulnerability_is_a_locus_of_dignity_not_a_defect_to_be_eliminated).
narrative_ontology:cs_axiom_status(vulnerability_is_a_locus_of_dignity_not_a_defect_to_be_eliminated, holdable).
narrative_ontology:cs_axiom_grounding('9be651da-155a-45ce-a0bb-44cc922d3194', vulnerability_is_a_locus_of_dignity_not_a_defect_to_be_eliminated, deontological).
narrative_ontology:cs_reference_frame('9be651da-155a-45ce-a0bb-44cc922d3194', incarnational_gift_anthropology).
narrative_ontology:cs_drift_state('9be651da-155a-45ce-a0bb-44cc922d3194', late_technocratic_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('9be651da-155a-45ce-a0bb-44cc922d3194', '').
narrative_ontology:cs_kernel_id(human_transcendence_pathway__technocratic_vs_incarnational_reading, human_transcendence_pathway).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(human_transcendence_pathway__technocratic_vs_incarnational_reading, enhancement_capable_elites).
narrative_ontology:constraint_beneficiary(human_transcendence_pathway__technocratic_vs_incarnational_reading, enhancement_technology_firms).
narrative_ontology:constraint_beneficiary(human_transcendence_pathway__technocratic_vs_incarnational_reading, competitive_state_administrations).
narrative_ontology:constraint_victim(human_transcendence_pathway__technocratic_vs_incarnational_reading, disabled_and_chronically_ill_people).
narrative_ontology:constraint_victim(human_transcendence_pathway__technocratic_vs_incarnational_reading, aging_and_dying_people).
narrative_ontology:constraint_victim(human_transcendence_pathway__technocratic_vs_incarnational_reading, algorithmic_managed_workforce).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Develop, patent, and sell enhancement, longevity, and assistive technologies, and set the clinical endpoints and reimbursement categories that define what counts as optimized. Revenue flows from patients, insurers, and public research funds; capital and production can move across jurisdictions, so they bear little of the regime's downside.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, enhancement_technology_firms, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(human_transcendence_pathway__technocratic_vs_incarnational_reading, enhancement_technology_firms, beneficiary).

% Households and individuals wealthy enough to buy optimization for themselves and their children: concierge longevity medicine, selective reproduction, and education engineered around measurable advantage. They convert wealth into biological and positional advantage and can relocate to whichever jurisdiction serves them best.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, enhancement_capable_elites, beneficiary,
    powerful, biographical, mobile, global).

% Fund, license, and administer the regime through public research, reimbursement schedules, disability and work-capability assessments, and productivity statistics. They capture fiscal gains from an optimized population, but inter-state competition disciplines them into tightening the very metrics whose costs they can see.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, competitive_state_administrations, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(human_transcendence_pathway__technocratic_vs_incarnational_reading, competitive_state_administrations, beneficiary).

% Their bodies register as low-optimization on the regime's measures. They meet reproductive selection, normalization pressure, eligibility assessments, care rationing, and labor exclusion, while also receiving genuine treatment and assistive technology. Exiting the metric is nearly impossible; the communal care that would exit it is costly to reach.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, disabled_and_chronically_ill_people, payer,
    powerless, biographical, constrained, national).

% The dying are the limit the regime cannot optimize away. Care is allocated by productivity and prognosis metrics, longevity markets promise escape to those who can pay, and those who cannot are managed in under-resourced institutions. There is no exit from dependency or from death.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, aging_and_dying_people, payer,
    powerless, immediate, trapped, national).

% Warehouse, logistics, care, and platform workers whose effort is measured, ranked, and disciplined by optimization metrics, and whose jobs are the standing reserve for automation. They absorb the efficiency adjustments and the surveillance, but they can organize collectively, which is why their seat is constrained rather than trapped.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, algorithmic_managed_workforce, payer,
    moderate, biographical, constrained, national).

% Communities that practice the claim that transcendence is received in vulnerability: they accompany disabled, dying, and poor people instead of optimizing them, and they hold that a society is measured by its treatment of the least. They are outside the standard-setting and reimbursement bodies; their claim is voiced in public but not adjudicated in the technical venues.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, incarnational_solidarity_communities, excluded,
    organized, generational, constrained, global).

% The magisterial teaching office that articulates the incarnational anthropology in public documents and critiques the technocratic paradigm. It neither collects from nor pays into the arrangement; it reads it, names its assumptions, and addresses both poles of the pathway question.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__technocratic_vs_incarnational_reading, catholic_social_teaching_authority, observer,
    institutional, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(human_transcendence_pathway__technocratic_vs_incarnational_reading, enhancement_technology_firms).
narrative_ontology:fixing_cost_class(human_transcendence_pathway__technocratic_vs_incarnational_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces and distributes genuine therapeutic goods - disease treatment, assistive devices, rehabilitation, pain relief, communication technology - and standardizes outcome measurement so interventions can be compared, regulated, and delivered at scale.
% TRANSFER_FUNCTION: Moves money, labor, attention, and life-chances: patients' bodies and savings, workers' effort, and public research and reimbursement flow toward the firms and households that own optimization capacity, while social standing is allocated by measured optimized capacity.
% ABSENT_VOICES: People whose lives register as low-optimization are objects of the arrangement rather than participants in setting its endpoints: severely disabled people, dying people, and poor households are underrepresented on standards bodies, ethics boards, and pricing decisions. Incarnational communities that would contest the premise of optimization are likewise outside the technical venues.
% DISAPPEARANCE_RATIONALE: Care delivery, capital allocation, labor management, and disability services are organized around optimization metrics; if the regime vanished overnight, therapeutic capacity would have to be re-instituted on other grounds, markets would reprice, and the people currently scored as inefficient would gain access while the enhancement-capable would lose purchased advantage. Suffering itself would persist - which is why the incarnational reading predicts a world rearranged around accompaniment rather than a world unchanged.
% FOUNDING_PROBLEM: Human suffering, disease, disability, and mortality: the technocratic pathway was built to reduce pain and extend functioning, while the incarnational reading says the same drive was built to console and accompany. Both poles agree on the problem and disagree on what solving it means.
% FOUNDING_PROBLEM_CORROBORATION: The persistence of disease burden is attested from outside the benefiting parties by clinical epidemiology and patient organizations; the expansion from therapy to enhancement is documented by independent bioethics and disability-studies scholarship and by Catholic social teaching on the technocratic paradigm. No source outside the enhancement firms and the households that buy their products attests an enhancement mandate as the solution to the founding problem.
narrative_ontology:disappearance_verdict(human_transcendence_pathway__technocratic_vs_incarnational_reading, world_rearranges).
narrative_ontology:founding_problem_status(human_transcendence_pathway__technocratic_vs_incarnational_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(human_transcendence_pathway__technocratic_vs_incarnational_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(human_transcendence_pathway__technocratic_vs_incarnational_reading, 'none', 1).
narrative_ontology:epsilon_provenance(human_transcendence_pathway__technocratic_vs_incarnational_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(human_transcendence_pathway__technocratic_vs_incarnational_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(human_transcendence_pathway__technocratic_vs_incarnational_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(human_transcendence_pathway__technocratic_vs_incarnational_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.72) is high because the regime's transfer is not mainly the price of the therapeutic goods it produces: it includes positional advantage purchased by the already advantaged, rents on longevity and enhancement, and the allocation of life-chances by capacity scores. Suppression (0.68) is high because the arrangement is held by enforced gatekeeping - reimbursement rules, work-capability assessments, reproductive selection, labor exclusion - and not by consent alone. Theater (0.42) is moderate: much care is real, but a growing share of activity is metric maintenance that substitutes measured outcomes for the goods they proxy. Accessibility collapse (0.55) and resistance (0.5) are mid-range: non-optimizing care and community remain possible but increasingly costly, and disability movements, patients, clinicians, and parts of the Church actively resist. Claimed tangled_rope records that a real coordination function and asymmetric extraction run through the same structure; the metrics are authored independently and the engine decides the seat types. Declared coordination type is identity_coordination: the regime's primary coordination is boundary maintenance of the human against evolving capacity criteria, and its conservative floor exists to expose rather than excuse the extraction riding on that boundary work. The temporal series share one grid (eight points, 1950-2025) so no metric's end-state is substituted into an earlier time point; all three tracked metrics rise as the regime expanded from therapy toward enhancement and as administrative metrics penetrated care and work.
 *
 * PERSPECTIVAL GAP:
 *   From the firms' and elite households' seats the same structure is experienced as invention, choice, and progress: they meet the regime as an opportunity set and rarely as a measurement. From the disabled, dying, and managed-workforce seats it is experienced as a grid: one is scored, sorted, and managed, and therapeutic goods arrive attached to the score. The administrative seat is intermediate - it captures fiscal benefit but is disciplined by competitiveness into tightening the metrics it administers. Incarnational communities meet it from outside the technical venues: they would contest the premise rather than the parameters, and they are not seated where parameters are set.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats sit near the beneficiary end: firms hold arbitrage-grade global exit and convert the regime into revenue; wealthy households hold mobile exit and convert it into biological and positional advantage. The payer seats sit toward the target end: dying people are trapped by dependency and mortality itself; disabled people are constrained by eligibility rules, care rationing, and normalized standards; the managed workforce is constrained by labor-market dependence but retains collective agency, so it sits nearer the middle than the dying. The administrative seat is a beneficiary with constrained exit - competitive discipline keeps it from being a full beneficiary, which is the inter-institutional asymmetry the derivation should express. Incarnational communities and the teaching office are not in the beneficiary or victim arrays; their directionality follows from declared power and exit (organized/constrained, institutional/analytical) and their position is counter-voice and observer, not target.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. Read only through its therapeutic function, the regime would be a rope: real coordination, beneficiaries, no victims. Read only through its exclusions, it would be a pure snare: cover story plus coercion. Claiming tangled_rope records that coordination and extraction share one structure, and the omegas keep the classification open where it should be: if optimization adoption tracks capability alone (naturalness omega), extraction shrinks toward the mountain floor; if suppression is substantially internalized, effective directionality for powerless targets rises and the payer seats move toward the snare end; if the coordination and extraction components prove separable, the rope and snare parts should be decomposed into separate stories. The R5 genealogy is contested rather than dead: suffering persists (live), while the framing of limits as defects is disputed - so the mismatch consumer should not flag capture, and a later finding that the founding problem is dead while the arrangement persists would be the correct signal.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading of the human_transcendence_pathway kernel: what would the sibling readings babel_reading and jerusalem_reading change structurally, and where is the disagreement located?',
    'Compare the sibling stories'' structural data once available: victim sets, beneficiary sets, extractiveness sources, and per-seat exit options.',
    'A babel reading would locate extraction in unified system authority with victims among those absorbed by uniformity; a jerusalem reading would locate benefit in participatory communion with victims among those excluded from it; this reading locates extraction in optimization markets and administration with victims among those deemed obsolete. If the sibling victim sets differ, the kernel is a constraint family with per-reading extractiveness, not one averaged constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure for kernel human_transcendence_pathway: this reading technocratic_vs_incarnational_reading against siblings babel_reading and jerusalem_reading; disagreement located at victim set and extractiveness source.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression the arrangement exercises structural (eligibility rules, care rationing, labor exclusion) or internalized (people come to experience their own limits as defects to be ashamed of)?',
    'Post-exit trajectory: observe whether shame and self-optimization pressure persist after a person gains access to non-optimizing care and community.',
    'If substantially internalized, effective suppression is higher than the structural measure suggests, because the target carries the enforcement inside themselves; if purely structural, removing eligibility rules and exclusion would relieve most of it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in the optimization regime.').

omega_variable(
    optimization_imperative_naturalness,
    'Is the drive to eliminate human limits a mountain of technological and biological fact (once capacities are possible their adoption is inevitable) or a constructed arrangement sustained by markets, competitive states, and professional incentives?',
    'Cross-society comparison of adoption under different incentive structures - public versus private medicine, different disability supports, different labor protections: if adoption tracks capability alone it is natural; if it tracks market and competitive structure it is constructed.',
    'If natural, the extraction measured here is mostly the price of coordination and the constraint sits closer to a mountain; if constructed, the extraction is discretionary and the beneficiaries are identifiable.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(optimization_imperative_naturalness, conceptual, 'Whether the optimization imperative is a fixed feature of human technology or a constructed arrangement.').

omega_variable(
    epsilon_referent_of_contrast_reading,
    'Because this reading pairs the technocratic and incarnational pathways, should extractiveness be assessed on the standing technocratic arrangement or on the incarnational community''s own practice?',
    'Apply the kernel-reading referent rule: extractiveness is assessed on the standing arrangement under contest by the reading''s own lights; test the alternative by asking whether switching the referent changes the value (if it does, they are two constraints, not one).',
    'If the referent were the incarnational community''s practice, extractiveness would be far lower and would misdescribe the arrangement the story is about; holding the referent fixed keeps this story comparable to its siblings.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(epsilon_referent_of_contrast_reading, conceptual, 'Referent choice for extractiveness in a contrast-named reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(human_transcendence_pathway__technocratic_vs_incarnational_reading, 1950, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(huma_tr_t1950, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 1950, 0.18).
narrative_ontology:measurement(huma_tr_t1965, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 1965, 0.2).
narrative_ontology:measurement(huma_tr_t1980, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 1980, 0.24).
narrative_ontology:measurement(huma_tr_t1995, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 1995, 0.29).
narrative_ontology:measurement(huma_tr_t2005, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 2005, 0.32).
narrative_ontology:measurement(huma_tr_t2015, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 2015, 0.36).
narrative_ontology:measurement(huma_tr_t2020, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 2020, 0.39).
narrative_ontology:measurement(huma_tr_t2025, human_transcendence_pathway__technocratic_vs_incarnational_reading, theater_ratio, 2025, 0.42).

% Extraction over time
narrative_ontology:measurement(huma_be_t1950, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 1950, 0.44).
narrative_ontology:measurement(huma_be_t1965, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 1965, 0.49).
narrative_ontology:measurement(huma_be_t1980, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 1980, 0.54).
narrative_ontology:measurement(huma_be_t1995, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 1995, 0.6).
narrative_ontology:measurement(huma_be_t2005, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 2005, 0.64).
narrative_ontology:measurement(huma_be_t2015, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 2015, 0.68).
narrative_ontology:measurement(huma_be_t2020, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 2020, 0.7).
narrative_ontology:measurement(huma_be_t2025, human_transcendence_pathway__technocratic_vs_incarnational_reading, base_extractiveness, 2025, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(huma_su_t1950, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 1950, 0.34).
narrative_ontology:measurement(huma_su_t1965, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 1965, 0.39).
narrative_ontology:measurement(huma_su_t1980, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 1980, 0.44).
narrative_ontology:measurement(huma_su_t1995, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 1995, 0.51).
narrative_ontology:measurement(huma_su_t2005, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 2005, 0.56).
narrative_ontology:measurement(huma_su_t2015, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 2015, 0.61).
narrative_ontology:measurement(huma_su_t2020, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 2020, 0.65).
narrative_ontology:measurement(huma_su_t2025, human_transcendence_pathway__technocratic_vs_incarnational_reading, suppression_requirement, 2025, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(human_transcendence_pathway__technocratic_vs_incarnational_reading, identity_coordination).
narrative_ontology:affects_constraint(human_transcendence_pathway__technocratic_vs_incarnational_reading, human_transcendence_pathway__babel_reading).
narrative_ontology:affects_constraint(human_transcendence_pathway__technocratic_vs_incarnational_reading, human_transcendence_pathway__jerusalem_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the human_transcendence_pathway kernel decomposes into three readings (babel, jerusalem, technocratic_vs_incarnational). Each carries its own extractiveness and victim set; they are linked rather than averaged, per the invariance rule.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
