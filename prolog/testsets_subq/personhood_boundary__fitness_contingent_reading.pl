% ============================================================================
% CONSTRAINT STORY: personhood_boundary__fitness_contingent_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_personhood_boundary__fitness_contingent_reading, []).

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
 *   constraint_id: personhood_boundary__fitness_contingent_reading
 *   human_readable: Fitness-Adjudicated Moral Community Boundary
 *   domain: moral philosophy/historical ethics/commitment systems
 *
 * SUMMARY:
 *   This constraint is the fitness-contingent reading of the
 *   personhood_boundary kernel: an entity's moral standing depends on passing
 *   a demonstrated-fitness test administered by the community's authority,
 *   and entities that have not passed are outside the moral community. The
 *   reading has been instantiated in infant exposure (Spartan elders, Roman
 *   patria potestas), in capacity-based legal personhood (Locke's person as
 *   rational agent), in eugenic fitness certification, and it survives as a
 *   minority position in contemporary bioethics about severely impaired
 *   newborns and in disability-selective reproductive and neonatal practice.
 *   Per DP-001 this story authors ONLY this reading; the sibling readings are
 *   other constraints, linked by network edges, and their contest is not
 *   described inside these fields. The structural delta is the one the kernel
 *   context names: infants enter the protected set only after passing, and
 *   the state holds authority to exclude pre-test entities. Note the
 *   deliberate divergence between the reading's self-account and the
 *   framework's cost accounting: the reading places pre-test entities outside
 *   the victim set, while the structural record shows they bear the
 *   arrangement's heaviest costs; both are authored, and neither is tuned to
 *   the other.
 *
 * KEY AGENTS:
 *   - state_personhood_authority: boundary setter and enforcer (institutional/constrained) - holds authority to exclude pre-test entities
 *   - fitness_assessment_examiners: test administrators (powerful/constrained) - interpret the criterion and collect authority
 *   - pre_test_entities: primary targets (powerless/trapped) - standing suspended, bear the arrangement's costs
 *   - post_failure_entities: excluded targets (powerless/trapped) - outside moral protection
 *   - passing_family_units: conditional beneficiaries (moderate/constrained)
 *   - failing_family_units: coerced cost-bearers (powerless/constrained)
 *   - already_standing_community: boundary beneficiaries (organized/constrained)
 *   - disability_advocates and competing_moral_traditions: excluded voices (organized/constrained)
 *   - comparative_ethics_observer: analytical seat (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(personhood_boundary__fitness_contingent_reading, 0.62).
domain_priors:suppression_score(personhood_boundary__fitness_contingent_reading, 0.5).
domain_priors:theater_ratio(personhood_boundary__fitness_contingent_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(personhood_boundary__fitness_contingent_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(personhood_boundary__fitness_contingent_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(personhood_boundary__fitness_contingent_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(personhood_boundary__fitness_contingent_reading, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(personhood_boundary__fitness_contingent_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(personhood_boundary__fitness_contingent_reading, tangled_rope).
narrative_ontology:human_readable(personhood_boundary__fitness_contingent_reading, "Fitness-Adjudicated Moral Community Boundary").
narrative_ontology:topic_domain(personhood_boundary__fitness_contingent_reading, "moral philosophy/historical ethics/commitment systems").

domain_priors:requires_active_enforcement(personhood_boundary__fitness_contingent_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(personhood_boundary__fitness_contingent_reading, '81b997f7-cc54-4b02-9024-681825efcd3f').
narrative_ontology:cs_kernel_codification('81b997f7-cc54-4b02-9024-681825efcd3f', distributed).
narrative_ontology:cs_authority_grounding('81b997f7-cc54-4b02-9024-681825efcd3f', practice).
narrative_ontology:cs_interpretation_layer_present('81b997f7-cc54-4b02-9024-681825efcd3f').
narrative_ontology:cs_reading_relation('81b997f7-cc54-4b02-9024-681825efcd3f', personhood_boundary__birth_threshold_reading, forecloses).
narrative_ontology:cs_reading_relation('81b997f7-cc54-4b02-9024-681825efcd3f', personhood_boundary__potential_based_reading, coexists_with).
narrative_ontology:cs_axiom('81b997f7-cc54-4b02-9024-681825efcd3f', foundational, actual_demonstrated_capacity_grounds_standing).
narrative_ontology:cs_axiom_status(actual_demonstrated_capacity_grounds_standing, holdable).
narrative_ontology:cs_axiom_grounding('81b997f7-cc54-4b02-9024-681825efcd3f', actual_demonstrated_capacity_grounds_standing, deontological).
narrative_ontology:cs_axiom('81b997f7-cc54-4b02-9024-681825efcd3f', foundational, community_authority_to_adjudicate_fitness).
narrative_ontology:cs_axiom_status(community_authority_to_adjudicate_fitness, holdable).
narrative_ontology:cs_axiom_grounding('81b997f7-cc54-4b02-9024-681825efcd3f', community_authority_to_adjudicate_fitness, conventional).
narrative_ontology:cs_axiom('81b997f7-cc54-4b02-9024-681825efcd3f', secondary, physical_constitution_as_fitness_criterion).
narrative_ontology:cs_axiom_status(physical_constitution_as_fitness_criterion, overridden).
narrative_ontology:cs_axiom_grounding('81b997f7-cc54-4b02-9024-681825efcd3f', physical_constitution_as_fitness_criterion, empirically_contingent).
narrative_ontology:cs_reference_frame('81b997f7-cc54-4b02-9024-681825efcd3f', capacity_tracking_moral_community).
narrative_ontology:cs_drift_state('81b997f7-cc54-4b02-9024-681825efcd3f', contemporary_human_rights_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('81b997f7-cc54-4b02-9024-681825efcd3f', '').
narrative_ontology:cs_kernel_id(personhood_boundary__fitness_contingent_reading, personhood_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(personhood_boundary__fitness_contingent_reading, already_standing_community).
narrative_ontology:constraint_beneficiary(personhood_boundary__fitness_contingent_reading, passing_family_units).
narrative_ontology:constraint_victim(personhood_boundary__fitness_contingent_reading, pre_test_entities).
narrative_ontology:constraint_victim(personhood_boundary__fitness_contingent_reading, post_failure_entities).
narrative_ontology:constraint_victim(personhood_boundary__fitness_contingent_reading, failing_family_units).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(personhood_boundary__fitness_contingent_reading, fitness_assessment_examiners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts the fitness criterion and holds the legal authority to place entities that have not passed it outside the moral community's protection. It runs the assessment machinery, licenses the examiners, and absorbs the legitimacy work of defending the boundary. It could revise the criterion, but revision would reconstitute the community's membership and is resisted by those the boundary benefits; its own authority grows with the boundary's stability.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, state_personhood_authority, agenda_setter,
    institutional, generational, constrained, national).

% Elders, physicians, or psychologists who apply the fitness test case by case and thereby decide who is admitted. The criteria are vague enough to require judgment, so their discretion is real; they carry the moral weight of the decisions and are insulated from their consequences. They collect professional authority, income, and status from the boundary they administer, and they are constrained by the institutions that license them.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, fitness_assessment_examiners, agenda_setter,
    powerful, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(personhood_boundary__fitness_contingent_reading, fitness_assessment_examiners, beneficiary).

% Newborns and others whose standing is suspended until they are assessed. They cannot speak, appeal, or leave the test; whether they receive care, protection, or life itself depends on the judgment of others. Those who pass enter the protected class; those who fail remain outside it. They bear the arrangement's costs before they have any standing to object to them.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, pre_test_entities, payer,
    powerless, immediate, trapped, national).

% Entities judged to have failed the test, or expected to fail it. They sit outside the moral community's protection: no claim on care, no standing to be wronged, legally exposed to neglect or death. Their exclusion is the arrangement's product, and they bear its harshest costs without voice or exit.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, post_failure_entities, payer,
    powerless, biographical, trapped, national).

% Households whose children pass. They keep their children and gain standing, and they are spared the stigma or coercion that follows failure. Their benefit is conditional: they owe compliance to the assessment regime and may be conscripted into raising children to meet its standards. They do not set the criterion.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, passing_family_units, beneficiary,
    moderate, biographical, constrained, national).

% Households whose children fail or are expected to fail. They lose children to the arrangement, carry care burdens without communal support, or are pressed into consenting to exclusion. They may be shamed or blamed if they protect the child. Their exits (hiding, migrating, resisting) are costly and often criminalized or stigmatized.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, failing_family_units, payer,
    powerless, biographical, constrained, national).

% Those already inside the moral community. They set the criterion through their institutions, avoid the costs of including non-members, and enjoy the coherence of a bright membership line. Individuals can dissent, but none can unilaterally change the boundary; the community as a whole could, at the cost of reconstituting its identity.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, already_standing_community, beneficiary,
    organized, generational, constrained, national).

% Organizations and scholars who hold that all humans possess standing independent of demonstrated fitness. They contest the boundary from outside the adjudicating seat: they can testify, protest, and litigate, but they do not hold the authority to set the criterion. They argue that the test measures the community's preferences rather than the entity's moral status.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, disability_advocates, excluded,
    organized, generational, constrained, national).

% Religious and secular traditions that hold human standing to be unconditional (imago Dei, Kantian dignity, human-rights universalism). They offer rival accounts of the boundary but are not seated at the fitness tribunal; where the fitness regime held authority, they were historically persecuted or marginalized.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, competing_moral_traditions, excluded,
    organized, civilizational, constrained, global).

% An analytical seat that compares this reading with its sibling readings and with historical practice. It neither collects from nor bears the boundary; it records where the threshold sits, who adjudicates it, and which entities it admits.
narrative_ontology:constraint_stakeholder(personhood_boundary__fitness_contingent_reading, comparative_ethics_observer, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(personhood_boundary__fitness_contingent_reading, already_standing_community).
narrative_ontology:fixing_cost_class(personhood_boundary__fitness_contingent_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines the boundary of the moral community and thereby fixes claim-rights, duties of care, and the allocation of communal resources: it answers who is owed protection and who is not. Every community that owes duties must determine the class of right-holders; this reading resolves that class by demonstrated capacity, assigning adjudication to the community's authority.
% TRANSFER_FUNCTION: Moves standing, care, and survival. Entities that fail the test transfer away their claim on communal resources and protection (in the limit, their lives); the relief of those burdens, the coherence of a bright membership line, and the authority to set the criterion accrue to the already-standing community and conditionally to families whose children pass.
% ABSENT_VOICES: The entities most affected cannot speak: pre-test and failed entities have no standing to contest the test that decides their standing, and dissenters who hold that all humans possess unconditional standing (disability advocates, imago Dei and human-rights traditions) are outside the adjudicating seat. They would argue that the test measures the community's preferences rather than the entity's worth; where they existed historically, they were persecuted or marginalized by the regime the boundary benefited.
% DISAPPEARANCE_RATIONALE: If the fitness criterion and the state's authority to exclude pre-test entities vanished overnight, the assessment tribunals would dissolve, every newborn would hold standing at birth, care obligations and guardianship would extend to all entities, disability-selective clinical and reproductive pathways would lose their legal-moral warrant, and the community's membership line would have to be drawn on another basis (birth, potential, or something else). Families now coerced into the test would keep their children; the community would lose the coherence and the avoided costs it currently enjoys. The reading's adherents would insist the underlying capacity facts persist, but the institutional arrangement is woven into law, medicine, and family structure, so the world would rearrange substantially.
% FOUNDING_PROBLEM: Communities must decide whom they owe care and protection, and how to allocate scarce care under conditions of scarcity, warfare, and limited welfare capacity; a boundary criterion tied to demonstrated capacity was one answer, claimed to align standing with the capacities that make an entity a participant in the moral community (and, historically, with communal survival).
% FOUNDING_PROBLEM_CORROBORATION: No one outside the benefiting parties attests the fitness criterion as solving a live problem. Contemporary human-rights law (UN CRPD), disability advocacy, and mainstream religious and secular ethics attest that care allocation is a distributive problem to be solved by sharing, not by excluding entities from standing. The reading's own adherents in academic bioethics attest that the problem remains live for severely impaired newborns. Independent historical scholarship attests that the original scarcity-and-survival problem that motivated exposure has been dissolved by agriculture, medicine, and welfare institutions. The community that benefits from the boundary attests only itself.
narrative_ontology:disappearance_verdict(personhood_boundary__fitness_contingent_reading, world_rearranges).
narrative_ontology:founding_problem_status(personhood_boundary__fitness_contingent_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(personhood_boundary__fitness_contingent_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(personhood_boundary__fitness_contingent_reading, 'none', 1).
narrative_ontology:epsilon_provenance(personhood_boundary__fitness_contingent_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(personhood_boundary__fitness_contingent_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(personhood_boundary__fitness_contingent_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(personhood_boundary__fitness_contingent_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness at the interval end is 0.62: the arrangement still determines life and care for entities judged unfit (disability-selective reproduction, discretionary neonatal treatment), though the mass eugenic machinery is formally gone. Suppression is 0.5: the excluded cannot resist, clinical discretion shields the ongoing decisions from political contest, and dissent is permitted but not seated at the tribunal. Theater is 0.5: the fitness criterion performs medical-scientific objectivity while its criteria remain community-supplied and contested (see the indeterminacy omega). Accessibility collapse is 0.75: for the governed entities no alternative exists once the test applies, while the community retains alternative boundaries it does not adopt. Resistance is 0.5: families, dissenting traditions, and disability movements resist, but the boundary's authority is not theirs to set. The measurement series share ONE time grid (0,6,...,36), indexing historical phases rather than years: 0 classical exposure, 6 Roman imperial, 12 late-antique and medieval prohibition, 18 early-modern codification, 24 the eugenic era, 30 the post-Nuremberg rights regime, 36 the contemporary bioethics and neonatology setting. The series shows the eugenic maximum (t24: 0.9) and the formal post-1945 decline, followed by a partial rise as the boundary moved into discretionary clinical practice. All temporal values are the author's judgment over a thin historical record, not measured data.
 *
 * PERSPECTIVAL GAP:
 *   The same structure computes differently by seat. From the state authority and the examiners the boundary is a coordination achievement: it defines duties, resolves membership, and spares the community impossible care burdens. From the pre-test and failed entities it is an imposed classification with no appeal, no voice, and life-or-death consequences. Passing families sit between: conditional beneficiaries who owe compliance. The engine derives per-seat types from power, exit, and role data; the authored claim does not adjudicate whose account is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   Pre-test and failed entities are the arrangement's targets: they bear its costs and cannot exit, so their directionality should sit near the full-target end. Failing families are targets by coercion and grief. Passing families and the already-standing community are beneficiaries: standing, resources, and coherence flow to them, so they sit near the beneficiary end. The state authority and the examiners are intermediate: they administer the boundary and collect authority from it, with constrained exits. Disability advocates and competing traditions are excluded rather than coordinated: they bear the boundary's stigma without a seat at the tribunal. No overrides are declared because the beneficiary/victim declarations plus exit data already distinguish these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem has substantially atrophied: the scarcity-and-survival conditions that motivated exposure are dissolved in wealthy societies, and human-rights law has formally repudiated the fitness criterion, yet the boundary persists in reproductive selection, neonatal discretion, and academic bioethics. The R5 mismatch consumer reads only the pairing: if the founding problem is judged dead while the arrangement persists, the capture/zombie flag should fire and be cross-checked against the theater ratio; this story authors contested because the reading's adherents still assert a live problem. The classification as a hybrid rather than pure extraction matters: the boundary-drawing function is real (every moral community draws some line), which is exactly what keeps the fitness criterion from being a bare snare. Fixing cost is prohibitive: the authority to change the criterion is held by those the boundary benefits, and historical shifts in it took centuries of religious and political transformation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the personhood_boundary kernel: where exactly does the disagreement with the sibling readings sit?',
    'Compare the reading''s threshold criterion (demonstrated fitness), adjudicating authority (state/community assessment tribunals), and admitted class against the birth_threshold_reading (boundary fixed at birth; all born humans admitted) and the potential_based_reading (boundary tracks potential rational agency; severely disabled infants may be excluded).',
    'If the difference is only the threshold''s location, the readings are variants of one constraint; if the admitted class and the authority differ, they are distinct constraints linked as a family. This story treats them as distinct: only the fitness reading makes standing contingent on a test result and gives the state authority to exclude pre-test entities.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement: threshold criterion, adjudicating authority, admitted class.').

omega_variable(
    fitness_criterion_indeterminacy,
    'What counts as ''demonstrated fitness'' - physical viability, cognitive capacity, social productivity, or the community''s judgment of worth?',
    'Cross-regime comparison of the criteria actually applied (Spartan elders'' physical judgment, Lockean rational agency, IQ testing, quality-of-life neonatology) and of who held adjudicating authority in each.',
    'If the criterion is not fixed by the reading but supplied by the community that benefits from exclusion, the test measures the boundary-setters'' preferences rather than the entity''s moral status; costs imposed on the excluded are then the arrangement''s real function, not a side effect.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fitness_criterion_indeterminacy, empirical, 'Whether ''fitness'' names a determinate capacity or a community-supplied criterion.').

omega_variable(
    standing_vs_structural_cost,
    'Does excluding an entity from the moral community remove it from the cost measure (the reading''s claim), or does it conceal the costs the entity bears (the framework''s structural view)?',
    'Compare the arrangement''s costs to entities the reading calls non-persons against the costs to entities it calls persons; check whether the excluded bear life, care, and suffering burdens that the arrangement''s accounting omits.',
    'If exclusion only conceals cost-bearing, the pre-test and failed entities must be counted as payers, and the reading''s own victim-set claim is an accounting device, not a structural fact. This story authors them as payers on that basis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(standing_vs_structural_cost, conceptual, 'Whether non-standing is an accounting exclusion or a real removal of cost-bearing.').

omega_variable(
    boundary_authority_capture,
    'Is the fitness criterion set by an independent epistemic standard, or by the community that benefits from excluding burdensome members?',
    'Track who holds adjudicating authority across regimes and whether the criteria shifted with the community''s material interests (scarcity, warfare, welfare capacity) or with independent moral discovery.',
    'If the criterion shifts with the community''s interests, the arrangement is a hybrid whose coordination story is real but whose costs are self-serving; if independent, it is a genuine coordination solution with incidental costs.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(boundary_authority_capture, empirical, 'Whether the boundary''s authority is captured by its beneficiaries.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(personhood_boundary__fitness_contingent_reading, 0, 36).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pers_tr_t0, personhood_boundary__fitness_contingent_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(pers_tr_t6, personhood_boundary__fitness_contingent_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(pers_tr_t12, personhood_boundary__fitness_contingent_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(pers_tr_t18, personhood_boundary__fitness_contingent_reading, theater_ratio, 18, 0.4).
narrative_ontology:measurement(pers_tr_t24, personhood_boundary__fitness_contingent_reading, theater_ratio, 24, 0.55).
narrative_ontology:measurement(pers_tr_t30, personhood_boundary__fitness_contingent_reading, theater_ratio, 30, 0.45).
narrative_ontology:measurement(pers_tr_t36, personhood_boundary__fitness_contingent_reading, theater_ratio, 36, 0.5).

% Extraction over time
narrative_ontology:measurement(pers_be_t0, personhood_boundary__fitness_contingent_reading, base_extractiveness, 0, 0.75).
narrative_ontology:measurement(pers_be_t6, personhood_boundary__fitness_contingent_reading, base_extractiveness, 6, 0.7).
narrative_ontology:measurement(pers_be_t12, personhood_boundary__fitness_contingent_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(pers_be_t18, personhood_boundary__fitness_contingent_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(pers_be_t24, personhood_boundary__fitness_contingent_reading, base_extractiveness, 24, 0.9).
narrative_ontology:measurement(pers_be_t30, personhood_boundary__fitness_contingent_reading, base_extractiveness, 30, 0.45).
narrative_ontology:measurement(pers_be_t36, personhood_boundary__fitness_contingent_reading, base_extractiveness, 36, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(pers_su_t0, personhood_boundary__fitness_contingent_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(pers_su_t6, personhood_boundary__fitness_contingent_reading, suppression_requirement, 6, 0.65).
narrative_ontology:measurement(pers_su_t12, personhood_boundary__fitness_contingent_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(pers_su_t18, personhood_boundary__fitness_contingent_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(pers_su_t24, personhood_boundary__fitness_contingent_reading, suppression_requirement, 24, 0.85).
narrative_ontology:measurement(pers_su_t30, personhood_boundary__fitness_contingent_reading, suppression_requirement, 30, 0.4).
narrative_ontology:measurement(pers_su_t36, personhood_boundary__fitness_contingent_reading, suppression_requirement, 36, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(personhood_boundary__fitness_contingent_reading, identity_coordination).
narrative_ontology:affects_constraint(personhood_boundary__fitness_contingent_reading, personhood_boundary__birth_threshold_reading).
narrative_ontology:affects_constraint(personhood_boundary__fitness_contingent_reading, personhood_boundary__potential_based_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the personhood_boundary kernel: birth_threshold, fitness_contingent, and potential_based readings. Each fixes a different property as the standing criterion and a different adjudicating authority; they are kept as separate constraints because their victim sets and extracted values differ (per DP-001), and they are linked as a family rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
