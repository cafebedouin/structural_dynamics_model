% ============================================================================
% CONSTRAINT STORY: manifesto_revolutionary_method__vanguard_rupture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_manifesto_revolutionary_method__vanguard_rupture_reading, []).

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
 *   constraint_id: manifesto_revolutionary_method__vanguard_rupture_reading
 *   human_readable: Vanguard-Party State Seizure and Proletarian Dictatorship
 *   domain: political_philosophy/revolutionary_theory
 *
 * SUMMARY:
 *   This story is one reading of the kernel manifesto_revolutionary_method:
 *   the vanguard_rupture_reading, which holds that revolutionary
 *   transformation requires an organized party to seize state power and to
 *   exercise a proletarian dictatorship as a transitional form under party
 *   guidance. The constraint is the standing arrangement this reading
 *   justifies, not the reading's ideal. Its structure is a party-state that
 *   concentrates command, credits workers with ruling status, and suppresses
 *   alternative pathways (council power, pluralist politics, independent
 *   unions) as counterrevolutionary risk. Sibling readings
 *   (council_communist_reading, democratic_gradualism_reading) are other
 *   constraints, not part of this one; the contest is recorded in omegas and
 *   cs_structure. The affair of state is read on a relative 0-70 interval
 *   representing the arc from 1917 to the late Soviet period.
 *
 * KEY AGENTS:
 *   - central_committee_apparatus: agenda setter (institutional power) - directs the party-state, collects command authority
 *   - party_rank_and_file: beneficiary (organized power, constrained exit) - cadres who gain standing through loyalty
 *   - state_planning_apparatus: beneficiary (organized power) - administers the planned economy
 *   - industrial_workers: mixed beneficiary and payer (moderate power) - formal ruling class, real labor discipline
 *   - political_pluralists: payer (powerless) - parties, press, and factions suppressed
 *   - autonomous_worker_councils: payer (organized power, identity-locked exit) - councils claiming the same class power
 *   - independent_trade_unions: payer - genuine unions subordinated or crushed
 *   - peasant_smallholders: payer (powerless, trapped) - requisitioned and collectivized
 *   - rival_socialist_parties: excluded - compete for the same constituency, barred from power
 *   - historians_and_political_theorists: analytical observer - evaluates the record from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(manifesto_revolutionary_method__vanguard_rupture_reading, 0.72).
domain_priors:suppression_score(manifesto_revolutionary_method__vanguard_rupture_reading, 0.8).
domain_priors:theater_ratio(manifesto_revolutionary_method__vanguard_rupture_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(manifesto_revolutionary_method__vanguard_rupture_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__vanguard_rupture_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__vanguard_rupture_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(manifesto_revolutionary_method__vanguard_rupture_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__vanguard_rupture_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(manifesto_revolutionary_method__vanguard_rupture_reading, tangled_rope).
narrative_ontology:human_readable(manifesto_revolutionary_method__vanguard_rupture_reading, "Vanguard-Party State Seizure and Proletarian Dictatorship").
narrative_ontology:topic_domain(manifesto_revolutionary_method__vanguard_rupture_reading, "political_philosophy/revolutionary_theory").

domain_priors:requires_active_enforcement(manifesto_revolutionary_method__vanguard_rupture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(manifesto_revolutionary_method__vanguard_rupture_reading, '2bdf614d-dd17-40f5-9f82-873aba8854cf').
narrative_ontology:cs_kernel_codification('2bdf614d-dd17-40f5-9f82-873aba8854cf', fixed_text).
narrative_ontology:cs_authority_grounding('2bdf614d-dd17-40f5-9f82-873aba8854cf', practice).
narrative_ontology:cs_interpretation_layer_present('2bdf614d-dd17-40f5-9f82-873aba8854cf').
narrative_ontology:cs_reading_relation('2bdf614d-dd17-40f5-9f82-873aba8854cf', manifesto_revolutionary_method__democratic_gradualism_reading, forecloses).
narrative_ontology:cs_reading_relation('2bdf614d-dd17-40f5-9f82-873aba8854cf', manifesto_revolutionary_method__council_communist_reading, forecloses).
narrative_ontology:cs_axiom('2bdf614d-dd17-40f5-9f82-873aba8854cf', foundational, party_leadership_indispensable).
narrative_ontology:cs_axiom_status(party_leadership_indispensable, holdable).
narrative_ontology:cs_axiom_grounding('2bdf614d-dd17-40f5-9f82-873aba8854cf', party_leadership_indispensable, deontological).
narrative_ontology:cs_axiom('2bdf614d-dd17-40f5-9f82-873aba8854cf', foundational, proletarian_dictatorship_transitional).
narrative_ontology:cs_axiom_status(proletarian_dictatorship_transitional, holdable).
narrative_ontology:cs_axiom_grounding('2bdf614d-dd17-40f5-9f82-873aba8854cf', proletarian_dictatorship_transitional, empirically_contingent).
narrative_ontology:cs_reference_frame('2bdf614d-dd17-40f5-9f82-873aba8854cf', classical_marxist_revolutionary_state).
narrative_ontology:cs_drift_state('2bdf614d-dd17-40f5-9f82-873aba8854cf', post_soviet_record, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2bdf614d-dd17-40f5-9f82-873aba8854cf', '').
narrative_ontology:cs_kernel_id(manifesto_revolutionary_method__vanguard_rupture_reading, manifesto_revolutionary_method).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__vanguard_rupture_reading, central_committee_apparatus).
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__vanguard_rupture_reading, party_rank_and_file).
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__vanguard_rupture_reading, state_planning_apparatus).
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__vanguard_rupture_reading, industrial_workers).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__vanguard_rupture_reading, political_pluralists).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__vanguard_rupture_reading, autonomous_worker_councils).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__vanguard_rupture_reading, independent_trade_unions).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__vanguard_rupture_reading, peasant_smallholders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__vanguard_rupture_reading, industrial_workers).
narrative_ontology:constraint_vindicates(manifesto_revolutionary_method__vanguard_rupture_reading, proletarian_dictatorship_doctrine).
narrative_ontology:constraint_vindicates(manifesto_revolutionary_method__vanguard_rupture_reading, vanguard_leadership_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Directs the party-state: sets policy, controls appointments, commands the security organs, and adjudicates ideological disputes. It administers the transitional dictatorship it claims to lead, and its own survival is fused with the survival of the state form. Its exit is easy in the sense that it can reshape the rules it operates under; it is locked in the sense that abandoning the party's leading role would dissolve its reason for being.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, central_committee_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).

% Discipline, cadreship, and ideological training buy a career, scarce goods access, and standing. The rank and file carries out directives they rarely set, and dissent carries career-ending or worse penalties. Their benefit is real but contingent on loyalty and subordination.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, party_rank_and_file, beneficiary,
    organized, biographical, constrained, national).

% Administers production targets, allocation, and distribution across the planned economy. The planning bureaucracy is the dictatorship's material arm and one of its main institutional beneficiaries: it collects authority over resources that were previously privately allocated, and its function depends on the state form persisting.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, state_planning_apparatus, beneficiary,
    organized, generational, constrained, national).

% Gain security of employment, the ideological prestige of being the ruling class, and the formal ownership of the means of production. They also bear labor discipline, compulsory mobilization, and rationing, and they have no legal channel to replace the rulers who govern in their name. Their unions, where they exist, are transmission belts rather than bargaining agents.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, industrial_workers, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(manifesto_revolutionary_method__vanguard_rupture_reading, industrial_workers, payer).

% Independent parties, a free press, and rival factions are outlawed or absorbed. They lose assembly, publication, and electoral voice, and many face arrest, exile, or imprisonment. Some joined the revolution itself; their exclusion is justified as preventing counterrevolution.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, political_pluralists, payer,
    powerless, biographical, constrained, national).

% Soviets, factory committees, and council movements claim to be the actual organ of working-class power, and the party claims to represent the same class. Council autonomy is therefore framed as betrayal or petty-bourgeois disorder rather than as legitimate opposition. They bear repression while being unable to abandon the revolution they helped make; Kronstadt's suppression in 1921 is the paradigm case.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, autonomous_worker_councils, payer,
    organized, immediate, identity_locked, local).

% Genuine unions are subordinated to the party-state or crushed, and their leaders are persecuted. They lose the ability to strike, bargain, or represent workers against the state that governs in the workers' name.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, independent_trade_unions, payer,
    organized, biographical, constrained, national).

% Grain requisitioning, and later collectivization, extract from the largest population group in the country. Smallholders are the base of a revolution they were invited into, but they are also the class the transitional state distrusts as propertied. They face expropriation, deportation, and famine, and they have little organized voice.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, peasant_smallholders, payer,
    powerless, biographical, trapped, regional).

% Mensheviks, Left SRs, anarchists, and others compete for the same working-class constituency under a different theory of the revolution. They are barred from power and often from legality; they would contest the claim that the vanguard alone can lead.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, rival_socialist_parties, excluded,
    organized, biographical, trapped, national).

% Reconstruct and evaluate the record from outside: whether the dictatorship functioned as a transitional state or consolidated into a durable party-state, and to what degree the stated goal (class emancipation) and the operated mechanism (party command) aligned.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__vanguard_rupture_reading, historians_and_political_theorists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(manifesto_revolutionary_method__vanguard_rupture_reading, central_committee_apparatus).
narrative_ontology:fixing_cost_class(manifesto_revolutionary_method__vanguard_rupture_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Concentrates strategic decision and enforcement capacity in a single disciplined body able to survive civil war, foreign intervention, and administrative collapse, and to direct economic transformation in a country where no other actor held comparable organized capacity.
% TRANSFER_FUNCTION: Moves command authority over production, distribution, and political life from private owners, the old state, and rival organizations to the party-state, while extracting labor, grain, and compliance from workers and peasants.
% ABSENT_VOICES: Autonomous worker councils, rival socialist parties, independent unions, and peasant representatives, all excluded from the governing conversation; they would argue that class power is located in self-governing organs, not in a party that rules in the class's name.
% DISAPPEARANCE_RATIONALE: The party-state, the planned economy, cadre careers, and the industrial working class's entire institutional environment were built around this constraint. Its removal would require reorganizing the state, the economy, and property itself, as the 1989-91 collapse demonstrated.
% FOUNDING_PROBLEM: How a revolutionary movement seizes and holds state power against internal and external enemies while transforming an economy, in a society where the working class is a minority and the state apparatus is hostile.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting parties, Kautsky's polemics, Luxemburg's critique of Bolshevik suppression, the Menshevik and Left SR records, the Kronstadt rebels' declarations, and later historian accounts all attest that the seizure problem was solved while the emancipation problem was displaced. The party itself attests the founding problem remains live, citing encirclement and the continued need for leading role; no independent source corroborates the ongoing transition claim.
narrative_ontology:disappearance_verdict(manifesto_revolutionary_method__vanguard_rupture_reading, world_rearranges).
narrative_ontology:founding_problem_status(manifesto_revolutionary_method__vanguard_rupture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(manifesto_revolutionary_method__vanguard_rupture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(manifesto_revolutionary_method__vanguard_rupture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(manifesto_revolutionary_method__vanguard_rupture_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(manifesto_revolutionary_method__vanguard_rupture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(manifesto_revolutionary_method__vanguard_rupture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(manifesto_revolutionary_method__vanguard_rupture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.72) and suppression (0.80) are high because the arrangement's persistence depends on outlawing alternative pathways and on coercive organs, while also extracting labor and grain for the planned economy. The coordination function is real: the party-state did concentrate capacity and direct industrialization where other actors could not. Accessibility collapse (0.45) is intermediate: in 1917 council democracy and pluralist socialism were live alternatives, and they narrowed only through active suppression. Resistance (0.55) reflects repeated open opposition (Kronstadt 1921, the Workers' Opposition, the Left Opposition, 1956, 1968). Theater ratio (0.30) rises in the later period as congresses and ideological ceremony increasingly substituted for actual deliberation. The claimed type is tangled_rope: genuine coordination and asymmetric extraction in the same structure, requiring active enforcement. Measuring on the shared grid: suppression peaks during the purge era (T=28-42), falls after de-Stalinization (T=56), and then recovers as normalized controls replace mass terror.
 *
 * PERSPECTIVAL GAP:
 *   From the central committee's seat the arrangement is the necessary form of the class struggle, and its own authority is the precondition of the transition. From the worker-council seat it is a rival claiming the same class power; from the pluralist and peasant seats it is simple coercion dressed in the language of emancipation; from the industrial worker's seat it is a mixed gift and burden. The engine computes these seat divergences from power and exit, not from the declared type.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (cadres, planning apparatus, and partly industrial workers) sit toward the beneficiary end, since they collect authority or material security. Payers (pluralists, councils, unions, peasants) sit toward the target end, since they bear suppression and extraction with little exit. The central committee is declared a beneficiary but is overridden upward: it administers the state and is also captured by its own preservation, so it is not a clean beneficiary. The planning apparatus and councils share the 'organized' power atom with opposite positions, which the second override separates.
 *
 * MANDATROPHY ANALYSIS:
 *   This reading presents the dictatorship as transitional, but the party-state persisted for decades while the withering promise was postponed. That is the signature of mandate outliving function, and an omega records the transitional-vs-permanent question. Whether the structure should ultimately be classified as a rope with extraction or as a snare depends on how much of the coordination function was real versus cover; the story records both a genuine coordination function (civil war survival, industrialization) and substantial extraction, so it is claimed tangled_rope rather than snare, and the theater ratio records the later performative share. The R5 mismatch check matters here: founding_problem_status is contested rather than dead, and disappearance_verdict is world_rearranges.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    party_substitutes_for_class,
    'In the dictatorship of the proletariat as practiced, is the ruling subject the working class or the party that rules in its name?',
    'Compare decision authority in factory committees, soviets, and party bodies over time; the point where party organs override elected worker organs settles it empirically.',
    'If the party is the effective subject, the beneficiary set shifts from ''workers as a class'' to the cadre apparatus, which raises effective extraction for the workers and supports a snare-leaning account of the later period.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(party_substitutes_for_class, empirical, 'Whether the proletarian dictatorship is class rule or party rule over the class.').

omega_variable(
    transitional_or_permanent_state,
    'Is the dictatorship transitional (with a sunset in the withering of the state) or has it consolidated into a durable party-state?',
    'Track institutional persistence across the interval: continuation of the coercive apparatus and party monopoly after the declared external threats ended.',
    'If permanent, the scaffold claim fails and the structure reads as a consolidated constraint with a dead mandate, affecting the piton/tangled-rope boundary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transitional_or_permanent_state, empirical, 'Whether the transitional state form actually transitions or entrenches.').

omega_variable(
    suppression_goal_or_organizational_interest,
    'Is the suppression of pluralists, councils, and unions necessary for the revolutionary goal, or does it primarily serve the party''s organizational interest in monopoly?',
    'Examine whether suppressed alternatives were military threats or merely rival claimants to the same class base (Kronstadt 1921, the Workers'' Opposition, 1968), and whether suppression declined when the external threat declined.',
    'If organizational-interest driven, the coordination story is largely cover and the constraint moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_goal_or_organizational_interest, empirical, 'Whether coercive suppression is instrumental or self-serving.').

omega_variable(
    kernel_reading_contest,
    'How does the vanguard_rupture_reading relate to its sibling readings of kernel manifesto_revolutionary_method, and where is the disagreement located?',
    'Kernel-aware analysis: the readings differ on the subject of power and the state form; their structural signatures are compared rather than resolved by argument.',
    'Where the readings disagree (party vs. councils vs. electorate as subject; dictatorship vs. council federation vs. parliamentary form), the classification of each reading changes while the kernel stays the same.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'The kernel contest: vanguard reading vs. council communist vs. democratic gradualist readings.').

omega_variable(
    kernel_referent_text_or_practice,
    'Is the kernel the Manifesto text or the party-form practice layered above it?',
    'Compare what the text commits to (transitional state, withering) with what the party practice became (durable state, leading role doctrine).',
    'If the kernel is the text, the party''s leading-role doctrine is a post-hoc authority claim over it; if the kernel is the practice, the text is its charter. This changes whether the authority grounding reads as lineage or practice.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_referent_text_or_practice, conceptual, 'Framing under-determination: text kernel versus practice kernel.').

omega_variable(
    founding_problem_solved,
    'Was the founding problem (seizure and economic transformation) solved by the party-state, leaving only the emancipation promise unmet?',
    'Assess whether industrialization, defense, and state capacity were achieved by means unavailable to other actors (councils, pluralist socialists).',
    'If solved but the arrangement persisted, status is dead and the arrangement is a zombie of its mandate; the reading''s own defenders dispute this.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_problem_solved, empirical, 'Whether the founding problem is live, dead, or contested.').

omega_variable(
    level_resolved_coercion_uncertainty,
    'How does coercion differ by level (individual, organizational, class, structural), since the scalar series cannot distinguish them?',
    'A leveled coercion grid would resolve it; absent one, the scalar series leaves the level-resolved picture open.',
    'If organizational suppression was much higher than individual suppression, the workers'' class-level experience diverges from cadre-level experience and seat classifications would sharpen.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(level_resolved_coercion_uncertainty, empirical, 'Level-resolved coercion picture is not authored in this story.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(manifesto_revolutionary_method__vanguard_rupture_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mani_tr_t0, manifesto_revolutionary_method__vanguard_rupture_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(mani_tr_t14, manifesto_revolutionary_method__vanguard_rupture_reading, theater_ratio, 14, 0.12).
narrative_ontology:measurement(mani_tr_t28, manifesto_revolutionary_method__vanguard_rupture_reading, theater_ratio, 28, 0.2).
narrative_ontology:measurement(mani_tr_t42, manifesto_revolutionary_method__vanguard_rupture_reading, theater_ratio, 42, 0.28).
narrative_ontology:measurement(mani_tr_t56, manifesto_revolutionary_method__vanguard_rupture_reading, theater_ratio, 56, 0.26).
narrative_ontology:measurement(mani_tr_t70, manifesto_revolutionary_method__vanguard_rupture_reading, theater_ratio, 70, 0.3).

% Extraction over time
narrative_ontology:measurement(mani_be_t0, manifesto_revolutionary_method__vanguard_rupture_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(mani_be_t14, manifesto_revolutionary_method__vanguard_rupture_reading, base_extractiveness, 14, 0.4).
narrative_ontology:measurement(mani_be_t28, manifesto_revolutionary_method__vanguard_rupture_reading, base_extractiveness, 28, 0.6).
narrative_ontology:measurement(mani_be_t42, manifesto_revolutionary_method__vanguard_rupture_reading, base_extractiveness, 42, 0.68).
narrative_ontology:measurement(mani_be_t56, manifesto_revolutionary_method__vanguard_rupture_reading, base_extractiveness, 56, 0.7).
narrative_ontology:measurement(mani_be_t70, manifesto_revolutionary_method__vanguard_rupture_reading, base_extractiveness, 70, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(mani_su_t0, manifesto_revolutionary_method__vanguard_rupture_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(mani_su_t14, manifesto_revolutionary_method__vanguard_rupture_reading, suppression_requirement, 14, 0.6).
narrative_ontology:measurement(mani_su_t28, manifesto_revolutionary_method__vanguard_rupture_reading, suppression_requirement, 28, 0.85).
narrative_ontology:measurement(mani_su_t42, manifesto_revolutionary_method__vanguard_rupture_reading, suppression_requirement, 42, 0.9).
narrative_ontology:measurement(mani_su_t56, manifesto_revolutionary_method__vanguard_rupture_reading, suppression_requirement, 56, 0.75).
narrative_ontology:measurement(mani_su_t70, manifesto_revolutionary_method__vanguard_rupture_reading, suppression_requirement, 70, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(manifesto_revolutionary_method__vanguard_rupture_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(manifesto_revolutionary_method__vanguard_rupture_reading, manifesto_revolutionary_method__democratic_gradualism_reading).
narrative_ontology:affects_constraint(manifesto_revolutionary_method__vanguard_rupture_reading, manifesto_revolutionary_method__council_communist_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of kernel manifesto_revolutionary_method: the three readings share the kernel but differ structurally on the subject of power and the state form. This vanguard reading influences its siblings by occupying the state-power space they contest: its institutional record shapes the legitimacy conditions under which the council and gradualist readings are evaluated.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(manifesto_revolutionary_method__vanguard_rupture_reading, institutional, 0.35).
constraint_indexing:directionality_override(manifesto_revolutionary_method__vanguard_rupture_reading, organized, 0.4).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
