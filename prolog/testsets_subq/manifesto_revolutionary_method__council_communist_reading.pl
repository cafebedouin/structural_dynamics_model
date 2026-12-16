% ============================================================================
% CONSTRAINT STORY: manifesto_revolutionary_method__council_communist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_manifesto_revolutionary_method__council_communist_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: manifesto_revolutionary_method__council_communist_reading
 *   human_readable: Federated Workers' Councils as Sovereign Organs
 *   domain: political/revolutionary_theory
 *
 * SUMMARY:
 *   The constraint is the council form of working-class sovereignty:
 *   federated workplace assemblies with revocable delegates that administer
 *   production, distribution, and defense in place of the capitalist state
 *   and the vanguard party. Historical instantiations include the Russian
 *   soviets (1905, 1917), the German workers' councils (1918-19), the Turin
 *   factory councils (1920), the Hungarian workers' councils (1956), and
 *   Polish self-governing structures (1980-81). Internal extractiveness is
 *   low by design: there is no rent-collecting layer inside the council
 *   structure, only the coordination overhead of delegation. The asymmetric
 *   extraction falls on the entrenched political strata the form displaces:
 *   state bureaucrats, party officials, and owners. The form is defended by
 *   active enforcement (expropriation, workers' militia, recall) and has been
 *   suppressed repeatedly by party-states and foreign armies. The measurement
 *   series uses year = 1917 + t and tracks the Russian instance's
 *   degeneration and the 1956 revival.
 *
 * KEY AGENTS:
 *   - factory_councils: primary beneficiary (organized/constrained) â hold production authority and elect revocable delegates
 *   - federated_worker_congress: agenda setter (organized/constrained) â coordinates the federation and is the structural capture point
 *   - state_bureaucrats: target (institutional/identity_locked) â lose offices and prerogatives
 *   - vanguard_party_officials: target (organized/identity_locked) â lose their claim to lead
 *   - industrial_capitalists: target (powerful/mobile) â lose ownership but can flee with liquid capital
 *   - unwaged_household_workers: excluded (powerless/trapped) â no seat in a workplace franchise
 *   - rank_and_file_party_members: dual-positioned (moderate/constrained) â workers who benefit and cadres who lose
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(manifesto_revolutionary_method__council_communist_reading, 0.25).
domain_priors:suppression_score(manifesto_revolutionary_method__council_communist_reading, 0.65).
domain_priors:theater_ratio(manifesto_revolutionary_method__council_communist_reading, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(manifesto_revolutionary_method__council_communist_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__council_communist_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__council_communist_reading, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(manifesto_revolutionary_method__council_communist_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__council_communist_reading, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(manifesto_revolutionary_method__council_communist_reading, tangled_rope).
narrative_ontology:human_readable(manifesto_revolutionary_method__council_communist_reading, "Federated Workers' Councils as Sovereign Organs").
narrative_ontology:topic_domain(manifesto_revolutionary_method__council_communist_reading, "political/revolutionary_theory").

domain_priors:requires_active_enforcement(manifesto_revolutionary_method__council_communist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(manifesto_revolutionary_method__council_communist_reading, '103dd419-3e41-47b3-929f-b7380b6a312a').
narrative_ontology:cs_kernel_codification('103dd419-3e41-47b3-929f-b7380b6a312a', fixed_text).
narrative_ontology:cs_authority_grounding('103dd419-3e41-47b3-929f-b7380b6a312a', practice).
narrative_ontology:cs_interpretation_layer_present('103dd419-3e41-47b3-929f-b7380b6a312a').
narrative_ontology:cs_reading_relation('103dd419-3e41-47b3-929f-b7380b6a312a', manifesto_revolutionary_method__vanguard_rupture_reading, forecloses).
narrative_ontology:cs_reading_relation('103dd419-3e41-47b3-929f-b7380b6a312a', manifesto_revolutionary_method__democratic_gradualism_reading, coexists_with).
narrative_ontology:cs_axiom('103dd419-3e41-47b3-929f-b7380b6a312a', foundational, councils_are_sole_organs_of_workers_power).
narrative_ontology:cs_axiom_status(councils_are_sole_organs_of_workers_power, holdable).
narrative_ontology:cs_axiom_grounding('103dd419-3e41-47b3-929f-b7380b6a312a', councils_are_sole_organs_of_workers_power, deontological).
narrative_ontology:cs_axiom('103dd419-3e41-47b3-929f-b7380b6a312a', secondary, delegates_are_recallable_mandates).
narrative_ontology:cs_axiom_status(delegates_are_recallable_mandates, holdable).
narrative_ontology:cs_axiom_grounding('103dd419-3e41-47b3-929f-b7380b6a312a', delegates_are_recallable_mandates, conventional).
narrative_ontology:cs_axiom('103dd419-3e41-47b3-929f-b7380b6a312a', secondary, bolshevik_soviet_power_was_proletarian_power).
narrative_ontology:cs_axiom_status(bolshevik_soviet_power_was_proletarian_power, overridden).
narrative_ontology:cs_axiom_grounding('103dd419-3e41-47b3-929f-b7380b6a312a', bolshevik_soviet_power_was_proletarian_power, empirically_contingent).
narrative_ontology:cs_reference_frame('103dd419-3e41-47b3-929f-b7380b6a312a', federated_council_self_governance).
narrative_ontology:cs_drift_state('103dd419-3e41-47b3-929f-b7380b6a312a', contemporary_post_industrial, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('103dd419-3e41-47b3-929f-b7380b6a312a', '').
narrative_ontology:cs_kernel_id(manifesto_revolutionary_method__council_communist_reading, manifesto_revolutionary_method).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__council_communist_reading, factory_councils).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__council_communist_reading, state_bureaucrats).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__council_communist_reading, vanguard_party_officials).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__council_communist_reading, industrial_capitalists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__council_communist_reading, rank_and_file_party_members).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__council_communist_reading, rank_and_file_party_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Elected assemblies in each workplace that set production goals, hire and recall managers, and elect delegates upward. They gain control over the product and over working conditions, and they carry the costs of coordination meetings, defense duty, and the risk that their own delegates become a new authority. Leaving the workplace means leaving livelihood and political base at once, so exit is constrained.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__council_communist_reading, factory_councils, beneficiary,
    organized, biographical, constrained, national).

% The congress of revocable delegates that coordinates production, distribution, and defense across councils. It sets the agenda and administers the federation, and it is the structural point where delegated authority can harden into a new state: delegates can be recalled in principle, but in practice they control information and armed force.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__council_communist_reading, federated_worker_congress, agenda_setter,
    organized, biographical, constrained, national).

% Professional administrators whose offices and prerogatives are dissolved by council sovereignty: ministries are replaced by elected and rotating delegates. Their expertise is still needed but cannot be exercised as command. A private or technical life is possible, but their identity as an administrative stratum is abolished.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__council_communist_reading, state_bureaucrats, payer,
    institutional, generational, identity_locked, national).

% Party committee members and leaders whose claim to guide the revolution is displaced: the councils take sovereignty, the party loses command over armed force and policy, and no party is banned in the council's name. They can accept a minority seat inside the councils or resist; their identity as the leadership is not transferable.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__council_communist_reading, vanguard_party_officials, payer,
    organized, biographical, identity_locked, national).

% Owners of plant and finance whose title is abolished and whose enterprises pass to councils. They can move liquid capital and themselves across borders, but fixed capital is expropriated in place; where possible they finance opposition and sabotage.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__council_communist_reading, industrial_capitalists, payer,
    powerful, biographical, mobile, global).

% People performing domestic and care labor, the unemployed, and those outside waged enterprise. The council electorate is built on workplace membership, so their interests are spoken for at best; they bear the consequences of economic decisions without a seat. Entering waged work is the only route to representation.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__council_communist_reading, unwaged_household_workers, excluded,
    powerless, biographical, trapped, local).

% Ordinary party members who are also workers: as producers they gain council rights, but as party members they lose the institutional leadership their organization claimed. They must choose between party discipline and council citizenship.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__council_communist_reading, rank_and_file_party_members, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(manifesto_revolutionary_method__council_communist_reading, rank_and_file_party_members, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(manifesto_revolutionary_method__council_communist_reading, factory_councils).
narrative_ontology:fixing_cost_class(manifesto_revolutionary_method__council_communist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aggregates producer decisions across workplaces: councils set production goals and working conditions, and federated congresses coordinate distribution, infrastructure, and defense without a separate administrative class or a party claiming sovereign leadership.
% TRANSFER_FUNCTION: Moves sovereign authority, control of the product, and administrative capacity from owners, state ministries, and party committees to workplace assemblies and their revocable delegates; the material product stays with the producers instead of passing through a rent-collecting layer.
% ABSENT_VOICES: Unwaged household and care workers and the unemployed would object that a workplace franchise silently excludes them from a democracy claiming universality; they have no seat in the assembly structure. Members of suppressed rival parties would object that council sovereignty has repeatedly been closed by the very congresses that claim to express it; they are silenced inside it.
% DISAPPEARANCE_RATIONALE: If the councils vanished overnight, sovereign authority would revert to ministries and party committees, ownership claims would be restored, and delegate-based administration of production would have to be reconstructed or replaced. The federation's coordination and defense functions are real arrangements that depend on it.
% FOUNDING_PROBLEM: The working class needed an organ to take and exercise power that would not reproduce the domination it opposed: the capitalist state concentrates administration above producers, and the party form concentrates leadership above them as well.
% FOUNDING_PROBLEM_CORROBORATION: Labor historians of the Russian, German, Hungarian, and Polish council movements attest the problem from outside the benefiting parties; Bolshevik archival records and Menshevik, anarchist, and socialist accounts alike document the soviets' subordination and the recurring attempts to revive them. Party-state authorities attest only the claim that the problem was already solved. No corroboration comes from the beneficiaries of the vanguard arrangement.
narrative_ontology:disappearance_verdict(manifesto_revolutionary_method__council_communist_reading, world_rearranges).
narrative_ontology:founding_problem_status(manifesto_revolutionary_method__council_communist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(manifesto_revolutionary_method__council_communist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(manifesto_revolutionary_method__council_communist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(manifesto_revolutionary_method__council_communist_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(manifesto_revolutionary_method__council_communist_reading_tests).
:- end_tests(manifesto_revolutionary_method__council_communist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness 0.25: the design has no internal rent layer; participants contribute deliberation and defense duty and receive control of the product; what extraction exists is concentrated on displaced seats, not the base. Suppression 0.65: coercion is directed outward at the old apparatus and at armed defense, not at the form's own members, whose delegates are recallable and whose factions are not banned by design; this keeps it below war-measures levels but above a purely consensual standard. Theater 0.20: assembly deliberation and administration are mostly functional, with congress ritual a minority. Accessibility collapse 0.35: the form does not foreclose the alternatives it competes with (party rule, parliamentary reform, restoration); those remained available and were chosen in most instances. Resistance 0.75: states, parties, owners, and foreign armies resist it, and some producer groups resist it too. The measurement series is U-shaped on one shared grid (t = 0, 1, 4, 10, 19, 39 = 1917, 1918, 1921, 1927, 1936, 1956): low extraction and theater in 1917; rising as the soviet shell was subordinated to the party-state after 1918; peak in the Stalin constitution era; falling again with the Hungarian councils in 1956. The endpoint returns to the base profile; the middle of the series documents the dominated residue, not the form itself.
 *
 * PERSPECTIVAL GAP:
 *   From the factory councils the arrangement is self-rule with a coordination burden. From state bureaucrats and party officials it is expropriation and the loss of an identity. From capital it is confiscation of fixed property. From unwaged household workers it is a franchise that speaks for them without them. The engine computes per-seat types from the seat data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (factory councils, rank-and-file members) have constrained exit but organized or moderate power and receive control, so they sit on the subsidy side (low d). The victims (bureaucrats, party officials) have identity-locked exit and institutional or organized power, and the constraint abolishes their positions, so they sit on the full-target side (high d). Industrial capital is powerful and mobile; the structural derivation would damp its d on exit alone, but expropriation targets fixed capital that cannot leave, which is why an override raises the powerful atom to 0.65. Unwaged household workers are powerless, trapped, and excluded from the benefit, so d is high.
 *
 * MANDATROPHY ANALYSIS:
 *   The council form's mandate is self-emancipation through self-organization. In Russia the mandate was displaced: the soviets persisted as institutions while the mandate migrated to the party, and theater rose. That is mandatrophy in the strict sense: the arrangement outlived the function it was built for. The classification separates coordination from extraction so the form is neither mislabeled as pure rope (which would ignore the real displacement of the bureaucratic strata and the enforcement the form requires) nor as pure snare (which would ignore the genuine, non-captive coordination benefit and the recallability of delegates). If the congress_capture_degeneration omega resolves toward structural capture, the worker seats move toward captured classifications and the receipt of authority moves to the congress.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    manifesto_kernel_reading_contest,
    'Is the council form the method the Manifesto''s revolutionary kernel commits to, or does the kernel commit to a party-guided seizure of power or to gradual democratic reform?',
    'Comparative textual analysis of the Manifesto''s passages on proletarian self-emancipation and on the party, checked against the historical records of council movements (Russia 1917-21, Germany 1918-19, Hungary 1956, Poland 1980-81).',
    'If the vanguard reading is correct, the victim set shifts toward dissenting workers and the extraction concentrates in the party; if the gradualist reading is correct, the time horizon lengthens to generational electoral cycles and suppression falls. This story''s classification holds only for the council reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(manifesto_kernel_reading_contest, conceptual, 'This constraint is one reading (council_communist_reading) of kernel manifesto_revolutionary_method; sibling readings locate sovereignty elsewhere.').

omega_variable(
    congress_capture_degeneration,
    'Does the federated congress remain a revocable instrument of the councils, or does it harden into a new state that subordinates them, as the Russian soviets were subordinated to Sovnarkom and the party?',
    'Institutional comparison of cases with strong recall and factional pluralism (Hungary 1956, Poland 1981) against Russia 1918-21; tracking of recall procedures, faction bans, and control of armed force.',
    'If capture is structural, the worker seats lose their benefit and the receipt of authority moves to the congress; the form''s classification shifts toward a captured arrangement with rising theater.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(congress_capture_degeneration, empirical, 'Whether council sovereignty survives its own coordinating body.').

omega_variable(
    council_franchise_boundary,
    'Does the council electorate rest on waged employment in enterprises, and are unwaged household, care, and unemployed workers thereby excluded from the sovereign body?',
    'Comparison of workplace-based, residence-based, and dual franchises in historical soviets and councils; analysis of who was counted in soviet elections and factory committee votes.',
    'If the franchise is workplace-based, the exclusion is structural: the victim set expands to unwaged workers and the claimed universality of the form narrows.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(council_franchise_boundary, conceptual, 'The membership boundary of the council electorate.').

omega_variable(
    internal_minority_rule,
    'Do councils sustain minority rights internally, or do they reproduce majority tyranny and factional expulsion?',
    'Records of expulsions from soviets (Mensheviks, Socialist Revolutionaries, anarchists, Left Communists), factory committee voting records, and comparison with the one-party consolidation after 1918.',
    'If internal suppression is high, the suppression metric rises, the low-extraction claim is undermined, and the victim set expands to dissenting council members.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(internal_minority_rule, empirical, 'Whether council democracy suppresses internal minorities.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(manifesto_revolutionary_method__council_communist_reading, 0, 39).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mani_tr_t0, manifesto_revolutionary_method__council_communist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement_basis(mani_tr_t0, observed).
narrative_ontology:measurement(mani_tr_t1, manifesto_revolutionary_method__council_communist_reading, theater_ratio, 1, 0.2).
narrative_ontology:measurement_basis(mani_tr_t1, observed).
narrative_ontology:measurement(mani_tr_t4, manifesto_revolutionary_method__council_communist_reading, theater_ratio, 4, 0.4).
narrative_ontology:measurement_basis(mani_tr_t4, observed).
narrative_ontology:measurement(mani_tr_t10, manifesto_revolutionary_method__council_communist_reading, theater_ratio, 10, 0.55).
narrative_ontology:measurement_basis(mani_tr_t10, observed).
narrative_ontology:measurement(mani_tr_t19, manifesto_revolutionary_method__council_communist_reading, theater_ratio, 19, 0.65).
narrative_ontology:measurement_basis(mani_tr_t19, observed).
narrative_ontology:measurement(mani_tr_t39, manifesto_revolutionary_method__council_communist_reading, theater_ratio, 39, 0.2).
narrative_ontology:measurement_basis(mani_tr_t39, observed).

% Extraction over time
narrative_ontology:measurement(mani_be_t0, manifesto_revolutionary_method__council_communist_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement_basis(mani_be_t0, observed).
narrative_ontology:measurement(mani_be_t1, manifesto_revolutionary_method__council_communist_reading, base_extractiveness, 1, 0.3).
narrative_ontology:measurement_basis(mani_be_t1, observed).
narrative_ontology:measurement(mani_be_t4, manifesto_revolutionary_method__council_communist_reading, base_extractiveness, 4, 0.45).
narrative_ontology:measurement_basis(mani_be_t4, observed).
narrative_ontology:measurement(mani_be_t10, manifesto_revolutionary_method__council_communist_reading, base_extractiveness, 10, 0.55).
narrative_ontology:measurement_basis(mani_be_t10, observed).
narrative_ontology:measurement(mani_be_t19, manifesto_revolutionary_method__council_communist_reading, base_extractiveness, 19, 0.6).
narrative_ontology:measurement_basis(mani_be_t19, observed).
narrative_ontology:measurement(mani_be_t39, manifesto_revolutionary_method__council_communist_reading, base_extractiveness, 39, 0.25).
narrative_ontology:measurement_basis(mani_be_t39, observed).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(manifesto_revolutionary_method__council_communist_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(manifesto_revolutionary_method__council_communist_reading, resource_allocation).
narrative_ontology:affects_constraint(manifesto_revolutionary_method__council_communist_reading, manifesto_revolutionary_method__vanguard_rupture_reading).
narrative_ontology:affects_constraint(manifesto_revolutionary_method__council_communist_reading, manifesto_revolutionary_method__democratic_gradualism_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the manifesto_revolutionary_method kernel. The sibling readings instantiate different constraints over the same fixed text: one locates sovereign authority in a guiding party, the other in elected democratic institutions. Their extractiveness and beneficiary/victim structures differ from this one; they are linked as a family and never merged into a single classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(manifesto_revolutionary_method__council_communist_reading, powerful, 0.65).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
