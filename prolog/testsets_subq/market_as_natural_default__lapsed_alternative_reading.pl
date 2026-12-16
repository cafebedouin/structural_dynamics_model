% ============================================================================
% CONSTRAINT STORY: market_as_natural_default__lapsed_alternative_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_market_as_natural_default__lapsed_alternative_reading, []).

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
 *   constraint_id: market_as_natural_default__lapsed_alternative_reading
 *   human_readable: Market as Natural Default (Lapsed-Alternative Reading)
 *   domain: political_economy/ideology_studies/economic_history
 *
 * SUMMARY:
 *   Kernel reading: market_as_natural_default instantiated as
 *   lapsed_alternative_reading. The market order appears natural not because
 *   incumbents actively defend it but because alternative arrangements have
 *   lapsed from living memory. This story is one member of a three-reading
 *   family; the siblings locate the default's persistence in beneficiary
 *   maintenance and in capture-after-amnesia respectively. Here no incumbent
 *   beneficiary class is identified: the only declared beneficiary is the
 *   universal participant set, and gain_flow is authored as diffuse. The
 *   expected structural delta for this reading is low extractiveness and
 *   recoverable alternatives; the metrics reflect that delta descriptively,
 *   while claimed_type records the structural claim that the arrangement is
 *   genuine coordination without active closure.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(market_as_natural_default__lapsed_alternative_reading, 0.12).
domain_priors:suppression_score(market_as_natural_default__lapsed_alternative_reading, 0.08).
domain_priors:theater_ratio(market_as_natural_default__lapsed_alternative_reading, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(market_as_natural_default__lapsed_alternative_reading, extractiveness, 0.12).
narrative_ontology:constraint_metric(market_as_natural_default__lapsed_alternative_reading, suppression_requirement, 0.08).
narrative_ontology:constraint_metric(market_as_natural_default__lapsed_alternative_reading, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(market_as_natural_default__lapsed_alternative_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(market_as_natural_default__lapsed_alternative_reading, resistance, 0.18).

% --- Constraint claim ---
narrative_ontology:constraint_claim(market_as_natural_default__lapsed_alternative_reading, rope).
narrative_ontology:human_readable(market_as_natural_default__lapsed_alternative_reading, "Market as Natural Default (Lapsed-Alternative Reading)").
narrative_ontology:topic_domain(market_as_natural_default__lapsed_alternative_reading, "political_economy/ideology_studies/economic_history").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(market_as_natural_default__lapsed_alternative_reading, 'ce4b0392-525b-4821-bce8-636489efafb6').
narrative_ontology:cs_kernel_codification('ce4b0392-525b-4821-bce8-636489efafb6', implicit).
narrative_ontology:cs_authority_grounding('ce4b0392-525b-4821-bce8-636489efafb6', distributed).
narrative_ontology:cs_reading_relation('ce4b0392-525b-4821-bce8-636489efafb6', market_as_natural_default__beneficiary_maintained_reading, coexists_with).
narrative_ontology:cs_reading_relation('ce4b0392-525b-4821-bce8-636489efafb6', market_as_natural_default__hybrid_amnesia_reading, influences).
narrative_ontology:cs_axiom('ce4b0392-525b-4821-bce8-636489efafb6', foundational, naturalization_is_lapsed_memory_artifact).
narrative_ontology:cs_axiom_status(naturalization_is_lapsed_memory_artifact, holdable).
narrative_ontology:cs_axiom_grounding('ce4b0392-525b-4821-bce8-636489efafb6', naturalization_is_lapsed_memory_artifact, empirically_contingent).
narrative_ontology:cs_axiom('ce4b0392-525b-4821-bce8-636489efafb6', foundational, no_incumbent_class_sustains_market_default).
narrative_ontology:cs_axiom_status(no_incumbent_class_sustains_market_default, holdable).
narrative_ontology:cs_axiom_grounding('ce4b0392-525b-4821-bce8-636489efafb6', no_incumbent_class_sustains_market_default, empirically_contingent).
narrative_ontology:cs_axiom('ce4b0392-525b-4821-bce8-636489efafb6', secondary, alternatives_recoverable_by_historical_research).
narrative_ontology:cs_axiom_status(alternatives_recoverable_by_historical_research, holdable).
narrative_ontology:cs_axiom_grounding('ce4b0392-525b-4821-bce8-636489efafb6', alternatives_recoverable_by_historical_research, empirically_contingent).
narrative_ontology:cs_reference_frame('ce4b0392-525b-4821-bce8-636489efafb6', plural_allocation_repertoire).
narrative_ontology:cs_drift_state('ce4b0392-525b-4821-bce8-636489efafb6', contemporary_market_society, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ce4b0392-525b-4821-bce8-636489efafb6', '').
narrative_ontology:cs_kernel_id(market_as_natural_default__lapsed_alternative_reading, market_as_natural_default).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(market_as_natural_default__lapsed_alternative_reading, market_participants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(market_as_natural_default__lapsed_alternative_reading, market_participants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Transact as buyers, sellers, and workers inside the market order. They receive the coordination benefits of price information, contract enforcement, and decentralized provisioning, and they bear diffuse transaction costs and market discipline. They have no living memory of the arrangements that lapsed, and leaving the order is not a practical option.
narrative_ontology:constraint_stakeholder(market_as_natural_default__lapsed_alternative_reading, market_participants, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(market_as_natural_default__lapsed_alternative_reading, market_participants, payer).

% Administers the market framework: property law, monetary policy, and competition rules. It deliberates among market instruments but not about the market form itself, because the natural default bounds what counts as an option. It could alter rules, but the question of alternatives does not arise in its proceedings.
narrative_ontology:constraint_stakeholder(market_as_natural_default__lapsed_alternative_reading, economic_policy_establishment, agenda_setter,
    institutional, generational, arbitrage, national).

% Reproduces the market-as-default in curricula, models, and policy advice. Its practitioners are trained inside the default and rewarded for work that presumes it; alternatives appear as historical curiosities or failed experiments. Individual economists can dissent, but the discipline's authority rests on a shared paradigm rather than on any single seat's receipts.
narrative_ontology:constraint_stakeholder(market_as_natural_default__lapsed_alternative_reading, mainstream_economics_discipline, agenda_setter,
    organized, generational, constrained, global).

% Operate non-market or hybrid arrangements such as worker cooperatives, commons management, and mutual aid. They have something to say about allocation without markets, but the default treats their arrangements as exceptions or premodern remnants, so they are not in the policy conversation. Their practices are living evidence that alternatives are possible, though fragmented.
narrative_ontology:constraint_stakeholder(market_as_natural_default__lapsed_alternative_reading, alternative_economy_practitioners, excluded,
    moderate, biographical, constrained, local).

% Recover the historical record of lapsed alternatives: guilds, commons, non-market provisioning, cooperative movements, and planned-allocation experiments. They document that market dominance is contingent and that alternatives were often abandoned for reasons other than demonstrated inferiority. Their research is the main channel by which the default could be denaturalized.
narrative_ontology:constraint_stakeholder(market_as_natural_default__lapsed_alternative_reading, economic_historians, observer,
    moderate, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(market_as_natural_default__lapsed_alternative_reading, diffuse).
narrative_ontology:fixing_cost_class(market_as_natural_default__lapsed_alternative_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates decentralized production, exchange, and investment among strangers under dispersed information: prices aggregate knowledge, property and contract reduce conflict, and competition disciplines costs. It solves a real multi-party allocation problem without continuous central deliberation.
% TRANSFER_FUNCTION: Moves goods, labor, and purchasing power among participants through exchange. In this reading no durable rent is identified as flowing to an incumbent class; what is transferred is coordination itself, along with diffuse transaction costs and market discipline borne by the same participants.
% ABSENT_VOICES: Practitioners of lapsed alternatives such as commons, cooperatives, mutual aid, and non-market provisioning, together with the historical record of their experiments. They would argue that the market form is one contingent arrangement among several; they are absent because their arrangements lapsed from living memory and are treated as exceptions rather than options.
% DISAPPEARANCE_RATIONALE: The market coordination would not vanish, but the naturalization that bounds policy agendas, curricula, and institutional imagination would. Deliberation would reopen to allocation forms now documented only in archives, and the economics discipline and policy establishment would lose their default benchmark. Because arrangements depend on the default, the world would rearrange.
% FOUNDING_PROBLEM: How to coordinate economic activity among strangers at scale without continuous central deliberation about allocation.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians, anthropologists of exchange, and comparative institutional scholars outside any beneficiary set attest that non-market allocation systems worked at scale and that the market's naturalness is a historical product. The economics discipline attests that the coordination problem is live; no incumbent beneficiary set exists to attest the default, which is itself signal.
narrative_ontology:disappearance_verdict(market_as_natural_default__lapsed_alternative_reading, world_rearranges).
narrative_ontology:founding_problem_status(market_as_natural_default__lapsed_alternative_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(market_as_natural_default__lapsed_alternative_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(market_as_natural_default__lapsed_alternative_reading, 'none', 1).
narrative_ontology:epsilon_provenance(market_as_natural_default__lapsed_alternative_reading, 0.12, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(market_as_natural_default__lapsed_alternative_reading_tests).
:- end_tests(market_as_natural_default__lapsed_alternative_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is rope: the market solves a real multi-party allocation problem, alternatives are not suppressed, and participants are net beneficiaries. Descriptively, extractiveness is low (0.12) because the arrangement's costs are diffuse transaction costs and market discipline rather than a rent paid to an identified seat; suppression is very low (0.08) because no coercive apparatus beyond ordinary contract enforcement is required to keep alternatives out; theater is moderate-low (0.25) because naturalization rhetoric such as 'there is no alternative' is real but thin and mostly reiterative; accessibility collapse is partial (0.35) because alternatives are forgotten rather than destroyed and can be recovered by research; resistance is low (0.18) because opposition is fragmented. The temporal series track a slow drift: extraction and theater rise modestly as the default hardens, but remain far below the ranges characteristic of capture. If the engine computes a different type from these inputs, that divergence is the measurement, not an error.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence: from the policy establishment's seat the default is background common sense, not a constraint, so it computes near the beneficiary end; from market participants' seat it is inescapable but net beneficial, near symmetric with constrained exit; from alternative practitioners' seat it is a wall that renders their arrangements invisible, the closest thing to a target position in the story, though they are excluded rather than extracted from; from the historian's analytical seat the whole structure is visible as contingent. The engine computes these per-seat positions from power, exit, and declared roles; no per-seat type is authored here.
 *
 * DIRECTIONALITY LOGIC:
 *   Only market_participants is declared a beneficiary, and it is the universal participant set rather than a capturing class; with constrained exit its directionality sits near but not at the beneficiary end. No victims are declared, because this reading finds no targeted class. Alternative-economy practitioners are excluded from the conversation, not extracted from; the policy establishment and the economics discipline administer the default without being identified as its beneficiaries. If a sibling reading's incumbent beneficiary class were established, an override would be needed to move that seat toward the target end; none is warranted here.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 mismatch consumer reads only the pair (founding_problem_status, disappearance_verdict). Here the status is contested and the verdict is world_rearranges, so no capture or zombie flag fires. That is correct for this reading: the coordination problem is live, but whether the market form is its necessary solution is disputed, and the arrangements that depend on the naturalization would rearrange if it vanished. By contrast, a beneficiary-maintained reading would likely author status dead with verdict world_rearranges, which is exactly the mismatch the consumer flags. The classification here prevents mislabeling inertia as extraction: no seat captures the default, so the story is not a snare; and because coordination is genuine, it is not pure theater either.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of market_as_natural_default located: in the mechanism that sustains the default, or in the degree of beneficiary capture?',
    'Comparative reading of the three sibling stories over the same referent, plus historical case evidence on whether market-making episodes were actively defended or merely forgotten.',
    'If capture is found, this reading''s low epsilon understates the constraint and the family should be read through hybrid_amnesia_reading; if not, the lapsed-alternative reading stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement across kernel readings.').

omega_variable(
    beneficiary_identifiability,
    'Is there any incumbent class that captures durable rents from the market default, or are the benefits fully diffuse?',
    'Rent-share analysis, lobbying and campaign-finance records, and historical case studies of market-making episodes, compared against the beneficiary sets authored by the sibling readings.',
    'If a class is identified, this reading collapses into beneficiary_maintained_reading and extractiveness rises; if none is found, the diffuse-benefit reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_identifiability, empirical, 'Whether an incumbent beneficiary class exists.').

omega_variable(
    alternative_recoverability,
    'Can lapsed alternatives be recovered from the historical record well enough to re-enter deliberation as live options?',
    'Historical and ethnographic reconstruction of non-market institutions such as commons, cooperatives, mutual aid, and non-market provisioning, plus pilot-scale reinstitution experiments.',
    'If recovery is possible, the default''s persistence is a memory problem with a comparatively cheap fix; if not, the forgetting is closer to irreversible suppression and the constraint''s grip is higher than measured.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(alternative_recoverability, empirical, 'Whether forgotten alternatives are recoverable.').

omega_variable(
    suppression_vs_internalized_default,
    'Is the measured low suppression genuine absence of coercion, or is coercion internalized as the unthinkability of alternatives?',
    'Compare explicit restrictions on non-market organization with the cognitive availability of alternatives before and after historical documentation.',
    'If internalized, effective suppression is higher than the scalar suggests and this reading moves toward the hybrid; if not, the low-suppression reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_vs_internalized_default, empirical, 'Structural versus internalized suppression of alternatives.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(market_as_natural_default__lapsed_alternative_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mark_tr_t0, market_as_natural_default__lapsed_alternative_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(mark_tr_t20, market_as_natural_default__lapsed_alternative_reading, theater_ratio, 20, 0.15).
narrative_ontology:measurement(mark_tr_t40, market_as_natural_default__lapsed_alternative_reading, theater_ratio, 40, 0.18).
narrative_ontology:measurement(mark_tr_t60, market_as_natural_default__lapsed_alternative_reading, theater_ratio, 60, 0.21).
narrative_ontology:measurement(mark_tr_t80, market_as_natural_default__lapsed_alternative_reading, theater_ratio, 80, 0.23).
narrative_ontology:measurement(mark_tr_t100, market_as_natural_default__lapsed_alternative_reading, theater_ratio, 100, 0.25).

% Extraction over time
narrative_ontology:measurement(mark_be_t0, market_as_natural_default__lapsed_alternative_reading, base_extractiveness, 0, 0.08).
narrative_ontology:measurement(mark_be_t20, market_as_natural_default__lapsed_alternative_reading, base_extractiveness, 20, 0.09).
narrative_ontology:measurement(mark_be_t40, market_as_natural_default__lapsed_alternative_reading, base_extractiveness, 40, 0.1).
narrative_ontology:measurement(mark_be_t60, market_as_natural_default__lapsed_alternative_reading, base_extractiveness, 60, 0.11).
narrative_ontology:measurement(mark_be_t80, market_as_natural_default__lapsed_alternative_reading, base_extractiveness, 80, 0.115).
narrative_ontology:measurement(mark_be_t100, market_as_natural_default__lapsed_alternative_reading, base_extractiveness, 100, 0.12).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(market_as_natural_default__lapsed_alternative_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(market_as_natural_default__lapsed_alternative_reading, resource_allocation).
narrative_ontology:affects_constraint(market_as_natural_default__lapsed_alternative_reading, beneficiary_maintained_reading).
narrative_ontology:affects_constraint(market_as_natural_default__lapsed_alternative_reading, hybrid_amnesia_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the market_as_natural_default kernel: three readings over the same referent, each with its own epsilon. This reading is the low-extraction member (inertia without a beneficiary class); beneficiary_maintained_reading locates active defense in incumbents; hybrid_amnesia_reading locates capture enabled by the initial lapse.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
