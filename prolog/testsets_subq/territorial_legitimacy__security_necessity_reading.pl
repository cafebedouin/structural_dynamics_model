% ============================================================================
% CONSTRAINT STORY: territorial_legitimacy__security_necessity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_legitimacy__security_necessity_reading, []).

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
 *   constraint_id: territorial_legitimacy__security_necessity_reading
 *   human_readable: Security-Necessity Justification for Post-1967 Territorial Control
 *   domain: political/international_law/territorial_sovereignty
 *
 * SUMMARY:
 *   This is one reading of the territorial_legitimacy kernel: the
 *   security-necessity reading, which holds that Israeli control of the West
 *   Bank, East Jerusalem and the Golan is legitimate as a defensive buffer
 *   and as strategic depth, that Palestinian sovereignty is conditional on
 *   demilitarization, and that settlements are legitimate as security
 *   presence. The constraint under analysis is the standing arrangement of
 *   military administration and territorial control established after 1967
 *   (t=0 is 1967, t=58 is 2025), assessed structurally rather than from
 *   inside the reading's justificatory frame. The reading's own account is
 *   defensive necessity in a hostile environment. The structural record shows
 *   a hybrid: a genuine security-provision function coexisting with a durable
 *   asymmetric transfer of land, water and movement rights to settlers and
 *   security institutions. That is the tangled-rope signature, and the
 *   reading's claim to essential coordination is the claim/metric gap the
 *   corpus exists to measure. The Golan and the West Bank are treated as one
 *   story here for the reading's sake, with an omega recording that they may
 *   be two.
 *
 * KEY AGENTS:
 *   - israeli_government_coalition: agenda setter (institutional/constrained) - sets the legal and budgetary frame, harvests security legitimacy
 *   - israeli_security_establishment: agenda setter and budget recipient (institutional/constrained) - administers the territory, supplies the expertise the reading rests on
 *   - israeli_settler_population: primary beneficiary (powerful/constrained) - captures land, water and roads, and drives the coalition that sustains it
 *   - palestinian_residents_west_bank: primary target (powerless/trapped) - bears military law, permits, closures and detention
 *   - palestinian_farming_communities: target (powerless/trapped) - bears the most direct land transfer in Area C
 *   - golan_syrian_residents: target (powerless/trapped) - live under applied Israeli law on a strategic plateau
 *   - palestinian_authority: intermediate (organized/constrained) - administers services and security cooperation under terms it does not set
 *   - palestinian_refugees: excluded (powerless/trapped) - hold claims the framework defers
 *   - international_legal_bodies: analytical observer (institutional/analytical) - names illegality without enforcement power
 *   - external_guarantor_states: agenda setter at the envelope (institutional/mobile) - arm, protect and pressure without bearing costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_legitimacy__security_necessity_reading, 0.7).
domain_priors:suppression_score(territorial_legitimacy__security_necessity_reading, 0.85).
domain_priors:theater_ratio(territorial_legitimacy__security_necessity_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_legitimacy__security_necessity_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(territorial_legitimacy__security_necessity_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(territorial_legitimacy__security_necessity_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_legitimacy__security_necessity_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(territorial_legitimacy__security_necessity_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_legitimacy__security_necessity_reading, tangled_rope).
narrative_ontology:human_readable(territorial_legitimacy__security_necessity_reading, "Security-Necessity Justification for Post-1967 Territorial Control").
narrative_ontology:topic_domain(territorial_legitimacy__security_necessity_reading, "political/international_law/territorial_sovereignty").

domain_priors:requires_active_enforcement(territorial_legitimacy__security_necessity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_legitimacy__security_necessity_reading, '2378009f-fc1b-4f5a-8973-39dd100cbd1b').
narrative_ontology:cs_kernel_codification('2378009f-fc1b-4f5a-8973-39dd100cbd1b', fixed_text).
narrative_ontology:cs_authority_grounding('2378009f-fc1b-4f5a-8973-39dd100cbd1b', expertise).
narrative_ontology:cs_interpretation_layer_present('2378009f-fc1b-4f5a-8973-39dd100cbd1b').
narrative_ontology:cs_reading_relation('2378009f-fc1b-4f5a-8973-39dd100cbd1b', territorial_legitimacy__partition_reading, influences).
narrative_ontology:cs_reading_relation('2378009f-fc1b-4f5a-8973-39dd100cbd1b', territorial_legitimacy__indigenous_continuity_reading, coexists_with).
narrative_ontology:cs_axiom('2378009f-fc1b-4f5a-8973-39dd100cbd1b', foundational, strategic_depth_grounds_legitimate_control).
narrative_ontology:cs_axiom_status(strategic_depth_grounds_legitimate_control, holdable).
narrative_ontology:cs_axiom_grounding('2378009f-fc1b-4f5a-8973-39dd100cbd1b', strategic_depth_grounds_legitimate_control, instrumental).
narrative_ontology:cs_axiom('2378009f-fc1b-4f5a-8973-39dd100cbd1b', foundational, sovereignty_conditional_on_demilitarization).
narrative_ontology:cs_axiom_status(sovereignty_conditional_on_demilitarization, holdable).
narrative_ontology:cs_axiom_grounding('2378009f-fc1b-4f5a-8973-39dd100cbd1b', sovereignty_conditional_on_demilitarization, conventional).
narrative_ontology:cs_reference_frame('2378009f-fc1b-4f5a-8973-39dd100cbd1b', defensible_borders_doctrine).
narrative_ontology:cs_drift_state('2378009f-fc1b-4f5a-8973-39dd100cbd1b', post_october_2023_war, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('2378009f-fc1b-4f5a-8973-39dd100cbd1b', '').
narrative_ontology:cs_kernel_id(territorial_legitimacy__security_necessity_reading, territorial_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_legitimacy__security_necessity_reading, israeli_settler_population).
narrative_ontology:constraint_beneficiary(territorial_legitimacy__security_necessity_reading, israeli_security_establishment).
narrative_ontology:constraint_victim(territorial_legitimacy__security_necessity_reading, palestinian_residents_west_bank).
narrative_ontology:constraint_victim(territorial_legitimacy__security_necessity_reading, palestinian_farming_communities).
narrative_ontology:constraint_victim(territorial_legitimacy__security_necessity_reading, golan_syrian_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(territorial_legitimacy__security_necessity_reading, palestinian_authority).
narrative_ontology:constraint_vindicates(territorial_legitimacy__security_necessity_reading, strategic_depth_doctrine).
narrative_ontology:constraint_vindicates(territorial_legitimacy__security_necessity_reading, demilitarization_conditionality).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the legal, budgetary and land-designation framework for military administration and settlement construction. Coalition arithmetic makes continuation the low-cost option and withdrawal the high-cost one; the seat draws legitimacy from the security framing while facing a settler electorate that would punish retreat. It administers the arrangement and cannot leave it without a domestic political rupture.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, israeli_government_coalition, agenda_setter,
    institutional, generational, constrained, national).

% Runs the military administration, the permit and checkpoint system, and security cooperation with the Palestinian Authority, and receives the budget and strategic terrain the arrangement supplies. Its officers testify both that the territory provides early warning depth and that guarding settlements consumes forces that would otherwise be at the border. Individual officers rotate out; the institution's mission is defined by the arrangement, which is why leaving it is not an available move for the seat as such.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, israeli_security_establishment, agenda_setter,
    institutional, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy__security_necessity_reading, israeli_security_establishment, beneficiary).

% Occupies land, water and road infrastructure reserved for it by the administration, living under civilian Israeli law while the surrounding Palestinian population lives under military law. Leaving would mean abandoning homes and an identity project, so exit is constrained rather than free. It is politically organized and shapes the coalition that administers the constraint, which makes it a driver as well as a recipient.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, israeli_settler_population, beneficiary,
    powerful, generational, constrained, regional).

% Live under military law and a permit regime governing movement between towns, access to farmland, family unification and construction. They bear closures, demolitions, detention and settler violence, while their taxes are collected and remitted by the same administration. Emigration is the only exit and is rejected by most, so the seat remains in place.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, palestinian_residents_west_bank, payer,
    powerless, biographical, trapped, regional).

% Herders and farmers in Area C face restricted access to grazing land and water, demolition orders on structures, firing zones and settlement master plans that close their land. They carry the most direct land transfer of the arrangement with the least legal mobility to contest it, and their livelihood depends on the permits they are least able to obtain.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, palestinian_farming_communities, payer,
    powerless, biographical, trapped, local).

% Mostly Druze residents of the Golan, living under Israeli law applied since 1981, commonly holding residency rather than citizenship. Their land serves the plateau's strategic role; families are separated by a line that is also a negotiating asset. Their legal position differs from the West Bank population, but their experience of the depth requirement is structurally similar.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, golan_syrian_residents, payer,
    powerless, biographical, trapped, local).

% Administers civil life in Areas A and B and coordinates security with the Israeli army, collecting and carrying the costs of an arrangement it does not set. It is exposed to the charge of subcontracting the constraint and is also the seat whose collapse would force the army to administer more directly. Dissolution would remove its services and threaten its own institutional survival, so exit is heavily constrained.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, palestinian_authority, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy__security_necessity_reading, palestinian_authority, agenda_setter).

% Hold claims from 1948 that negotiations treat as indefinitely deferred final-status items inside a framework whose security premise presumes the outcome. They are not in the room. Their objection is that necessity is asserted before the question of who has title is ever reached.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, palestinian_refugees, excluded,
    powerless, generational, trapped, global).

% The International Court of Justice, UN organs and treaty committees assess the arrangement's legality. The 2024 advisory opinion held the continued presence unlawful and called for ending settlements. These bodies can name illegality but cannot enforce, so the seat holds real normative force with no material power over the arrangement.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, international_legal_bodies, observer,
    institutional, generational, analytical, global).

% The United States and other governments supply arms, aid and diplomatic protection while pressing for negotiated settlement. Their leverage is real and their exit is mobile: they can shift patronage without bearing the constraint's costs. They set the envelope in which the necessity claim is tested and repeatedly certify the arrangement as defensible while calling settlements an obstacle.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__security_necessity_reading, external_guarantor_states, agenda_setter,
    institutional, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_legitimacy__security_necessity_reading, israeli_settler_population).
narrative_ontology:fixing_cost_class(territorial_legitimacy__security_necessity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides external defense and early warning for a small state whose population center sits in a narrow coastal strip, and administers civil order, water allocation and security cooperation across the territories. Because the conflict is unresolved, one administration coordinates access to land, roads and labor for two populations under two different legal regimes.
% TRANSFER_FUNCTION: Moves land, water and movement rights from Palestinian residents and farming communities to Israeli settlers and to the security establishment, and moves security risk away from Israeli population centers onto the administered population, which bears military law, permits, closures and detention. Tax revenue and labor flow through the same administration that restricts them.
% ABSENT_VOICES: Palestinian refugees from 1948 and their descendants, Palestinian prisoners and detainees, Area C herders, and Golan residents have no seat in the framework's terms. They would object that the security premise settles the title question in advance, and that demilitarization is demanded of one party only.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would end military administration, remove hundreds of thousands of settlers, reopen water allocation, force a new security regime on a narrow state, and re-open refugee claims. The Palestinian Authority would either collapse or expand, and regional states and guarantors would be pulled in. Both populations' daily lives would reorganize within weeks; this is not a natural fact that would pass unnoticed.
% FOUNDING_PROBLEM: After 1967 a state with a narrow coastal population center and no strategic depth faced hostile armies on three fronts; the captured territories supplied buffer, early warning and bargaining assets, and the security frame held that peace required defensible rather than armistice borders.
% FOUNDING_PROBLEM_CORROBORATION: The government and the security establishment attest the problem is live, citing rocket ranges and the October 2023 attack. Outside the benefiting parties the record is mixed and largely skeptical: the 1979 treaty with Egypt and the 1994 treaty with Jordan removed the conventional eastern threat; former Shin Bet and Mossad chiefs testify publicly that settlements burden rather than secure; the ICJ's 2024 advisory opinion holds the continued presence unlawful; the 2002 Arab League initiative offered normalization for withdrawal. The reading's proponents acknowledge the threat picture changed but argue it worsened, and no consensus outside the beneficiary set supports strategic depth as the operative justification for settlement.
narrative_ontology:disappearance_verdict(territorial_legitimacy__security_necessity_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_legitimacy__security_necessity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_legitimacy__security_necessity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_legitimacy__security_necessity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_legitimacy__security_necessity_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_legitimacy__security_necessity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_legitimacy__security_necessity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_legitimacy__security_necessity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.70) is high because the arrangement transfers land, water and movement rights from an administered population to a settler population governed by a different law, and because the same administration collects the taxes and the labor. Suppression (0.85) is higher than extractiveness because persistence depends on active enforcement: checkpoints, the barrier, permit denials, detention, and a force posture organized around protecting settlements. Theater (0.55) crosses the midpoint at the end of the interval: the security rationale and the actual settlement-protection function have drifted apart, and the security services' own testimony is that settlements consume forces. Accessibility collapse (0.50) sits at the midpoint because alternatives are numerous and openly discussed - two states, confederation, autonomy, one state - but none is practically reachable from the constrained seats. Resistance (0.70) reflects Palestinian opposition, international legal repudiation and substantial Israeli and diaspora dissent; it is not higher because the arrangement is domestically normalized and the Authority cooperates on security. The three series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the government and security seats the arrangement reads as a defensive necessity with a real coordination core: the state is small, the population center is exposed, and control supplies early warning and a bargaining position. From the resident and farming seats the same structure reads as an administered alien regime - one population under military law with building and movement permits controlled by another that lives under civilian law and takes the land. From the settler seat it reads as protected habitation. The engine computes each seat's classification from power, exit options and directionality: the settler seat sits near the beneficiary end, the resident seats near the full-target end (victim, powerless, trapped), the security establishment intermediate (agenda setter and budget beneficiary, constrained by its own mission), and the guarantor states near symmetric-mobile.
 *
 * DIRECTIONALITY LOGIC:
 *   The settler population is declared beneficiary: it collects land, water and roads without administering, and its exit is constrained by property and identity. The security establishment is beneficiary as well as agenda setter: it collects budget, strategic terrain and institutional mission. Palestinian residents, farming communities and Golan residents are victims: they bear the costs and are trapped or near-trapped, which places them near the full-target end rather than the symmetric middle. The Authority is a payer with a secondary agenda-setting role, so its directionality is above symmetric but below the residents'. Refugees are excluded rather than targeted: the constraint does not administer their claim, it defers it. No directionality overrides are authored; the structural declarations carry the derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The security mandate is a mandatrophy candidate. Its founding problem was conventional invasion by neighboring states; the Egyptian and Jordanian treaties and the transformation of warfare by precision weapons and non-state actors have changed it substantially. If the problem is dead, the arrangement is a piton-like inheritance kept alive by the settlement coalition and by the institutional inertia of the security establishment. If it is live in a new form - as the October 2023 attack is cited to show - then the coordination core is real and the reading is not merely a cover story. The story records the status as contested rather than resolving it by metric fiat, so the mismatch consumer (founding_problem_status x disappearance_verdict) does not fire a zombie flag on a contested status. The classification prevents error in both directions: calling it pure coordination would ignore the land transfer; calling it pure extraction would ignore the defense function that even critics concede is a state function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    security_necessity_vs_territorial_rent,
    'Is territorial control militarily required for the state''s defense, or is security necessity a legitimating cover for settlement expansion and resource capture?',
    'Compare the army''s own force-posture and budget assessments for defending settlements against the marginal security gained, and test whether settlement locations track strategic terrain or land and water quality.',
    'If control is genuinely required, the constraint has a real coordination core and is closer to a scaffold; if the necessity claim is cover, the transfer is the operative content and the reading is a false summit of necessity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(security_necessity_vs_territorial_rent, empirical, 'Security function versus territorial rent in the post-1967 regime.').

omega_variable(
    strategic_depth_doctrine_validity,
    'Does territorial depth still deliver security in an era of precision-guided munitions, long-range rockets and peace treaties with Egypt and Jordan?',
    'Military-technical analysis of modern strike ranges, the record of wars since 1973, the two peace treaties, and the 2005 disengagement followed by rocket fire from Gaza.',
    'If depth is obsolete, the reading''s foundational instrumental axiom weakens and the arrangement''s persistence must be explained by other interests; if depth still matters, the axiom holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(strategic_depth_doctrine_validity, empirical, 'Whether strategic depth remains an operative security requirement.').

omega_variable(
    settlements_security_externality,
    'Do settlements add to or subtract from the security that territorial control is said to provide?',
    'Force-allocation data comparing troops protecting settlements with troops defending the border, testimony of former security chiefs, and the effect of settler violence on security cooperation with the Authority.',
    'If net negative, the claim that settlements are legitimate as security presence fails on the reading''s own terms and the arrangement is better described as transfer with a security alibi.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlements_security_externality, empirical, 'Net security effect of the settlement enterprise.').

omega_variable(
    demilitarization_conditionality_stability,
    'Is sovereignty conditional on demilitarization a stable settlement, or does it reproduce the insecurity it is meant to cure?',
    'Comparative evidence from demilitarized zones and peace agreements (Sinai, Jordan Valley arrangements, Bosnia, Cyprus) plus the record of failed security transitions.',
    'If the condition is unstable, the reading''s second axiom fails and the choice is between two insecure outcomes; if stable, conditional sovereignty is a workable basis.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(demilitarization_conditionality_stability, empirical, 'Stability of sovereignty conditional on demilitarization.').

omega_variable(
    reading_indexed_epsilon_divergence,
    'This constraint is one reading of the territorial_legitimacy kernel: would a sibling reading author a different epsilon for the same standing arrangement, and is the difference located in the arrangement or in the premise?',
    'Generate partition_reading and indigenous_continuity_reading as separate epsilon-invariant stories, then compare their authored epsilon and type against this one over the same referent.',
    'If epsilon diverges across readings, the corpus measures reading-indexed assessment of a shared structure; if it converges, the readings differ only in legitimacy premise while agreeing on the arrangement''s operation. This reading''s own advocates would assess epsilon well below the structural measure, and that gap is exactly the reading-indexed component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_indexed_epsilon_divergence, conceptual, 'Kernel-reading under-determination of epsilon.').

omega_variable(
    west_bank_golan_decomposition,
    'Are the West Bank and the Golan one constraint or two?',
    'Compare legal form (military administration versus application of Israeli law), resident populations, settlement structures and exit options; if the profiles differ sharply, split into two stories linked by network.affects_constraints.',
    'If they are two constraints, this story averages an annexed strategic plateau together with a militarily administered Palestinian population, and its metrics blend distinct regimes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(west_bank_golan_decomposition, conceptual, 'Whether the post-1967 territories are one constraint or several.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_legitimacy__security_necessity_reading, 0, 58).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t0, territorial_legitimacy__security_necessity_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(terr_tr_t10, territorial_legitimacy__security_necessity_reading, theater_ratio, 10, 0.32).
narrative_ontology:measurement(terr_tr_t20, territorial_legitimacy__security_necessity_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement(terr_tr_t30, territorial_legitimacy__security_necessity_reading, theater_ratio, 30, 0.42).
narrative_ontology:measurement(terr_tr_t40, territorial_legitimacy__security_necessity_reading, theater_ratio, 40, 0.46).
narrative_ontology:measurement(terr_tr_t50, territorial_legitimacy__security_necessity_reading, theater_ratio, 50, 0.5).
narrative_ontology:measurement(terr_tr_t58, territorial_legitimacy__security_necessity_reading, theater_ratio, 58, 0.55).

% Extraction over time
narrative_ontology:measurement(terr_be_t0, territorial_legitimacy__security_necessity_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(terr_be_t10, territorial_legitimacy__security_necessity_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(terr_be_t20, territorial_legitimacy__security_necessity_reading, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(terr_be_t30, territorial_legitimacy__security_necessity_reading, base_extractiveness, 30, 0.6).
narrative_ontology:measurement(terr_be_t40, territorial_legitimacy__security_necessity_reading, base_extractiveness, 40, 0.65).
narrative_ontology:measurement(terr_be_t50, territorial_legitimacy__security_necessity_reading, base_extractiveness, 50, 0.68).
narrative_ontology:measurement(terr_be_t58, territorial_legitimacy__security_necessity_reading, base_extractiveness, 58, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t0, territorial_legitimacy__security_necessity_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(terr_su_t10, territorial_legitimacy__security_necessity_reading, suppression_requirement, 10, 0.55).
narrative_ontology:measurement(terr_su_t20, territorial_legitimacy__security_necessity_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement(terr_su_t30, territorial_legitimacy__security_necessity_reading, suppression_requirement, 30, 0.72).
narrative_ontology:measurement(terr_su_t40, territorial_legitimacy__security_necessity_reading, suppression_requirement, 40, 0.82).
narrative_ontology:measurement(terr_su_t50, territorial_legitimacy__security_necessity_reading, suppression_requirement, 50, 0.8).
narrative_ontology:measurement(terr_su_t58, territorial_legitimacy__security_necessity_reading, suppression_requirement, 58, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_legitimacy__security_necessity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(territorial_legitimacy__security_necessity_reading, territorial_legitimacy__partition_reading).
narrative_ontology:affects_constraint(territorial_legitimacy__security_necessity_reading, territorial_legitimacy__indigenous_continuity_reading).

% DUAL FORMULATION NOTE:
% The territorial_legitimacy kernel decomposes into three readings that share a referent (the standing territorial arrangement) and differ in the premise that grounds title. Each is authored as a separate epsilon-invariant constraint rather than one story with a perspective parameter; the security-necessity reading conditions the partition reading's border claims and coexists with the indigenous-continuity reading as a rival basis in public discourse.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
