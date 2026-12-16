% ============================================================================
% CONSTRAINT STORY: commerce_clause_text__expansive_federal_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_commerce_clause_text__expansive_federal_reading, []).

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
 *   constraint_id: commerce_clause_text__expansive_federal_reading
 *   human_readable: Expansive Federal Reading of the Commerce Clause (Aggregate Effects)
 *   domain: constitutional_law/federalism/commerce_regulation
 *
 * SUMMARY:
 *   This story is one reading of the contested kernel commerce_clause_text.
 *   The expansive_federal_reading holds that interstate commerce encompasses
 *   all economic activity with substantial aggregate effects on national
 *   markets, making the federal government the primary regulatory authority
 *   over a vast economic domain and subordinating state power. Its lineage
 *   runs from Gibbons through Wickard, Heart of Atlanta, and Raich, with
 *   Lopez, Morrison, and NFIB as outer-limit episodes. The other readings of
 *   the kernel, originalist_narrow_reading and
 *   substantial_effects_limited_reading, are separate constraints and are not
 *   described inside this one. The claim/metric gap is deliberate: I claim
 *   tangled_rope (genuine coordination plus asymmetric authority transfer)
 *   and author the metrics as I believe them descriptively true; the engine
 *   computes per-seat types and may diverge.
 *
 * KEY AGENTS:
 *   - federal_congress_and_agencies: primary beneficiary and agenda setter (institutional/arbitrage) â wields and defends the aggregated power
 *   - supreme_court_commerce_jurisprudence: agenda setter and boundary adjudicator (institutional/constrained) â interprets the kernel
 *   - national_market_firms: beneficiary (organized/mobile) â collect uniformity, do not administer it
 *   - workers_and_civil_rights_claimants: beneficiary (organized/constrained) â federal protection rides on the same power
 *   - state_governments: payer (institutional/constrained) â lose police power inside their own borders
 *   - intrastate_noncommercial_actors: primary target (powerless/constrained) â wholly local conduct aggregated into federal jurisdiction
 *   - municipal_governments: excluded (organized/constrained) â bounded downstream, never a party to the interpretation
 *   - legal_historians_and_federalism_scholars: analytical observer (analytical/analytical) â external genealogy corroboration
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(commerce_clause_text__expansive_federal_reading, 0.58).
domain_priors:suppression_score(commerce_clause_text__expansive_federal_reading, 0.55).
domain_priors:theater_ratio(commerce_clause_text__expansive_federal_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(commerce_clause_text__expansive_federal_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(commerce_clause_text__expansive_federal_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(commerce_clause_text__expansive_federal_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(commerce_clause_text__expansive_federal_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(commerce_clause_text__expansive_federal_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(commerce_clause_text__expansive_federal_reading, tangled_rope).
narrative_ontology:human_readable(commerce_clause_text__expansive_federal_reading, "Expansive Federal Reading of the Commerce Clause (Aggregate Effects)").
narrative_ontology:topic_domain(commerce_clause_text__expansive_federal_reading, "constitutional_law/federalism/commerce_regulation").

domain_priors:requires_active_enforcement(commerce_clause_text__expansive_federal_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(commerce_clause_text__expansive_federal_reading, 'e5e94e7b-5396-49d4-9cab-2ac9f5b9af43').
narrative_ontology:cs_kernel_codification('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', fixed_text).
narrative_ontology:cs_authority_grounding('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', lineage).
narrative_ontology:cs_interpretation_layer_present('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43').
narrative_ontology:cs_reading_relation('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', commerce_clause_text__originalist_narrow_reading, forecloses).
narrative_ontology:cs_reading_relation('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', commerce_clause_text__substantial_effects_limited_reading, influences).
narrative_ontology:cs_axiom('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', foundational, aggregate_market_effects_define_commerce).
narrative_ontology:cs_axiom_status(aggregate_market_effects_define_commerce, holdable).
narrative_ontology:cs_axiom_grounding('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', aggregate_market_effects_define_commerce, empirically_contingent).
narrative_ontology:cs_axiom('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', foundational, federal_uniformity_requires_plenary_commerce_power).
narrative_ontology:cs_axiom_status(federal_uniformity_requires_plenary_commerce_power, holdable).
narrative_ontology:cs_axiom_grounding('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', federal_uniformity_requires_plenary_commerce_power, instrumental).
narrative_ontology:cs_reference_frame('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', plenary_national_market_authority).
narrative_ontology:cs_drift_state('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', post_outer_limits_era, gap(practice_drift, minor, true)).
narrative_ontology:cs_created_at('e5e94e7b-5396-49d4-9cab-2ac9f5b9af43', '').
narrative_ontology:cs_kernel_id(commerce_clause_text__expansive_federal_reading, commerce_clause_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(commerce_clause_text__expansive_federal_reading, federal_congress_and_agencies).
narrative_ontology:constraint_beneficiary(commerce_clause_text__expansive_federal_reading, national_market_firms).
narrative_ontology:constraint_beneficiary(commerce_clause_text__expansive_federal_reading, workers_and_civil_rights_claimants).
narrative_ontology:constraint_victim(commerce_clause_text__expansive_federal_reading, state_governments).
narrative_ontology:constraint_victim(commerce_clause_text__expansive_federal_reading, intrastate_noncommercial_actors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Wields the aggregated commerce power over activity far beyond the movement of goods across state lines: labor standards, drug schedules, environmental rules, securities markets, discrimination in public accommodations. It chooses which intrastate classes to fold into national schemes and defends the aggregation principle in court. Exit from this constraint would mean giving up its own authority, so it never takes it; what it holds instead is arbitrage over how broadly it asserts scope in any given field.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, federal_congress_and_agencies, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(commerce_clause_text__expansive_federal_reading, federal_congress_and_agencies, beneficiary).

% Adjudicates where the commerce power stops, from Gibbons through Wickard, Heart of Atlanta, Lopez, Morrison, Raich, and NFIB. Its members are bound by text, the precedent line, and institutional legitimacy, so they cannot freely rewrite the boundary; but every case they accept is an agenda item they chose. From this seat the constraint looks like an obligation to draw lines that the aggregation logic keeps erasing.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, supreme_court_commerce_jurisprudence, agenda_setter,
    institutional, generational, constrained, national).

% Operate under one national rulebook instead of fifty: uniform disclosure, preemption of conflicting state rules, a single market for capital and goods. They do not administer the arrangement, but they collect the coordination benefit, and they can relocate operations or shift lobbying between levels of government to get the terms they prefer.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, national_market_firms, beneficiary,
    organized, biographical, mobile, national).

% Depend on federal labor standards, workplace safety rules, and antidiscrimination enforcement whose constitutional footing is the same commerce power. They collect real protection from the arrangement but do not run it, and they have little ability to exit the labor market or to fall back on a state-level alternative where states decline to regulate.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, workers_and_civil_rights_claimants, beneficiary,
    organized, biographical, constrained, national).

% Lose the power to regulate the health, safety, morals, and welfare of their own residents in any field the federal government occupies, and even wholly intrastate activity within their borders can be aggregated into federal jurisdiction. They cannot exit the Union; they litigate as parties or amici, occasionally win narrow exceptions, and otherwise administer federal programs across their territory. Their traditional police power is the thing most directly transferred.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, state_governments, payer,
    institutional, generational, constrained, regional).

% Grow food for their own table, cultivate for their own medical use, or keep a few animals: activity that never crosses a state line and involves no purchase or sale. Because their conduct is measured against a national market class, it becomes commerce for constitutional purposes; they face federal enforcement, criminal exposure, and the burden of proving their conduct noncommercial in a forum that has already aggregated it. Their exit is compliance (stop growing, stop treating) or litigation.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, intrastate_noncommercial_actors, payer,
    powerless, biographical, constrained, local).

% Are not parties when the commerce power's boundary is defined; their police power is delegated from the states and further bounded by federal occupation of the field. They would object that local land-use, public-health, and licensing choices are foreclosed without their being heard, but they can speak only through state litigation or through federal funding conditions.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, municipal_governments, excluded,
    organized, generational, constrained, local).

% Reconstruct the founding problem (Confederation-era commercial fragmentation), test whether it is still live, and trace how the aggregation principle moved from a market-integrity rationale to an all-purpose regulatory jurisdiction. They neither collect from nor pay the constraint, but their work is the main external corroboration of its genealogy.
narrative_ontology:constraint_stakeholder(commerce_clause_text__expansive_federal_reading, legal_historians_and_federalism_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(commerce_clause_text__expansive_federal_reading, federal_congress_and_agencies).
narrative_ontology:fixing_cost_class(commerce_clause_text__expansive_federal_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one regulatory scale for economic activity whose effects spill across state lines: costs can be governed at the level where they are felt, states cannot export the costs of their own policy choices onto neighbors, and producers face a single national rule rather than fifty. This is the standard market-integrity account of the Commerce Clause.
% TRANSFER_FUNCTION: Moves regulatory jurisdiction (and the revenue, rents, and compliance obligations attached to it) from state governments and local majorities to federal agencies and courts; downstream it converts local production burdens into national-scheme obligations, while delivering federal labor and civil-rights protection to workers and claimants.
% ABSENT_VOICES: Intrastate noncommercial actors appear as defendants rather than setters, and municipal governments are not parties to the interpretation at all. They would argue that aggregation makes wholly local conduct indistinguishable from commerce and that no administrable limit survives; their absence is what lets the reading present itself as pure coordination.
% DISAPPEARANCE_RATIONALE: If the expansive reading vanished overnight, federal labor, civil-rights, environmental, securities, and drug enforcement would lose their constitutional footing at once; states would re-occupy the field with divergent regimes and the regulated economy would face fifty rulebooks. Some activity would relocate to state capitals, but the rearrangement of the federal administrative state and of the national market would be immediate and large.
% FOUNDING_PROBLEM: Under the Articles of Confederation, states imposed their own tariffs and currency rules on one another and the national economy was fragmented by protectionist state legislation; the Commerce Clause was meant to give a single national rule for trade among the states.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians of the Confederation period, outside the beneficiary set, attest that the fragmentation problem was real. The federal government attests it is still live because markets remain interdependent; state attorneys general and originalist scholars attest it is long solved and that the doctrine now operates as a general federal police power. The parties who benefit are the only ones asserting the problem is still live.
narrative_ontology:disappearance_verdict(commerce_clause_text__expansive_federal_reading, world_rearranges).
narrative_ontology:founding_problem_status(commerce_clause_text__expansive_federal_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(commerce_clause_text__expansive_federal_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(commerce_clause_text__expansive_federal_reading, 'none', 1).
narrative_ontology:epsilon_provenance(commerce_clause_text__expansive_federal_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(commerce_clause_text__expansive_federal_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(commerce_clause_text__expansive_federal_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(commerce_clause_text__expansive_federal_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: real coordination gains coexist with a near-plenary authority transfer, and because the aggregation principle makes the interstate/intrastate line disappear, individuals bear federal regulation for conduct that is entirely local. It is not higher because the coordination function is genuine and the post-1995 outer limits are real; it is not lower because the transfer to the federal seat is substantial and the victim seats are structurally unable to exit. Suppression is 0.55: enforcement is judicial and administrative rather than violent, but the arrangement's persistence depends on courts rejecting the narrow reading and on preemption removing state-level alternatives. Theater is 0.42: the substantial-effects inquiry is often a legitimation ritual performed after Congress has already acted, though the underlying regulation is functional. Accessibility collapse is 0.62: preemption plus aggregation forecloses the state-level alternative in occupied fields, while the outer-limits doctrine keeps some exit open. Resistance is 0.55: federalism litigation, dissents, and state attorneys general exist and occasionally win. The measurement grid indexes 0â100 across roughly two centuries (0 â Gibbons, 100 â the present); all three series share the same six time points so no metric is sampled on a different grid.
 *
 * PERSPECTIVAL GAP:
 *   From the federal seat the arrangement is coordination it built and maintains. From the state seat it is a transfer of the police power. From the intrastate actor's seat it is coercion applied to conduct that is not commerce in any ordinary sense. From the firm's seat it is a service (uniformity). From the Court's seat it is an obligation to police a line that aggregation keeps erasing. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The federal government is the structural beneficiary (controls scope, collects authority, holds arbitrage over its own assertion) and sits near the beneficiary end. National market firms and workers/civil-rights claimants benefit without administering and sit low-to-mid. State governments pay with authority and cannot exit, so they sit near the target end despite institutional power. Intrastate noncommercial actors are powerless, local, and constrained: highest effective extraction. Municipal governments are excluded rather than coordinated. The scholars are analytical and neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was market integrity: prevent state protectionism and races to the bottom. Whether that problem is still live is exactly what the founding_problem_status 'contested' records. If the coordination function were wholly dead and only federal authority remained, the arrangement would read as snare or piton; if the coordination is genuine, it is rope-weighted. The tangled-rope classification keeps both facts visible at once: the labor and civil-rights beneficiaries are real, and the authority transfer to the federal seat is real. Mislabeling it as pure rope would hide the victims; mislabeling it as pure snare would hide the coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_commerce_clause,
    'Where is the disagreement between this expansive reading and its siblings located structurally?',
    'Compare the beneficiary/victim structure and the aggregation axiom across the three readings of kernel commerce_clause_text: this reading aggregates class effects and seats federal authority as primary beneficiary; originalist_narrow_reading confines commerce to border-crossing trade and instrumentalities; substantial_effects_limited_reading retains aggregation but adds jurisdictional nexus and non-pretextuality requirements.',
    'Adopting a sibling reading would invert the beneficiary/victim structure: state governments and intrastate noncommercial actors would move toward the beneficiary end while federal agencies became the constrained seat, and extractiveness across the federal regulatory domain would fall sharply.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location_commerce_clause, conceptual, 'Committer-structure record: this is the expansive_federal_reading of kernel commerce_clause_text, not the kernel itself.').

omega_variable(
    aggregation_limit_administrability,
    'Is there an administrable limit to the aggregation principle, or does any activity Congress chooses to regulate become commerce once it is classed with a national market?',
    'Track the post-Lopez exceptions (Lopez, Morrison, NFIB) against Raich and Wickard: whether a court can articulate a principled line that survives the next case.',
    'If no limit is administrable, the reading operates as a general federal police power and its extractive component dominates; if a limit holds, the tangled-rope balance is genuine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aggregation_limit_administrability, conceptual, 'Whether the aggregation principle admits a judicially administrable stopping point.').

omega_variable(
    coordination_versus_authority_capture,
    'Is federal primacy a genuine coordination solution for interstate externalities, or authority capture by the federal administrative state?',
    'Compare outcomes in fields where states ran divergent regimes against fields under uniform federal rule, and look for interstate externalities states could not internalize on their own.',
    'If coordination is genuine, the measured extraction is partly the price of coordination; if capture dominates, the arrangement is snare-weighted and the victims'' losses are pure transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_versus_authority_capture, conceptual, 'Whether the arrangement''s coordination function is genuine or a cover for authority transfer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(commerce_clause_text__expansive_federal_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, commerce_clause_text__expansive_federal_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(comm_tr_t20, commerce_clause_text__expansive_federal_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(comm_tr_t40, commerce_clause_text__expansive_federal_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(comm_tr_t60, commerce_clause_text__expansive_federal_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(comm_tr_t80, commerce_clause_text__expansive_federal_reading, theater_ratio, 80, 0.45).
narrative_ontology:measurement(comm_tr_t100, commerce_clause_text__expansive_federal_reading, theater_ratio, 100, 0.42).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, commerce_clause_text__expansive_federal_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(comm_be_t20, commerce_clause_text__expansive_federal_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(comm_be_t40, commerce_clause_text__expansive_federal_reading, base_extractiveness, 40, 0.5).
narrative_ontology:measurement(comm_be_t60, commerce_clause_text__expansive_federal_reading, base_extractiveness, 60, 0.62).
narrative_ontology:measurement(comm_be_t80, commerce_clause_text__expansive_federal_reading, base_extractiveness, 80, 0.64).
narrative_ontology:measurement(comm_be_t100, commerce_clause_text__expansive_federal_reading, base_extractiveness, 100, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t0, commerce_clause_text__expansive_federal_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(comm_su_t20, commerce_clause_text__expansive_federal_reading, suppression_requirement, 20, 0.35).
narrative_ontology:measurement(comm_su_t40, commerce_clause_text__expansive_federal_reading, suppression_requirement, 40, 0.45).
narrative_ontology:measurement(comm_su_t60, commerce_clause_text__expansive_federal_reading, suppression_requirement, 60, 0.58).
narrative_ontology:measurement(comm_su_t80, commerce_clause_text__expansive_federal_reading, suppression_requirement, 80, 0.6).
narrative_ontology:measurement(comm_su_t100, commerce_clause_text__expansive_federal_reading, suppression_requirement, 100, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(commerce_clause_text__expansive_federal_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(commerce_clause_text__expansive_federal_reading, commerce_clause_text__originalist_narrow_reading).
narrative_ontology:affects_constraint(commerce_clause_text__expansive_federal_reading, commerce_clause_text__substantial_effects_limited_reading).

% DUAL FORMULATION NOTE:
% The commerce_clause_text kernel is decomposed into three readings. This story is the expansive_federal_reading (aggregation of class effects; federal primacy). Siblings: originalist_narrow_reading (border-crossing trade and instrumentalities) and substantial_effects_limited_reading (aggregation with jurisdictional nexus and non-pretextuality). Each reading carries its own Îµ, beneficiary/victim structure, and seat divergence; they are linked rather than averaged into one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
