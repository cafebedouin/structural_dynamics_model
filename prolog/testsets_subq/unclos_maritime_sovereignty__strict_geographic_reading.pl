% ============================================================================
% CONSTRAINT STORY: unclos_maritime_sovereignty__strict_geographic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unclos_maritime_sovereignty__strict_geographic_reading, []).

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
 *   constraint_id: unclos_maritime_sovereignty__strict_geographic_reading
 *   human_readable: UNCLOS Natural-Formation Island Rule (strict geographic reading)
 *   domain: international law/maritime governance/geopolitical strategy
 *
 * SUMMARY:
 *   This constraint is the strict_geographic_reading of the
 *   unclos_maritime_sovereignty kernel: only naturally formed features above
 *   water at high tide are islands generating a territorial sea and an
 *   exclusive economic zone, and dredging, reclamation, or garrisoning cannot
 *   change a feature's legal status. The reading treats article 121 and
 *   article 60 as a bright line that makes jurisdiction predictable. It is
 *   contested by sibling readings that would let effective occupation or
 *   prolonged unchallenged administration mature into title. The authored
 *   metrics describe how the rule actually operates rather than the legal
 *   ideal: moderate extraction, moderate suppression, and substantial
 *   declaratory activity. Beneficiaries are the seats that gain open water
 *   (naval powers, non-claimant states, shipping); the payer is the
 *   expansionist coastal state that built features and now sees the
 *   surrounding zones legally erased. The claim and the metrics are authored
 *   independently; the engine decides the computed type.
 *
 * KEY AGENTS:
 *   - unclos_states_parties: agenda setter (institutional/constrained) - administers the treaty text collectively
 *   - annex_vii_tribunals: enforcing interpreter (institutional/analytical) - converts the text into awards without enforcement capacity
 *   - naval_powers: beneficiary (institutional/mobile) - gains navigable scope and strategic depth
 *   - non_claimant_states: beneficiary (institutional/constrained) - gains commons area and a limiting precedent
 *   - maritime_shipping_industry: beneficiary (organized/mobile) - gains transit corridors and lower routing cost
 *   - expansionist_coastal_states: primary payer (institutional/constrained) - bears the denial of constructed-feature zones
 *   - constructed_feature_crews: excluded (powerless/constrained) - their legal protection is decided without them
 *   - coastal_fishing_communities: excluded (powerless/constrained) - access determined by a classification they do not influence
 *   - international_law_scholars: analytical observer (analytical/analytical) - shapes the arguments without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unclos_maritime_sovereignty__strict_geographic_reading, 0.42).
domain_priors:suppression_score(unclos_maritime_sovereignty__strict_geographic_reading, 0.44).
domain_priors:theater_ratio(unclos_maritime_sovereignty__strict_geographic_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__strict_geographic_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__strict_geographic_reading, suppression_requirement, 0.44).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__strict_geographic_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__strict_geographic_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__strict_geographic_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unclos_maritime_sovereignty__strict_geographic_reading, tangled_rope).
narrative_ontology:human_readable(unclos_maritime_sovereignty__strict_geographic_reading, "UNCLOS Natural-Formation Island Rule (strict geographic reading)").
narrative_ontology:topic_domain(unclos_maritime_sovereignty__strict_geographic_reading, "international law/maritime governance/geopolitical strategy").

domain_priors:requires_active_enforcement(unclos_maritime_sovereignty__strict_geographic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unclos_maritime_sovereignty__strict_geographic_reading, 'b8a0623a-7037-4d75-b896-be6bbfa7a76d').
narrative_ontology:cs_kernel_codification('b8a0623a-7037-4d75-b896-be6bbfa7a76d', fixed_text).
narrative_ontology:cs_authority_grounding('b8a0623a-7037-4d75-b896-be6bbfa7a76d', practice).
narrative_ontology:cs_interpretation_layer_present('b8a0623a-7037-4d75-b896-be6bbfa7a76d').
narrative_ontology:cs_reading_relation('b8a0623a-7037-4d75-b896-be6bbfa7a76d', unclos_maritime_sovereignty__expansive_construction_reading, forecloses).
narrative_ontology:cs_reading_relation('b8a0623a-7037-4d75-b896-be6bbfa7a76d', unclos_maritime_sovereignty__hybrid_effective_control_reading, influences).
narrative_ontology:cs_axiom('b8a0623a-7037-4d75-b896-be6bbfa7a76d', foundational, natural_formation_required_for_island_status).
narrative_ontology:cs_axiom_status(natural_formation_required_for_island_status, holdable).
narrative_ontology:cs_axiom_grounding('b8a0623a-7037-4d75-b896-be6bbfa7a76d', natural_formation_required_for_island_status, conventional).
narrative_ontology:cs_axiom('b8a0623a-7037-4d75-b896-be6bbfa7a76d', secondary, artificial_structures_confer_only_safety_zones).
narrative_ontology:cs_axiom_status(artificial_structures_confer_only_safety_zones, holdable).
narrative_ontology:cs_axiom_grounding('b8a0623a-7037-4d75-b896-be6bbfa7a76d', artificial_structures_confer_only_safety_zones, conventional).
narrative_ontology:cs_reference_frame('b8a0623a-7037-4d75-b896-be6bbfa7a76d', natural_geography_determines_title).
narrative_ontology:cs_drift_state('b8a0623a-7037-4d75-b896-be6bbfa7a76d', post_reclamation_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b8a0623a-7037-4d75-b896-be6bbfa7a76d', '').
narrative_ontology:cs_kernel_id(unclos_maritime_sovereignty__strict_geographic_reading, unclos_maritime_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unclos_maritime_sovereignty__strict_geographic_reading, naval_powers).
narrative_ontology:constraint_beneficiary(unclos_maritime_sovereignty__strict_geographic_reading, non_claimant_states).
narrative_ontology:constraint_beneficiary(unclos_maritime_sovereignty__strict_geographic_reading, maritime_shipping_industry).
narrative_ontology:constraint_victim(unclos_maritime_sovereignty__strict_geographic_reading, expansionist_coastal_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The states bound by the convention text. They write the rule in treaty language, administer it through conferences and the Commission on the Limits of the Continental Shelf, and decide whether to accept or ignore tribunal outcomes. They cannot leave the regime without giving up a large package of navigation and resource rights, and amendment requires consensus among states whose interests point in opposite directions.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, unclos_states_parties, agenda_setter,
    institutional, civilizational, constrained, global).

% Arbitral panels and the International Tribunal for the Law of the Sea decide disputes over features. They read article 121 and article 60, weigh geological evidence, and issue awards that classify a feature as an island, a rock, or an installation. Their authority rests on party consent and on states' willingness to comply; they command no ships and own no enforcement capacity.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, annex_vii_tribunals, agenda_setter,
    institutional, generational, analytical, global).

% States that operate warships and aircraft across the ocean. Under the strict rule they may transit waters that a constructing state would otherwise close as territorial sea or EEZ. They conduct freedom-of-navigation operations to contest overbroad claims, gaining strategic mobility and training grounds; they do not administer the legal rule, but they are its most visible user.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, naval_powers, beneficiary,
    institutional, generational, mobile, global).

% States without competing claims in the disputed waters, including landlocked and distant-water states. They gain larger commons for fishing, shipping, cable laying, and research, and a precedent that limits any coastal state's ability to manufacture entitlements. They are bound by the regime and cannot opt out, but its narrow reading serves them.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, non_claimant_states, beneficiary,
    institutional, generational, constrained, global).

% Commercial carriers, insurers, and cable operators moving goods and data through the disputed waters. Narrow territorial seas mean wider transit corridors and lower routing and insurance costs; broad claims create permit requirements, choke points, and enforcement encounters. Individual vessels can reroute, but the industry plans against jurisdiction that may shift over decades.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, maritime_shipping_industry, beneficiary,
    organized, biographical, mobile, global).

% States that dredged, reclaimed, and garrisoned reefs to create above-water features and claimed the surrounding waters. Under the strict rule the construction produces installations with a 500-metre safety zone, not islands, so the claimed territorial sea and EEZ collapse. They carry the sunk cost of construction and the loss of expected fisheries, hydrocarbons, and strategic depth; abandoning the features would be politically costly, so they stay and contest the rule.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, expansionist_coastal_states, payer,
    institutional, generational, constrained, regional).

% Coast guard, military, and construction personnel stationed on the features. Their legal protection depends on the feature's classification: as an installation they sit inside a small safety zone rather than a defended territorial sea. They have no seat in the tribunals that decide that classification and are represented only by the state that deployed them.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, constructed_feature_crews, excluded,
    powerless, biographical, constrained, local).

% Small-scale fishers whose grounds lie in the disputed waters. Whether the water is another state's EEZ or high seas determines who may fish and who is boarded. They are represented in negotiations only through their governments and would object that the legal classification decides their access without their being heard.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, coastal_fishing_communities, excluded,
    powerless, biographical, constrained, regional).

% Academics and practitioners who read the awards, treaty text, and state practice and argue over whether article 121 is a clear geographic rule or an invitation to effective-control reasoning. They neither collect nor pay, but their readings shape which arguments tribunals and states take seriously.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__strict_geographic_reading, international_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unclos_maritime_sovereignty__strict_geographic_reading, diffuse).
narrative_ontology:fixing_cost_class(unclos_maritime_sovereignty__strict_geographic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Gives every mariner, fisher, cable operator, and naval officer a single predictable rule for where a coastal state's jurisdiction begins: a feature that is above water at high tide by natural formation, or nothing. Without such a line each feature would be negotiated ad hoc, and states would race to construct first and argue later.
% TRANSFER_FUNCTION: Moves jurisdiction over ocean space: it takes potential territorial sea, EEZ, and shelf rights away from states that construct or occupy features and leaves the space as high seas or as the entitlement of natural coastlines. It also moves the sunk cost of construction onto the constructing state while distributing the benefit of open water across navigation, shipping, and non-claimant states.
% ABSENT_VOICES: Crews stationed on constructed features have no seat in the tribunals or treaty conferences that decide whether their platform is an island or an installation; fishing communities whose access depends on where the line falls are represented only through their states. They would object that the legal category decides their safety and livelihood while they are never heard.
% DISAPPEARANCE_RATIONALE: If the rule vanished overnight, states with constructed features would immediately claim territorial seas and EEZs around them, several bilateral boundaries would shift, shipping lanes and naval transit would require permission, and a construction race across every reef and low-tide elevation would follow. The stakeholders named here would reorganize around the new claims within months.
% FOUNDING_PROBLEM: Post-war unilateral claims over adjacent waters produced overlapping jurisdiction, seizures of fishing vessels, and confrontation over seabed resources; states needed a common definition of which features generate which zones so that a state's jurisdiction could be predicted and bounded.
% FOUNDING_PROBLEM_CORROBORATION: Tribunals (the 2016 Annex VII award, ITLOS cases) and the continuing disputes in the South and East China Seas attest that the boundary problem is live; freedom-of-navigation operations and continued construction by claimant states corroborate it from outside the benefiting parties, as do hydrographic and scholarly surveys of the features.
narrative_ontology:disappearance_verdict(unclos_maritime_sovereignty__strict_geographic_reading, world_rearranges).
narrative_ontology:founding_problem_status(unclos_maritime_sovereignty__strict_geographic_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unclos_maritime_sovereignty__strict_geographic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unclos_maritime_sovereignty__strict_geographic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unclos_maritime_sovereignty__strict_geographic_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unclos_maritime_sovereignty__strict_geographic_reading_tests).
:- end_tests(unclos_maritime_sovereignty__strict_geographic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.42: the rule denies a constructing state the territorial sea and EEZ it would otherwise claim, but it also coordinates navigation and fishing for everyone, so the extraction is real without being total. Suppression 0.44: enforcement is legal and diplomatic (non-recognition, awards, protests, freedom-of-navigation operations), not physical, and states build anyway. Theater 0.48: a large share of activity is declaratory (note verbales, statements, awards that are not implemented), while the functional core still changes financing, insurance, and boundary outcomes. Accessibility collapse 0.40: alternatives survive (negotiation, joint development, historic title, basepoints from low-tide elevations within 12 nm, physical control). Resistance 0.55: expansionist states contest the rule, and critics contest it from the other side. The measurement grid is shared by all three tracked metrics at every time point; early points represent the codification era and late points the post-reclamation era. The claim of tangled rope records a genuine coordination function combined with asymmetric distribution, not the reading's self-description as pure coordination.
 *
 * PERSPECTIVAL GAP:
 *   From the states-parties and tribunal seats the rule is a coordination standard that bounds jurisdiction. From the expansionist state seat the same structure is a denial: sunk construction cost, lost resources, and a legal category that reduces its presence to a safety zone. From the naval seat it is a subsidy: water that would otherwise be another state's territorial sea remains navigable. The crews on the features sit at the sharp end of the classification with no voice in it. The engine computes these differences from role, power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the constraint preserves open water or lowers transit cost: naval_powers (mobile exit, near the beneficiary end), non_claimant_states (constrained but benefiting, low-to-moderate d), maritime_shipping_industry (mobile, low d). The victim is expansionist_coastal_states, which bears the denial of the zones with constrained exit (near the target end). Tribunals and scholars neither collect nor pay and sit at the analytical end. No override is needed: the beneficiary and victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The rule's mandate has not outlived its function: cheaper construction raises the value of a clear line. But enforcement is thin enough that a reader of declarations alone could mistake the regime for pure theater. The authored data resist that: awards, non-recognition, and the diplomatic and insurance costs they impose produce real effects, and the beneficiary seats actively use the rule. Classifying it as tangled rope rather than piton keeps the live coordination and the asymmetric distribution together, while theater 0.48 records how much of the activity is performative.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_formation_boundary,
    'How much of a claimed feature''s above-high-tide status is natural rock or coral rather than dredged or reclaimed material?',
    'Independent bathymetric and geological survey of the feature, cross-checked against the Commission on the Limits of the Continental Shelf record and pre-construction imagery.',
    'If the feature is substantially artificial the strict reading denies island status outright and the constructing state''s loss is total; if it is natural but a rock, article 121(3) still denies an EEZ. The size of the victim seat and the measured extraction change with the answer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_formation_boundary, empirical, 'Whether a feature''s island status rests on natural formation or on reclamation.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the kernel''s readings located: in the definition of an island, or in whether duration of effective control can mature into title?',
    'Compare this story with the expansive_construction_reading and hybrid_effective_control_reading constraints and the awards each cites; the structural delta is visible in their beneficiary and victim sets and exit options.',
    'If the disagreement is about maturation, this reading''s suppression falls whenever estoppel or acquiescence is accepted; if it is about the definition of an island, the metrics are stable regardless of how long a feature is administered.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locating the kernel disagreement across this reading''s siblings.').

omega_variable(
    effective_control_estoppel,
    'Can prolonged unchallenged administration of a constructed feature estop other states from contesting its status?',
    'Case law on acquiescence and estoppel in boundary disputes, applied to constructed features, plus state practice after the 2016 award.',
    'If estoppel applies, the expansionist state''s loss is partly reversed and the strict reading operates more like a hybrid; if it does not, the strict reading is the operative rule and the victim seat bears the full denial.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(effective_control_estoppel, empirical, 'Whether time and acquiescence can cure a constructed feature''s legal deficiency.').

omega_variable(
    suppression_mechanism,
    'Is the constraint''s suppression normative (non-recognition, legal proceedings) or material (coast guard and naval enforcement)?',
    'Observe whether states comply with awards absent physical enforcement, and whether non-recognition alone changes financing, insurance, and construction behavior.',
    'If material enforcement does the work, effective suppression is higher than the authored scalar and the constraint sits nearer snare; if normative, it is a coordination rule whose extraction is bounded by consent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Normative versus material suppression mechanism.').

omega_variable(
    geographic_endowment_fairness,
    'Is allocating maritime space by natural geography a neutral coordination baseline or an entrenched advantage for naturally endowed states?',
    'Normative argument about distributive justice in ocean space; not resolvable by measurement.',
    'If the allocation is judged extractive, the beneficiary set expands to naturally endowed coastal states and the claimed type shifts toward a more extractive classification; if it is judged neutral, the current beneficiary set stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(geographic_endowment_fairness, preference, 'Whether geography-based allocation is neutral or extractive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unclos_maritime_sovereignty__strict_geographic_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(uncl_tr_t0, unclos_maritime_sovereignty__strict_geographic_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(uncl_tr_t6, unclos_maritime_sovereignty__strict_geographic_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(uncl_tr_t12, unclos_maritime_sovereignty__strict_geographic_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(uncl_tr_t18, unclos_maritime_sovereignty__strict_geographic_reading, theater_ratio, 18, 0.38).
narrative_ontology:measurement(uncl_tr_t24, unclos_maritime_sovereignty__strict_geographic_reading, theater_ratio, 24, 0.43).
narrative_ontology:measurement(uncl_tr_t30, unclos_maritime_sovereignty__strict_geographic_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(uncl_be_t0, unclos_maritime_sovereignty__strict_geographic_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(uncl_be_t6, unclos_maritime_sovereignty__strict_geographic_reading, base_extractiveness, 6, 0.29).
narrative_ontology:measurement(uncl_be_t12, unclos_maritime_sovereignty__strict_geographic_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(uncl_be_t18, unclos_maritime_sovereignty__strict_geographic_reading, base_extractiveness, 18, 0.36).
narrative_ontology:measurement(uncl_be_t24, unclos_maritime_sovereignty__strict_geographic_reading, base_extractiveness, 24, 0.39).
narrative_ontology:measurement(uncl_be_t30, unclos_maritime_sovereignty__strict_geographic_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(uncl_su_t0, unclos_maritime_sovereignty__strict_geographic_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(uncl_su_t6, unclos_maritime_sovereignty__strict_geographic_reading, suppression_requirement, 6, 0.23).
narrative_ontology:measurement(uncl_su_t12, unclos_maritime_sovereignty__strict_geographic_reading, suppression_requirement, 12, 0.29).
narrative_ontology:measurement(uncl_su_t18, unclos_maritime_sovereignty__strict_geographic_reading, suppression_requirement, 18, 0.34).
narrative_ontology:measurement(uncl_su_t24, unclos_maritime_sovereignty__strict_geographic_reading, suppression_requirement, 24, 0.39).
narrative_ontology:measurement(uncl_su_t30, unclos_maritime_sovereignty__strict_geographic_reading, suppression_requirement, 30, 0.44).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unclos_maritime_sovereignty__strict_geographic_reading, resource_allocation).
narrative_ontology:affects_constraint(unclos_maritime_sovereignty__strict_geographic_reading, unclos_maritime_sovereignty__expansive_construction_reading).
narrative_ontology:affects_constraint(unclos_maritime_sovereignty__strict_geographic_reading, unclos_maritime_sovereignty__hybrid_effective_control_reading).

% DUAL FORMULATION NOTE:
% The three readings share one kernel text but emit structurally different constraints: the strict reading denies any legal effect to construction, the expansive reading lets occupation and administration generate de facto waters, and the hybrid reading grants safety zones while leaving a maturation path open. Their epsilon values differ because the referent arrangement is assessed from different legal premises; they are linked as a family rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
