% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__categorical_takings_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__categorical_takings_reading, []).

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
 *   constraint_id: takings_clause_boundary__categorical_takings_reading
 *   human_readable: Takings Clause Boundary (Categorical Takings Reading)
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   The Takings Clause is a contested kernel: 'nor shall private property be
 *   taken for public use, without just compensation' fixes a text but not a
 *   boundary. This story is the categorical reading. Permanent physical
 *   occupations and total elimination of value are per se takings (Loretto,
 *   Lucas), while everything else runs through Penn Central's multi-factor
 *   balancing. The reading's appeal is determinacy where the stakes are most
 *   extreme and flexibility where regulation is ordinary. Its cost is that
 *   almost every owner lives in the middle band, where balancing rarely
 *   produces compensation and the poles are defined narrowly enough (parcel
 *   as a whole, background principles, standing) that few owners reach them.
 *   The interval maps roughly a century of doctrine from the Pennsylvania
 *   Coal era to the post-Cedar Point present onto 0-50.
 *
 * KEY AGENTS:
 *   - median_regulated_owner: primary target (moderate/constrained) - bears the uncompensated middle-band loss
 *   - low_income_owner_communities: target (powerless/trapped) - highest exposure, least capacity to claim
 *   - renters_and_displaced_tenants: excluded (powerless/trapped) - hold no compensable interest and no seat
 *   - state_and_local_regulators: primary beneficiary and administrator (institutional/arbitrage) - capture value without payment below the per se thresholds
 *   - takings_adjudicators: agenda setter (institutional/constrained) - define the parcel, the background principles, and whether the poles are reachable
 *   - pole_claimant_owners: beneficiary at the poles (moderate/constrained) - collect categorical compensation but must establish the threshold
 *   - condemnation_and_land_use_bar: beneficiary (moderate/mobile) - fees accrue from the complexity the doctrine sustains
 *   - takings_empirical_scholars: analytical observer (analytical/analytical) - measure what the doctrine actually does
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__categorical_takings_reading, 0.55).
domain_priors:suppression_score(takings_clause_boundary__categorical_takings_reading, 0.62).
domain_priors:theater_ratio(takings_clause_boundary__categorical_takings_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__categorical_takings_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(takings_clause_boundary__categorical_takings_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(takings_clause_boundary__categorical_takings_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__categorical_takings_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(takings_clause_boundary__categorical_takings_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__categorical_takings_reading, tangled_rope).
narrative_ontology:human_readable(takings_clause_boundary__categorical_takings_reading, "Takings Clause Boundary (Categorical Takings Reading)").
narrative_ontology:topic_domain(takings_clause_boundary__categorical_takings_reading, "constitutional_law/property_rights").

domain_priors:requires_active_enforcement(takings_clause_boundary__categorical_takings_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__categorical_takings_reading, 'eb54f52a-0de9-46e4-af21-833c061e465b').
narrative_ontology:cs_kernel_codification('eb54f52a-0de9-46e4-af21-833c061e465b', fixed_text).
narrative_ontology:cs_authority_grounding('eb54f52a-0de9-46e4-af21-833c061e465b', lineage).
narrative_ontology:cs_interpretation_layer_present('eb54f52a-0de9-46e4-af21-833c061e465b').
narrative_ontology:cs_reading_relation('eb54f52a-0de9-46e4-af21-833c061e465b', takings_clause_boundary__physical_appropriation_reading, forecloses).
narrative_ontology:cs_reading_relation('eb54f52a-0de9-46e4-af21-833c061e465b', takings_clause_boundary__regulatory_takings_reading, coexists_with).
narrative_ontology:cs_axiom('eb54f52a-0de9-46e4-af21-833c061e465b', foundational, permanent_occupation_is_categorical_even_when_value_is_small).
narrative_ontology:cs_axiom_status(permanent_occupation_is_categorical_even_when_value_is_small, holdable).
narrative_ontology:cs_axiom_grounding('eb54f52a-0de9-46e4-af21-833c061e465b', permanent_occupation_is_categorical_even_when_value_is_small, deontological).
narrative_ontology:cs_axiom('eb54f52a-0de9-46e4-af21-833c061e465b', foundational, total_deprivation_is_categorical_regardless_of_public_purpose).
narrative_ontology:cs_axiom_status(total_deprivation_is_categorical_regardless_of_public_purpose, holdable).
narrative_ontology:cs_axiom_grounding('eb54f52a-0de9-46e4-af21-833c061e465b', total_deprivation_is_categorical_regardless_of_public_purpose, deontological).
narrative_ontology:cs_axiom('eb54f52a-0de9-46e4-af21-833c061e465b', secondary, residual_regulations_are_judged_by_contextual_balancing).
narrative_ontology:cs_axiom_status(residual_regulations_are_judged_by_contextual_balancing, holdable).
narrative_ontology:cs_axiom_grounding('eb54f52a-0de9-46e4-af21-833c061e465b', residual_regulations_are_judged_by_contextual_balancing, instrumental).
narrative_ontology:cs_reference_frame('eb54f52a-0de9-46e4-af21-833c061e465b', categorical_floors_with_contextual_middle).
narrative_ontology:cs_drift_state('eb54f52a-0de9-46e4-af21-833c061e465b', contemporary_post_cedar_point, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('eb54f52a-0de9-46e4-af21-833c061e465b', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__categorical_takings_reading, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__categorical_takings_reading, state_and_local_regulators).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__categorical_takings_reading, condemnation_and_land_use_bar).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__categorical_takings_reading, pole_claimant_owners).
narrative_ontology:constraint_victim(takings_clause_boundary__categorical_takings_reading, median_regulated_owner).
narrative_ontology:constraint_victim(takings_clause_boundary__categorical_takings_reading, low_income_owner_communities).
narrative_ontology:constraint_vindicates(takings_clause_boundary__categorical_takings_reading, physical_occupation_as_core_property_incident).
narrative_ontology:constraint_vindicates(takings_clause_boundary__categorical_takings_reading, regulatory_flexibility_as_constitutional_value).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns a home, farm, or small parcel subject to a wetland, zoning, or environmental restriction that removes a large share of market value. Because the loss is neither a permanent physical occupation nor a total wipeout, the claim is decided by balancing, where investment-backed expectations are weighed against regulations the owner already knew existed. Litigating costs years and tens of thousands of dollars; most owners absorb the loss and never file.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, median_regulated_owner, payer,
    moderate, biographical, constrained, national).

% Hold property in neighborhoods where the parcel-as-a-whole denominator and the background-principles exception are resolved against them, and whose land is often the site of redevelopment, downzoning, or environmental restriction. They have the least capacity to fund a claim and the most exposure to uncompensated loss; when they receive relief it tends to come through political channels rather than litigation.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, low_income_owner_communities, payer,
    powerless, generational, trapped, local).

% Occupy the property that regulation or redevelopment controls but hold no compensable property interest, so they are not parties to takings litigation at all. Their rent, displacement, and access to shelter are settled by a doctrine that hears only owners. They would object that protection is distributed by title rather than by exposure, but they have no seat from which to say it.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, renters_and_displaced_tenants, excluded,
    powerless, biographical, trapped, local).

% Zone, permit, and restrict land for flooding, housing supply, environmental harm, and public safety. Under this reading they owe nothing unless a restriction permanently occupies the property or eliminates all value, so they can calibrate restrictions to sit below the per se thresholds while still capturing most of the value. Their programmatic reach and budget depend on the middle band staying uncompensated; when a pole is genuinely reached they tend to settle rather than litigate.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, state_and_local_regulators, agenda_setter,
    institutional, generational, arbitrage, regional).

% Apply the per se rules at the poles and the balancing test in between. They are bound by precedent they themselves authored, and their institutional legitimacy depends on the boundary appearing principled rather than budgetary. They define the parcel, decide which background principles inhere in title, and control whether the poles are reachable at all; each decision re-prices what every regulator and lower court expects to pay.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, takings_adjudicators, agenda_setter,
    institutional, generational, constrained, national).

% Attorneys, appraisers, and expert witnesses who litigate takings claims on both sides. Their fees accrue whatever the outcome, and the indeterminacy of the balancing test is the source of the work. They have no stake in a determinate rule: bright lines would shrink the docket, while a fuzzy middle sustains it.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, condemnation_and_land_use_bar, beneficiary,
    moderate, biographical, mobile, national).

% Owners who suffer a permanent physical occupation or a total wipeout and therefore receive categorical compensation. They collect the protection without administering it, but must first establish that the loss is total or occupies the parcel as a whole, which is where most such claims fail. Their protection is real and narrow.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, pole_claimant_owners, beneficiary,
    moderate, biographical, constrained, local).

% Code decided cases to measure owner win rates across the per se and balancing tracks. They take no side in litigation but produce the only systematic evidence about whether the poles are reachable and whether the middle is a graveyard; their findings re-enter the doctrine as arguments about what the boundary actually does.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__categorical_takings_reading, takings_empirical_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(takings_clause_boundary__categorical_takings_reading, state_and_local_regulators).
narrative_ontology:fixing_cost_class(takings_clause_boundary__categorical_takings_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles a genuine collective-action problem: how a legal system can secure property against public expropriation while preserving the capacity to govern. Without a boundary, either every regulation is compensable (fiscal paralysis) or none is (expropriation by regulation). The categorical reading handles the extremes with per se rules and delegates the remainder to a balancing inquiry designed to preserve regulatory flexibility.
% TRANSFER_FUNCTION: Moves value from owners of regulated property to the public and to the regulating agencies that capture it unpaid in the middle band; moves compensation from the fisc to the narrow class of owners who can establish a pole; moves litigation fees from both sides to the bar.
% ABSENT_VOICES: Renters and displaced tenants are absent by design: the doctrine recognizes only compensable property interests and they hold none. Also absent are owners too poor to litigate, future generations who inherit the environmental consequences of under-regulation, and the ecological beneficiaries of restriction who never appear as parties. Their objections would go to the distributional basis of the protection rather than to any single outcome.
% DISAPPEARANCE_RATIONALE: If the boundary vanished overnight, every land-use restriction would become either uncompensable in perpetuity or compensable by default, depending on which way the doctrine vanished. Municipal insurance, permitting, housing supply, environmental protection, and property valuation all price the current rule. The regulatory state and the property market are calibrated to it; neither would be unchanged.
% FOUNDING_PROBLEM: Reconciling the Fifth Amendment's protection of private property with the government's power to govern for the general welfare, when most regulation reduces property value and only some reductions ought to require compensation.
% FOUNDING_PROBLEM_CORROBORATION: The Supreme Court's repeated reformulations (Penn Central, Loretto, Lucas, Murr, Cedar Point) attest the problem from the adjudicating seat; state courts applying parallel state constitutional provisions, the property-rights and environmental law bars, and the flow of claims from both owners and regulators attest it from outside. Both the regulators who benefit from flexibility and the owners who bear the loss agree the problem is real while disputing its answer, and that shared agreement is corroboration that it is not manufactured by either beneficiary set.
narrative_ontology:disappearance_verdict(takings_clause_boundary__categorical_takings_reading, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__categorical_takings_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__categorical_takings_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(takings_clause_boundary__categorical_takings_reading, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__categorical_takings_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__categorical_takings_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(takings_clause_boundary__categorical_takings_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(takings_clause_boundary__categorical_takings_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement as it operates, not for the ideal the reading promises. extractiveness 0.55: in the middle band the owner loses substantial value with no payment, and that band contains nearly all regulated property; the per se rules at the poles genuinely pay, which keeps E from going higher. suppression 0.62: the alternative to accepting a restriction is years of litigation against a government defendant with superior resources, under standards set by the institution that benefits from them being hard to satisfy. theater_ratio 0.42: the balancing inquiry performs deliberation while producing near-uniform denial, but the per se rules are not theater and pole payments are real, so the ratio is moderate rather than dominant. accessibility_collapse 0.52 and resistance 0.55: state constitutional provisions, legislative compensation statutes, and political channels remain available, and property-rights advocacy actively contests the doctrine, so neither measure is extreme. Claim and metrics are independent: tangled_rope is claimed from the structure (genuine coordination plus asymmetric capture), not from tuning the numbers. Temporal series run on one shared six-point grid. Base extractiveness begins at 0.42 when the regulatory state was small, rises through the mid-century expansion of land-use control (0.52 by the urban-renewal era), peaks provisionally as Penn Central codified balancing (0.54), dips to 0.52 in the Loretto/Lucas decade when the poles were strengthened, and returns to 0.55 as the poles were narrowed by parcel definition and standing. Theater rises monotonically because balancing's share of the doctrine's work has grown relative to the per se rules. Suppression rises because both the administrative state's enforcement capacity and the cost of challenging it grew; that series is authored because enforcement capacity is the dynamic traced here, not as a restatement of the scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the adjudicating and regulating seats the arrangement reads as a working constitutional settlement: extreme cases handled categorically, ordinary cases contextually, government able to act without accounting for every value change. From the median owner's seat the same structure reads as a transfer with a lottery attached: the poles are advertised but rarely reached, and the balancing test weighs factors the owner does not control. From the renter's seat, outside the doctrine entirely, it reads as a property-holder's charter that does not notice them. The engine computes these per-seat divergences from power and exit data; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   state_and_local_regulators sit near the beneficiary end: they administer the restriction, retain the value it captures, and have arbitrage-grade room to calibrate restrictions below the per se thresholds. condemnation_and_land_use_bar is a derived beneficiary: it collects fees from both sides, and its work volume is proportional to the doctrine's indeterminacy, so it benefits from the middle band staying contestable. pole_claimant_owners benefit conditionally: they collect compensation if they establish a pole, and their exit is constrained by the threshold conditions. median_regulated_owner and low_income_owner_communities are the target seats: they bear the value loss, face constrained or trapped exits, and pay the litigation cost. renters_and_displaced_tenants are excluded rather than targeted - the doctrine does not reach them at all, a different structural position from being extracted from. takings_adjudicators are agenda setters with constrained exit: bound by their own precedent, but controlling the definitions that determine whether anyone reaches a pole.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is rope (genuine coordination, symmetric), tangled_rope (coordination plus asymmetric extraction), or a piton drifting toward theater. It is not rope: the value retained by the regulating seats is not returned to owners as coordination benefit, and the per se protection reaches a narrow class. It is not snare: the coordination function is real and the poles are real payments, not cover. It is tangled_rope with partial piton drift - theater_ratio 0.42 is well below the point where the balancing inquiry would be purely performative, but the founding problem is live while the distribution of protection has shifted. The penn_central_factor_indeterminacy omega is the pivot: if the factors prove post hoc, the theater ratio rises and the middle band moves toward piton; if they have content, the tangled_rope claim is strengthened.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Is the categorical_takings_reading the correct reading of the takings_clause_boundary kernel, or does the kernel resolve into the physical_appropriation_reading or the regulatory_takings_reading?',
    'Compare compensation outcomes predicted under each reading against a coded corpus of decided cases and against state constitutional regimes that adopt one reading over another.',
    'Under the physical reading the middle band leaves the constraint entirely and E collapses onto the pole cases; under the regulatory reading the per se poles dissolve into an unbounded balancing inquiry and E rises for every owner subject to any value diminution. This file''s classification is specific to the categorical reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Which reading of the takings-clause kernel is structurally correct.').

omega_variable(
    penn_central_factor_indeterminacy,
    'Are the Penn Central factors operational criteria with independent content, or ex post rationalizations of an outcome already fixed by the owner''s inability to establish a pole?',
    'Systematic coding of decided cases with factor values assigned blind to outcome; comparison of owner win rates across state regimes that weight the factors differently.',
    'If the factors are post hoc, effective extraction from the median owner is higher than the doctrine''s self-description implies and the theater_ratio should be revised upward; if they have content, the middle band is a genuine though costly inquiry.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(penn_central_factor_indeterminacy, empirical, 'Whether the balancing factors do independent work or rationalize denial.').

omega_variable(
    per_se_threshold_reachability,
    'How reachable are the per se poles in practice, given the parcel-as-a-whole denominator, the background-principles exception, and standing requirements?',
    'Measure the rate at which owners alleging total deprivation or physical occupation clear the threshold conditions; vary the parcel definition and observe the effect on outcomes.',
    'If the poles are effectively unreachable for most owners, the categorical reading operates in practice as the regulatory reading with a rhetorical floor, and the extraction measured for the median owner is the dominant fact rather than the per se protection.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(per_se_threshold_reachability, empirical, 'Whether the bright lines are real protection or symbolic floors.').

omega_variable(
    distributional_incidence_middle_band,
    'Does the uncompensated middle band fall disproportionately on low-income, minority, and otherwise less-litigious owners?',
    'Link cadastral and demographic data to regulatory restriction records and to filing rates in takings litigation.',
    'If incidence is regressive, the beneficiary/victim structure is sharper than aggregate E shows and the directionality of the powerless seat moves toward the full-target end; if incidence is diffuse, the extraction is better described as spread across all owners.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(distributional_incidence_middle_band, empirical, 'Whether uncompensated regulation is regressively distributed.').

omega_variable(
    bright_line_expectation_effect,
    'Do the per se rules actually stabilize owner expectations, or do they anchor owners to a pole they will almost never reach, converting ordinary middle-band regulation into perceived betrayal?',
    'Survey and behavioral data on owner expectations before and after categorical decisions; compare investment behavior in jurisdictions with and without strong per se rules.',
    'If the per se rules inflate rather than settle expectations, the coordination function claimed for the poles is smaller than the reading asserts and the resistance measure should rise; if they genuinely stabilize, the reading''s coordination story is corroborated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(bright_line_expectation_effect, empirical, 'Whether categorical rules stabilize or inflate owner expectations.').

omega_variable(
    kernel_framing_text_vs_practice,
    'Is the kernel the constitutional text''s settled meaning, or the compensation practice that has grown around it?',
    'Compare classifications produced when the constraint is modeled as an interpretive commitment to the Fifth Amendment text against those produced when it is modeled as the institutional compensation practice of courts and legislatures.',
    'If practice is the kernel, authority_grounding moves from lineage toward practice and the interpretation layer becomes the substance rather than an adjunct; the drift state would then be read against the practice''s reference frame rather than the text''s.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_text_vs_practice, conceptual, 'Text-meaning versus institutional-practice framing of the same kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__categorical_takings_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__categorical_takings_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__categorical_takings_reading, theater_ratio, 10, 0.16).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__categorical_takings_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__categorical_takings_reading, theater_ratio, 30, 0.32).
narrative_ontology:measurement(taki_tr_t40, takings_clause_boundary__categorical_takings_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__categorical_takings_reading, theater_ratio, 50, 0.42).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__categorical_takings_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__categorical_takings_reading, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__categorical_takings_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__categorical_takings_reading, base_extractiveness, 30, 0.54).
narrative_ontology:measurement(taki_be_t40, takings_clause_boundary__categorical_takings_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__categorical_takings_reading, base_extractiveness, 50, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__categorical_takings_reading, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(taki_su_t10, takings_clause_boundary__categorical_takings_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(taki_su_t20, takings_clause_boundary__categorical_takings_reading, suppression_requirement, 20, 0.47).
narrative_ontology:measurement(taki_su_t30, takings_clause_boundary__categorical_takings_reading, suppression_requirement, 30, 0.54).
narrative_ontology:measurement(taki_su_t40, takings_clause_boundary__categorical_takings_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(taki_su_t50, takings_clause_boundary__categorical_takings_reading, suppression_requirement, 50, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(takings_clause_boundary__categorical_takings_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(takings_clause_boundary__categorical_takings_reading, takings_clause_boundary__physical_appropriation_reading).
narrative_ontology:affects_constraint(takings_clause_boundary__categorical_takings_reading, takings_clause_boundary__regulatory_takings_reading).

% DUAL FORMULATION NOTE:
% The takings_clause_boundary kernel decomposes into three readings of one text. This story is the categorical reading; its siblings are the physical_appropriation_reading (which would remove the middle band from the constraint) and the regulatory_takings_reading (which would dissolve the per se poles into unbounded balancing). They are linked because a decision in one shifts the legitimacy conditions of the others: a narrow physical reading raises pressure on the categorical floors, and an expansive regulatory reading lowers the value of the categorical exceptions. They share a referent and a text, not an E.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
