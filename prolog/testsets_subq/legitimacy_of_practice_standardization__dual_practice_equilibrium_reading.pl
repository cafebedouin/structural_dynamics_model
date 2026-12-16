% ============================================================================
% CONSTRAINT STORY: legitimacy_of_practice_standardization__dual_practice_equilibrium_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, []).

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
 *   constraint_id: legitimacy_of_practice_standardization__dual_practice_equilibrium_reading
 *   human_readable: Domain-Partitioned Legitimacy of Practice Standardization (Dual-Practice Equilibrium)
 *   domain: political/institutional
 *
 * SUMMARY:
 *   A modernizing state adopts an official calendar, civil registry, tax
 *   year, school terms, and public-conduct rules while festivals, rites of
 *   passage, household dress, and agricultural timing remain under
 *   traditional authorities. The expected structural result is a permanent
 *   bifurcation rather than a transition: official dates for taxes and
 *   bureaucracy alongside the ritual cycle for festivals and planting, formal
 *   dress for office alongside ritual dress at home, with no expectation of
 *   convergence. This story instantiates the dual-practice equilibrium
 *   reading: legitimacy is partitioned by domain, and compliance in each
 *   domain is strategic rather than internalized. The standing arrangement
 *   under assessment is the partition itself; the metrics describe how it
 *   operates, not how a unified alternative would.
 *
 * KEY AGENTS:
 *   - state_administrative_apparatus: agenda setter (institutional/constrained) â administers the official standard and depends on the ritual domain staying private
 *   - modernizing_state_elite: beneficiary (powerful/mobile) â draws legitimacy from modernization without paying its dual cost
 *   - foreign_trading_partners: beneficiary (institutional/arbitrage) â gains interoperability and is indifferent to the ritual domain
 *   - ritual_authorities: dual-positioned (organized/constrained) â keeps the private domain, but only as a tolerated sphere
 *   - almanac_publishers: dual-positioned (moderate/constrained) â market survives because the partition survives
 *   - rural_taxpaying_households: primary target (powerless/constrained) â bears doubled compliance in money and time
 *   - women_ritual_laborers: target (powerless/identity_locked) â bears the unpaid labor that sustains the partition and has the least exit
 *   - ritual_domain_dissenters: excluded (powerless/constrained) â objects to private-domain authority but has no forum
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, 0.58).
domain_priors:suppression_score(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, 0.6).
domain_priors:theater_ratio(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, tangled_rope).
narrative_ontology:human_readable(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, "Domain-Partitioned Legitimacy of Practice Standardization (Dual-Practice Equilibrium)").
narrative_ontology:topic_domain(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, "political/institutional").

domain_priors:requires_active_enforcement(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, '837871e9-5ec1-45ca-8fe2-40f6f0f205a4').
narrative_ontology:cs_kernel_codification('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', distributed).
narrative_ontology:cs_authority_grounding('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', practice).
narrative_ontology:cs_interpretation_layer_present('837871e9-5ec1-45ca-8fe2-40f6f0f205a4').
narrative_ontology:cs_reading_relation('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', legitimacy_of_practice_standardization__endogenous_displacement_reading, coexists_with).
narrative_ontology:cs_reading_relation('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', legitimacy_of_practice_standardization__exogenous_override_reading, influences).
narrative_ontology:cs_axiom('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', foundational, domain_partitioned_jurisdiction_is_legitimate).
narrative_ontology:cs_axiom_status(domain_partitioned_jurisdiction_is_legitimate, holdable).
narrative_ontology:cs_axiom_grounding('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', domain_partitioned_jurisdiction_is_legitimate, conventional).
narrative_ontology:cs_axiom('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', foundational, permanent_bifurcation_without_convergence).
narrative_ontology:cs_axiom_status(permanent_bifurcation_without_convergence, holdable).
narrative_ontology:cs_axiom_grounding('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', permanent_bifurcation_without_convergence, empirically_contingent).
narrative_ontology:cs_reference_frame('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', domain_partitioned_legitimacy).
narrative_ontology:cs_drift_state('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', contemporary_regulatory_state, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('837871e9-5ec1-45ca-8fe2-40f6f0f205a4', '').
narrative_ontology:cs_kernel_id(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, legitimacy_of_practice_standardization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, state_administrative_apparatus).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, modernizing_state_elite).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, foreign_trading_partners).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, ritual_authorities).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, almanac_publishers).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, rural_taxpaying_households).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, women_ritual_laborers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, ritual_authorities).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, almanac_publishers).
narrative_ontology:constraint_vindicates(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, sphere_sovereignty).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operates the official calendar, civil registry, tax year, school terms, and public-office dress and conduct rules. It gains legibility and international interoperability from the public-domain standard, and it benefits from a quiet ritual domain that it does not have to police. Leaving the arrangement would mean either abandoning standardization or extending enforcement into the private sphere.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, state_administrative_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% The political coalition that champions standardized administrative practice and international norms. It draws legitimacy from visible modernization and from the stability that ritual continuity provides, and its members can move between reformist and traditionalist justifications without leaving the arrangement.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, modernizing_state_elite, beneficiary,
    powerful, generational, mobile, national).

% Firms, banks, and treaty partners that rely on official dates for contracts, tariffs, and debt service. They benefit from the public-domain standard, are largely indifferent to the ritual domain, and can route around a state that fails to standardize.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, foreign_trading_partners, beneficiary,
    institutional, generational, arbitrage, global).

% Temples, shrines, churches, lineage bodies, and festival guilds that administer the private calendar, rites of passage, and ritual dress. They retain ritual fees, deference, and control of their domain, but their authority is confined to a sphere the state defines and tolerates, and they depend on households continuing to fund observance.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, ritual_authorities, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, ritual_authorities, payer).

% Printers and calendar specialists who produce lunar almanacs and festival tables. Official calendar monopolies threaten their public standing, while the ritual domain keeps their market alive, so they work between state licensing and private demand.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, almanac_publishers, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, almanac_publishers, payer).

% Farm and village households that must keep two calendars coherent: planting, harvest, and festival obligations run on the traditional cycle while taxes, leases, contracts, and school terms run on the official one. They pay state dues and ritual costs and absorb the conversion labor; exit would mean losing community membership or state standing.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, rural_taxpaying_households, payer,
    powerless, biographical, constrained, local).

% Women who prepare festivals, maintain household ritual, and transmit private-domain practices. They perform the labor that makes the partition visible and legitimate, they have no voice in either authority's decisions, and their standing in the community is fused with the practices they keep.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, women_ritual_laborers, payer,
    powerless, biographical, identity_locked, local).

% People who reject the ritual authorities' norms over marriage, dress, or festival participation but remain bound to the community. The state leaves the private domain to traditional authority, so their objection has no public forum and community sanctions make exit costly.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, ritual_domain_dissenters, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, state_administrative_apparatus).
narrative_ontology:fixing_cost_class(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains two interoperable regimes at once: an official calendar, civil registry, tax year, and public-conduct standard that let the state, firms, and foreign partners date and enforce transactions; and a ritual calendar, dress code, and festival cycle that let communities mark life events and agricultural seasons. The partition lets each authority coordinate its domain without having to defeat the other.
% TRANSFER_FUNCTION: Moves compliance labor and money from households in two directions at once: taxes, fees, and school or military time to the state on the official cycle; ritual dues, festival expenses, and wardrobe maintenance to traditional institutions on the ritual cycle. It also moves legitimacy to both authorities, and it moves the cost of boundary maintenance onto the households and women who must keep both systems coherent.
% ABSENT_VOICES: Secularizers who would dissolve the ritual domain, revivalists who would restore it to public authority, and dissenters inside ritual communities who reject their authority's norms are outside the conversation; women's household labor is the largest absent voice because neither authority's jurisdiction gives it a seat. They object where they cannot be heard because the partition assigns each of them to one domain and the boundary itself is not on the table.
% DISAPPEARANCE_RATIONALE: If the partition vanished overnight, either the state would absorb ritual practice (festivals become national holidays, dress homogenizes, ritual authorities become cultural agencies) or ritual authority would reclaim public life (calendar reverts, legal pluralism expands). Households would reallocate their compliance labor, merchants would lose a dual market, foreign partners would face date uncertainty, and the boundary-maintaining institutions would lose their reason to exist. The world would not stay the same.
% FOUNDING_PROBLEM: How can a state adopt standardized, interoperable administrative practice without destroying the communal and ritual order from which its population draws meaning and from which the state itself draws legitimacy?
% FOUNDING_PROBLEM_CORROBORATION: Secularizing state officials and reformers attest the problem is solved by privatization and that ritual authority is now a voluntary sphere; ritual communities, minority-rights advocates, and constitutional scholars of religious freedom attest the problem is live because the boundary is still enforced against them; comparative historians document that both positions have survived successive modernization waves. Women's organizations attest from outside both beneficiary sets that the founding problem was framed without them. The parties dispute the status, which is why it is recorded as contested.
narrative_ontology:disappearance_verdict(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is substantial but not extreme: households pay twice in money and time, and women's ritual labor is largely unpaid, yet the partition also delivers real coordination (shared dates for contracts and taxes, a stable ritual cycle, and an alternative to open conflict between authorities). Suppression (0.60) is two-sided: the state polices official dates and public dress, ritual authorities police participation, and each enforces the boundary that confines the other. The theater ratio (0.38) rises across the interval because public-domain compliance is role-based and ritual participation increasingly becomes identity performance as the state's administrative need for it declines. Accessibility collapse (0.55) is moderate: assimilation, conversion, and migration are possible exits, but each costs one membership. Resistance (0.60) is substantial: festival defenders, calendar conservatives, secularizers, and women's groups all push against parts of the arrangement. All tracked metrics are authored on one shared grid (0, 10, 20, 30, 40, 50); suppression_requirement is tracked because the interval's story is the maturation of state enforcement capacity alongside the stabilization of dual practice.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the partition is a workable settlement: a public standard plus a tolerated private sphere. From ritual authorities' seat it is protection purchased with subordination, since their domain is secure only while the state defines it as private. From rural households' seat there is no single authority to appeal to, and the doubled obligation is invisible to both. From women's seat the arrangement's legitimacy is manufactured by labor they perform without voice. The engine computes each seat's classification from power, exit, and declared roles; the authored claim does not decide between these perspectives.
 *
 * DIRECTIONALITY LOGIC:
 *   The state apparatus, the political elite, foreign partners, ritual authorities, and almanac publishers are declared beneficiaries, so they sit toward the beneficiary end of the directionality scale, modulated by exit: the mobile elite and arbitrage-capable foreign partners nearest the beneficiary pole, while constrained beneficiaries (state apparatus, ritual authorities, almanac publishers) sit somewhat higher because they cannot leave the arrangement they benefit from. Rural households and women are declared victims: constrained households sit well toward the target end, and women sit nearest full target because identity lock removes the exit that even constrained households retain. Ritual-domain dissenters are excluded rather than declared beneficiaries or victims, so their position is carried by exclusion rather than by a beneficiary/victim role. National scope for the authorities and global scope for foreign partners mean the engine scales effective extraction upward for the wide-scope seats.
 *
 * MANDATROPHY ANALYSIS:
 *   A coordination-only reading would treat the partition as a rope: each authority serves its domain and nobody is coerced. An extraction-only reading would treat the ritual sphere as a gilded cage and the state as the sole extractor. Both mislabel the structure. The partition genuinely coordinates (shared dates, enforceable contracts, a stable ritual cycle, and a way to avoid open conflict over practices) and genuinely extracts (dual compliance labor, gendered ritual work, and the confinement of ritual authority to a tolerated sphere). The tangled-rope claim records both without collapsing them. R5: the founding problem is contested rather than dead; if it were dead while the world still rearranges around the partition, the mismatch would flag a zombie or capture dynamic. Fixing is prohibitive: either convergence path requires breaking one authority or the other, which is why the equilibrium persists even for parties who dislike it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dual_practice,
    'This story is only the dual-practice equilibrium reading of the legitimacy_of_practice_standardization kernel; how would the sibling readings change the structural picture?',
    'Compare against the sibling constraints: endogenous_displacement_reading would shift agenda-setter weight toward voluntarily adopting practitioners and raise mobile actors, while exogenous_override_reading would fold the ritual authorities'' independent agenda into the state''s and raise state suppression.',
    'If the siblings prove structurally incompatible, the kernel''s classification could move from this equilibrium''s tangled rope toward a rope (if voluntary convergence holds) or a snare (if state decree dominates).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_dual_practice, conceptual, 'Locates the inter-reading disagreement at the locus of legitimacy: domain partition versus voluntary adoption versus state decree.').

omega_variable(
    strategic_vs_internalized_compliance,
    'Is compliance in the public and ritual domains strategic role-switching or internalized commitment?',
    'Diaries, court records, revival and secularization movements, and exit behavior after enforcement relaxes.',
    'If internalized, the partition is a stable pluralism and the authored theater ratio is too high; if strategic, stability depends on continued enforcement and the equilibrium is more fragile than the claim suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(strategic_vs_internalized_compliance, empirical, 'Whether the dual-practice equilibrium rests on internalization or on enforcement.').

omega_variable(
    ritual_domain_subordination,
    'Is the private/ritual domain a protected sphere with genuine authority, or a subordinate arena administered at the state''s tolerance?',
    'Compare ritual authorities'' legal standing, tax treatment, and police intervention in the ritual domain across cases and periods.',
    'If subordinate, the partition is a division of labor inside state authority rather than a dual equilibrium, and extractiveness should be authored higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ritual_domain_subordination, empirical, 'Whether the partition is pluralist equilibrium or tolerated subordination.').

omega_variable(
    permanence_of_bifurcation,
    'Is the bifurcation permanent, as this reading claims, or a transitional phase toward convergence?',
    'Track long-horizon trajectories of ritual participation, commercialization of heritage, and state expansion into family, education, and health domains.',
    'If transitional, the reading''s core claim fails and the arrangement is a long-lived transitional support rather than an equilibrium.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(permanence_of_bifurcation, conceptual, 'Whether dual practice is an equilibrium or a transition.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(legi_tr_t10, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(legi_tr_t20, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(legi_tr_t30, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(legi_tr_t40, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(legi_tr_t50, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, theater_ratio, 50, 0.38).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(legi_be_t10, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(legi_be_t20, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(legi_be_t30, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, base_extractiveness, 30, 0.57).
narrative_ontology:measurement(legi_be_t40, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, base_extractiveness, 40, 0.58).
narrative_ontology:measurement(legi_be_t50, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, base_extractiveness, 50, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(legi_su_t10, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(legi_su_t20, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, suppression_requirement, 20, 0.54).
narrative_ontology:measurement(legi_su_t30, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(legi_su_t40, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, suppression_requirement, 40, 0.6).
narrative_ontology:measurement(legi_su_t50, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, suppression_requirement, 50, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, identity_coordination).
narrative_ontology:affects_constraint(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, legitimacy_of_practice_standardization__endogenous_displacement_reading).
narrative_ontology:affects_constraint(legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, legitimacy_of_practice_standardization__exogenous_override_reading).

% DUAL FORMULATION NOTE:
% The practice-standardization kernel decomposes into three linked readings that share a referent but locate legitimacy differently: domain partition (this story), voluntary adoption, and state decree. They are kept as separate constraints because a single story cannot hold a stable extractiveness value across the readings, and each has its own beneficiary and victim structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
