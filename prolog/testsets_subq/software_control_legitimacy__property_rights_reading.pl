% ============================================================================
% CONSTRAINT STORY: software_control_legitimacy__property_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_control_legitimacy__property_rights_reading, []).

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
 *   constraint_id: software_control_legitimacy__property_rights_reading
 *   human_readable: Exclusive Software Rights and License Control
 *   domain: software engineering / intellectual property / political economy
 *
 * SUMMARY:
 *   Software is protected by a bundle of exclusive rights: copyright over
 *   source and object code, license terms governing use and modification, and
 *   anti-circumvention rules protecting technical measures. This story treats
 *   that bundle as a property institution: creators hold legitimate authority
 *   over their works, may license them on chosen terms, and may exclude
 *   others from copying, modifying, or distributing them. The authority is
 *   claimed to protect investment, enable commercial sustainability, and give
 *   developers a stake in the quality and support of what they ship. The
 *   metrics below describe the arrangement as it operates on the parties it
 *   governs, not as its defenders or critics describe it: it coordinates
 *   (standard terms, distribution, warranty, support) and it extracts
 *   (restrictions on use and modification, lock-in, rent), and it requires
 *   active legal enforcement to hold.
 *
 * KEY AGENTS:
 *   - software_vendors: rights holders and license setters (institutional / arbitrage-grade control of terms)
 *   - software_investors: capital beneficiaries (powerful / mobile)
 *   - free_software_advocates: organized targets who also use the same rights system (organized / constrained)
 *   - downstream_developers: individual targets (moderate / constrained)
 *   - end_users: least-negotiated targets (powerless / constrained)
 *   - copyright_enforcement_institutions: legal administrators with interpretive room (institutional / arbitrage)
 *   - interoperability_competitors: excluded from the compatibility conversation (powerful / trapped)
 *   - ip_policy_scholars: analytical observers (analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_control_legitimacy__property_rights_reading, 0.45).
domain_priors:suppression_score(software_control_legitimacy__property_rights_reading, 0.52).
domain_priors:theater_ratio(software_control_legitimacy__property_rights_reading, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_control_legitimacy__property_rights_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(software_control_legitimacy__property_rights_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(software_control_legitimacy__property_rights_reading, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_control_legitimacy__property_rights_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(software_control_legitimacy__property_rights_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_control_legitimacy__property_rights_reading, tangled_rope).
narrative_ontology:human_readable(software_control_legitimacy__property_rights_reading, "Exclusive Software Rights and License Control").
narrative_ontology:topic_domain(software_control_legitimacy__property_rights_reading, "software engineering / intellectual property / political economy").

domain_priors:requires_active_enforcement(software_control_legitimacy__property_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_control_legitimacy__property_rights_reading, '3053eac9-d43b-404e-825c-14434354f16f').
narrative_ontology:cs_kernel_codification('3053eac9-d43b-404e-825c-14434354f16f', formalized).
narrative_ontology:cs_authority_grounding('3053eac9-d43b-404e-825c-14434354f16f', lineage).
narrative_ontology:cs_interpretation_layer_present('3053eac9-d43b-404e-825c-14434354f16f').
narrative_ontology:cs_reading_relation('3053eac9-d43b-404e-825c-14434354f16f', software_control_legitimacy__freedom_imperative_reading, forecloses).
narrative_ontology:cs_reading_relation('3053eac9-d43b-404e-825c-14434354f16f', software_control_legitimacy__pragmatic_openness_reading, coexists_with).
narrative_ontology:cs_reading_relation('3053eac9-d43b-404e-825c-14434354f16f', software_control_legitimacy__commons_reading, influences).
narrative_ontology:cs_axiom('3053eac9-d43b-404e-825c-14434354f16f', foundational, creator_entitlement_to_exclusive_control).
narrative_ontology:cs_axiom_status(creator_entitlement_to_exclusive_control, holdable).
narrative_ontology:cs_axiom_grounding('3053eac9-d43b-404e-825c-14434354f16f', creator_entitlement_to_exclusive_control, deontological).
narrative_ontology:cs_axiom('3053eac9-d43b-404e-825c-14434354f16f', secondary, excludability_sustains_commercial_development).
narrative_ontology:cs_axiom_status(excludability_sustains_commercial_development, holdable).
narrative_ontology:cs_axiom_grounding('3053eac9-d43b-404e-825c-14434354f16f', excludability_sustains_commercial_development, instrumental).
narrative_ontology:cs_reference_frame('3053eac9-d43b-404e-825c-14434354f16f', creator_property_entitlement_framework).
narrative_ontology:cs_drift_state('3053eac9-d43b-404e-825c-14434354f16f', contemporary_open_source_normalization, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('3053eac9-d43b-404e-825c-14434354f16f', '').
narrative_ontology:cs_kernel_id(software_control_legitimacy__property_rights_reading, software_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_control_legitimacy__property_rights_reading, software_vendors).
narrative_ontology:constraint_beneficiary(software_control_legitimacy__property_rights_reading, software_investors).
narrative_ontology:constraint_victim(software_control_legitimacy__property_rights_reading, free_software_advocates).
narrative_ontology:constraint_victim(software_control_legitimacy__property_rights_reading, downstream_developers).
narrative_ontology:constraint_victim(software_control_legitimacy__property_rights_reading, end_users).
narrative_ontology:constraint_vindicates(software_control_legitimacy__property_rights_reading, creator_entitlement_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the exclusive rights in the software they publish and draft the license terms under which everyone else may use it. They decide whether a license permits modification, redistribution, or commercial reuse, and they enforce those terms through compliance audits, litigation, and technical measures. License and subscription revenue flows to them directly, and their bargaining position rests on the legal exclusivity the regime grants.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, software_vendors, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(software_control_legitimacy__property_rights_reading, software_vendors, beneficiary).

% Supply capital to software companies in exchange for a share of the returns that exclusive licensing makes possible. They do not write license terms, but the value of their holdings depends on the durability of exclusivity, so they press vendors to defend it. Their exit is comparatively easy: capital can move to other sectors or jurisdictions if the regime weakens.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, software_investors, beneficiary,
    powerful, biographical, mobile, global).

% Organize around the position that users should be able to run, study, modify, and share software. They operate inside the same regime as everyone else: they hold copyright in their own code and use copyleft licenses to keep it open. What they bear is the legal and practical barrier to reusing or improving the proprietary software they depend on, plus the friction of working across incompatible license terms in the rest of the software world.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, free_software_advocates, payer,
    organized, generational, constrained, global).

% Build on libraries, SDKs, and platforms they do not control. License terms decide whether they may inspect, patch, fork, or ship modified versions, and distribution agreements add further restrictions. Their options are to accept the terms, buy a commercial license, or abandon the dependency and rebuild, which is rarely affordable for a small team.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, downstream_developers, payer,
    moderate, biographical, constrained, global).

% Use software under terms they did not negotiate, usually accepted in bulk through clickwrap or bundled with hardware. Payment, attention, and data flow from them; restriction on repair, modification, migration, and continuation after a vendor drops a product is what they bear. Exit is constrained by file formats, interoperability, and the difficulty of changing the systems their work and records depend on.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, end_users, payer,
    powerless, biographical, constrained, global).

% Legislatures, copyright offices, and courts define and adjudicate the scope of the exclusive rights. They hold no rights themselves, but they decide what counts as infringement, fair use, or circumvention, and they set statutory damages and remedies. Their decisions determine how much of the vendors' claimed control is actually enforceable.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, copyright_enforcement_institutions, agenda_setter,
    institutional, generational, arbitrage, national).

% Would compete by making software that reads, writes, or interoperates with a proprietary product. Anti-circumvention rules and license restrictions keep them out of the conversation about compatibility, and they can be barred from even observing the behavior needed to interoperate. They have no seat at the table where the terms are set.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, interoperability_competitors, excluded,
    powerful, biographical, trapped, global).

% Study the effects of software copyright, patent, and license terms on innovation, competition, and user welfare. They take no revenue from the regime and hold no rights in the software under dispute; their position lets them compare outcomes across jurisdictions and over time, though they have no authority to change the terms.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__property_rights_reading, ip_policy_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_control_legitimacy__property_rights_reading, software_vendors).
narrative_ontology:fixing_cost_class(software_control_legitimacy__property_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a legal mechanism that makes software investable: exclusive rights over copying, modification, and distribution let creators recoup the fixed cost of development from many cheap copies, and standard license terms let parties exchange software without negotiating every use. Warranty, support, indemnity, and compatibility obligations ride on the same contract structure.
% TRANSFER_FUNCTION: Moves money (license fees, subscriptions, royalties) and control (over use, modification, and redistribution) from users and downstream developers to rights holders, and from rights holders to investors as returns.
% ABSENT_VOICES: Users who never negotiated the terms they accepted, future users of abandoned software whose source may be lost, interoperability competitors barred from the compatibility conversation, and people in low-enforcement jurisdictions who receive the terms without the services. They would argue for rights of repair, modification, continuation, and interoperability; they are absent because license terms are agreed between rights holder and purchaser, with no seat for third parties who later depend on the software.
% DISAPPEARANCE_RATIONALE: Without enforceable exclusive rights, license-based revenue would collapse quickly: code could be copied and redistributed at will, subscription pricing would lose its legal basis, and investors would reprice the sector. Vendors would shift to service, hosting, hardware bundling, or telemetry-based models; open alternatives would expand; downstream developers and users would gain immediate freedom to modify and continue software. Software would still be written, but the bargaining position of every seat above would change within a product cycle.
% FOUNDING_PROBLEM: Software is costly to write and nearly free to copy; without some allocation of control, creators cannot capture returns and investment in development is underprovided.
% FOUNDING_PROBLEM_CORROBORATION: The appropriability problem itself is attested from outside the beneficiary set: open-source foundations and free-software advocates concede that development costs money and fund it through licenses, donations, and employment, and independent IP scholars across the political spectrum document the fixed-cost structure of software. What is contested is the solution: vendors and investors attest that exclusive control is the durable funding mechanism, while free-software advocates, open-source foundations, and several economists attest that support models, dual licensing, public funding, and open development sustain substantial software without restricting modification.
narrative_ontology:disappearance_verdict(software_control_legitimacy__property_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_control_legitimacy__property_rights_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_control_legitimacy__property_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_control_legitimacy__property_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_control_legitimacy__property_rights_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_control_legitimacy__property_rights_reading_tests).
:- end_tests(software_control_legitimacy__property_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is moderate (0.45): the rights bundle imposes real restrictions on use, modification, and redistribution and captures returns not tied to the marginal cost of the copies it governs, but it also performs genuine coordination work (standard license terms, distribution, warranty and support obligations, a legal basis for investment). Suppression is 0.52: the restriction is legal and structural rather than violent, and alternatives (open-source stacks, other jurisdictions, workarounds) exist but are costly to reach. Accessibility collapse is 0.45 for the same reason: once a developer understands the license, alternatives often exist, yet switching costs, interoperability, and platform bundling keep them partly closed. Resistance is 0.55: the free-software movement, right-to-repair campaigns, competition authorities, and scholars actively contest the scope of the rights, which is why enforcement has had to be renewed legislatively rather than simply inherited. Theater ratio is 0.25: most license text does routine contractual work, but clickwrap consent, the ritual of unread terms, and sporadically enforced anti-circumvention claims add a performative layer. requires_active_enforcement is true: persistence depends on courts, statutes, and technical measures, not on participants preferring the arrangement. The temporal series track enforcement capacity rather than a static picture: suppression_requirement rises while anti-circumvention and software patent enforcement were built up, then declines modestly as open-source normalization and fair-use rulings reduce the credible threat. The claimed type is tangled_rope because both the coordination function and the asymmetric extraction are real and run through the same structure; the metrics were authored independently of that claim.
 *
 * PERSPECTIVAL GAP:
 *   From the vendor seat the arrangement is coordination: it funds development, defines obligations, and lets customers rely on support and indemnity. From the end-user seat the same terms arrive unnegotiated and mostly unread, and the practical experience is restriction on repair and migration. From the free-software advocate seat the regime is a barrier to the central practice of their community even though they hold rights under it themselves. The engine computes each seat from the structural data; this story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   software_vendors both administer the terms and collect the returns, so they sit near the beneficiary end even while holding agenda-setting power: the constraint subsidizes them. software_investors are pure beneficiaries with mobile capital, so their directionality is at the beneficiary end as well. free_software_advocates, downstream_developers, and end_users are on the paying side: they receive restrictions rather than returns, and their exit options are constrained rather than open, which pushes them toward the target end. interoperability_competitors sit at the extreme target end because they are excluded outright. copyright_enforcement_institutions are structural maintainers rather than beneficiaries or targets; their interpretive room gives them arbitrage-grade flexibility, so their directionality should compute as intermediate. ip_policy_scholars are analytical observers with no stake in the flow.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was to secure returns for creation. Whether the current scope (long terms, anti-circumvention, license restrictions extending beyond copying) still serves that mandate or has become a rent-preserving shell is what the R5 interview records. founding_problem_status is contested rather than dead, and the disappearance verdict is world_rearranges, so the mismatch consumer does not trigger a capture flag: the arrangement clearly organizes the seats, and the claim that its founding problem is obsolete is a live dispute rather than an established fact. If the problem were established as dead while the arrangement still organized everyone's positions, that mismatch would be the capture signal. Fixing cost is prohibitive for any single party: reform requires treaty-level and statutory change against concentrated beneficiaries, while the benefit of reform is diffuse and does not mobilize comparable resources.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'Where is the disagreement among readings of the software_control_legitimacy kernel actually located?',
    'Classify each sibling reading (freedom_imperative, pragmatic_openness, commons) as its own constraint and compare their declared beneficiary and victim structures; the locus is whether the rights bundle is an entitlement, an ethical violation, a methodology choice, or a governance object.',
    'If the disagreement is normative (entitlement vs. freedom), the readings coexist as political positions and no evidence resolves them; if it is empirical (does control produce better or worse software?), evidence could move parties between readings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Records that this story is one reading of a contested kernel and where the readings diverge.').

omega_variable(
    exclusion_necessity,
    'Does exclusive control actually drive investment in software, or would other funding models sustain comparable production?',
    'Compare investment and output across software segments and jurisdictions with differing enforcement strength, and across firms funded by licenses versus support, services, or public funding.',
    'If exclusion is not necessary for investment, the measured extraction is not coordination overhead and the arrangement moves toward pure extraction; if it is necessary, part of the extraction is the price of the coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_necessity, empirical, 'Whether the property right''s claimed investment function is empirically necessary.').

omega_variable(
    foss_advocate_position,
    'Are free software advocates targets of the property regime or beneficiaries of it, given that copyleft depends on copyright?',
    'Test whether copyleft-style licensing remains effective where copyright does not reach (weak-enforcement jurisdictions, public-domain code bases) and observe advocates'' own use of the rights system.',
    'If they are beneficiaries, their seat should move off the victim set and their directionality downward; if they are targets, the authored assignment stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(foss_advocate_position, conceptual, 'Whether the FOSS seat is a target or a user of the same property regime.').

omega_variable(
    enforcement_dependence,
    'How much of the arrangement''s persistence comes from active legal enforcement versus network effects, switching costs, and voluntary compliance?',
    'Observe licensing behavior in markets with weak enforcement, and measure the effect of enforcement changes (statutory damages, anti-circumvention, fair-use rulings) on price and compliance.',
    'If persistence is mostly network effects, the authored suppression is too high and the arrangement operates closer to a de facto standard; if enforcement-dependent, the authored suppression stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_dependence, empirical, 'Whether the constraint holds by coercion or by inertia and interoperability.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_control_legitimacy__property_rights_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t0, software_control_legitimacy__property_rights_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(soft_tr_t10, software_control_legitimacy__property_rights_reading, theater_ratio, 10, 0.15).
narrative_ontology:measurement(soft_tr_t20, software_control_legitimacy__property_rights_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(soft_tr_t30, software_control_legitimacy__property_rights_reading, theater_ratio, 30, 0.21).
narrative_ontology:measurement(soft_tr_t40, software_control_legitimacy__property_rights_reading, theater_ratio, 40, 0.23).
narrative_ontology:measurement(soft_tr_t50, software_control_legitimacy__property_rights_reading, theater_ratio, 50, 0.25).

% Extraction over time
narrative_ontology:measurement(soft_be_t0, software_control_legitimacy__property_rights_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(soft_be_t10, software_control_legitimacy__property_rights_reading, base_extractiveness, 10, 0.34).
narrative_ontology:measurement(soft_be_t20, software_control_legitimacy__property_rights_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(soft_be_t30, software_control_legitimacy__property_rights_reading, base_extractiveness, 30, 0.41).
narrative_ontology:measurement(soft_be_t40, software_control_legitimacy__property_rights_reading, base_extractiveness, 40, 0.43).
narrative_ontology:measurement(soft_be_t50, software_control_legitimacy__property_rights_reading, base_extractiveness, 50, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(soft_su_t0, software_control_legitimacy__property_rights_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(soft_su_t10, software_control_legitimacy__property_rights_reading, suppression_requirement, 10, 0.36).
narrative_ontology:measurement(soft_su_t20, software_control_legitimacy__property_rights_reading, suppression_requirement, 20, 0.46).
narrative_ontology:measurement(soft_su_t30, software_control_legitimacy__property_rights_reading, suppression_requirement, 30, 0.55).
narrative_ontology:measurement(soft_su_t40, software_control_legitimacy__property_rights_reading, suppression_requirement, 40, 0.54).
narrative_ontology:measurement(soft_su_t50, software_control_legitimacy__property_rights_reading, suppression_requirement, 50, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_control_legitimacy__property_rights_reading, resource_allocation).
narrative_ontology:affects_constraint(software_control_legitimacy__property_rights_reading, software_control_legitimacy__freedom_imperative_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__property_rights_reading, software_control_legitimacy__pragmatic_openness_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__property_rights_reading, software_control_legitimacy__commons_reading).

% DUAL FORMULATION NOTE:
% The software_control_legitimacy kernel decomposes into four structurally distinct readings, each with its own Îµ, victim set, and classification: property_rights (this story), freedom_imperative, pragmatic_openness, and commons. They share a referent (the standing arrangement of exclusive software rights) but differ in what they hold the arrangement to be, and therefore in who is counted as bearing its costs. This story treats the rights bundle as a legitimate creator entitlement; it links to all three siblings because the legal baseline it defends is the environment in which their claims are made.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
