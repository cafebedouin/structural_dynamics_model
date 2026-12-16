% ============================================================================
% CONSTRAINT STORY: state_commitment_installation_mechanism__exogenous_imposition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_commitment_installation_mechanism__exogenous_imposition_reading, []).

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
 *   constraint_id: state_commitment_installation_mechanism__exogenous_imposition_reading
 *   human_readable: Decreed Installation of a Commitment Order under a Transformation Mandate
 *   domain: social/political/historical
 *
 * SUMMARY:
 *   A post-rupture state holding a transformation mandate installs a new
 *   commitment order by decree: codified law, centralized adjudication,
 *   fiscal obligation, conscription, and a symbolic repertoire that presents
 *   the order as the polity's own. The constraint is the installation
 *   mechanism rather than any single code. Its claim is that legitimacy is
 *   conferred at the apex and travels downward with the mandate, so the
 *   governed receive the commitment instead of authorizing it. The mandate
 *   holder claims authority to remake the polity after a rupture in
 *   sovereignty; the cadre staff the new offices and interpret the code;
 *   local notables, customary adjudicators, and rural producers bear the
 *   transfer; a literate dissenting public is excluded from the drafting; and
 *   the comparative-historical field adjudicates the mechanism from outside.
 *   Extraction is authored from what the arrangement moves, not from what it
 *   says about itself: revenue, labor, and jurisdictional authority flow to
 *   the center while obligations flow down.
 *
 * KEY AGENTS:
 *   - transformation_mandate_holder: primary beneficiary and agenda setter (institutional/constrained) - issues the decrees, collects compliance and revenue
 *   - state_administrative_cadre: beneficiary and secondary agenda setter (organized/constrained) - staffs and interprets the new order
 *   - local_notable_elites: payer with partial co-optation (powerful/constrained) - loses jurisdictional authority, may convert to new offices
 *   - customary_legal_authorities: payer (moderate/constrained) - adjudicative jurisdiction superseded by codified law
 *   - peasant_producer_base: primary target (powerless/trapped) - bears taxes, conscription, and family-law provisions; resists in dispersed form
 *   - literate_dissenting_public: excluded (moderate/constrained) - argues for deliberation or local adaptation, absent from the drafting conversation
 *   - comparative_historical_sociologists: analytical observer (analytical/analytical) - adjudicates the mechanism from outside the arrangement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_commitment_installation_mechanism__exogenous_imposition_reading, 0.62).
domain_priors:suppression_score(state_commitment_installation_mechanism__exogenous_imposition_reading, 0.76).
domain_priors:theater_ratio(state_commitment_installation_mechanism__exogenous_imposition_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__exogenous_imposition_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 0.76).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__exogenous_imposition_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__exogenous_imposition_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_commitment_installation_mechanism__exogenous_imposition_reading, tangled_rope).
narrative_ontology:human_readable(state_commitment_installation_mechanism__exogenous_imposition_reading, "Decreed Installation of a Commitment Order under a Transformation Mandate").
narrative_ontology:topic_domain(state_commitment_installation_mechanism__exogenous_imposition_reading, "social/political/historical").

domain_priors:requires_active_enforcement(state_commitment_installation_mechanism__exogenous_imposition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_commitment_installation_mechanism__exogenous_imposition_reading, '09e0a555-8911-4670-b3fb-3c760845deab').
narrative_ontology:cs_kernel_codification('09e0a555-8911-4670-b3fb-3c760845deab', formalized).
narrative_ontology:cs_authority_grounding('09e0a555-8911-4670-b3fb-3c760845deab', extraction).
narrative_ontology:cs_interpretation_layer_present('09e0a555-8911-4670-b3fb-3c760845deab').
narrative_ontology:cs_reading_relation('09e0a555-8911-4670-b3fb-3c760845deab', state_commitment_installation_mechanism__endogenous_climb_reading, coexists_with).
narrative_ontology:cs_reading_relation('09e0a555-8911-4670-b3fb-3c760845deab', state_commitment_installation_mechanism__hybrid_cascade_reading, influences).
narrative_ontology:cs_axiom('09e0a555-8911-4670-b3fb-3c760845deab', foundational, mandated_installation_confers_legitimacy).
narrative_ontology:cs_axiom_status(mandated_installation_confers_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('09e0a555-8911-4670-b3fb-3c760845deab', mandated_installation_confers_legitimacy, conventional).
narrative_ontology:cs_axiom('09e0a555-8911-4670-b3fb-3c760845deab', secondary, decree_installation_efficiently_overcomes_plural_jurisdictions).
narrative_ontology:cs_axiom_status(decree_installation_efficiently_overcomes_plural_jurisdictions, holdable).
narrative_ontology:cs_axiom_grounding('09e0a555-8911-4670-b3fb-3c760845deab', decree_installation_efficiently_overcomes_plural_jurisdictions, instrumental).
narrative_ontology:cs_reference_frame('09e0a555-8911-4670-b3fb-3c760845deab', sovereign_installation_baseline).
narrative_ontology:cs_drift_state('09e0a555-8911-4670-b3fb-3c760845deab', contemporary_historical_sociology, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('09e0a555-8911-4670-b3fb-3c760845deab', '').
narrative_ontology:cs_kernel_id(state_commitment_installation_mechanism__exogenous_imposition_reading, state_commitment_installation_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_commitment_installation_mechanism__exogenous_imposition_reading, transformation_mandate_holder).
narrative_ontology:constraint_beneficiary(state_commitment_installation_mechanism__exogenous_imposition_reading, state_administrative_cadre).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__exogenous_imposition_reading, local_notable_elites).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__exogenous_imposition_reading, customary_legal_authorities).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__exogenous_imposition_reading, peasant_producer_base).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_commitment_installation_mechanism__exogenous_imposition_reading, local_notable_elites).
narrative_ontology:constraint_vindicates(state_commitment_installation_mechanism__exogenous_imposition_reading, legal_monism).
narrative_ontology:constraint_vindicates(state_commitment_installation_mechanism__exogenous_imposition_reading, sovereign_mandate_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds sovereign authority after a rupture (revolution, independence, defeat, dynastic collapse) and claims a mandate to remake the polity. Issues the decrees that create the new commitment order, appoints the jurists who draft it, and certifies its legitimacy. Collects the compliance, revenue, and recognition the order produces. It cannot abandon the project without dissolving the claim to rule that justifies its own tenure, so its exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__exogenous_imposition_reading, transformation_mandate_holder, agenda_setter,
    institutional, generational, constrained, national).

% The lawyers, clerks, tax officials, schoolmasters, and officers who staff the new order. The installation creates their offices: jurisdictions, salaries, and statuses that did not exist under the prior arrangement. They administer and interpret the code, and their careers are tied to its survival; leaving means returning to a private life that the new order has redefined around them.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__exogenous_imposition_reading, state_administrative_cadre, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_commitment_installation_mechanism__exogenous_imposition_reading, state_administrative_cadre, agenda_setter).

% Landholders, tax farmers, and provincial magnates whose jurisdictional authority, revenue, and mediating position are displaced by central administration. Some are dispossessed; others are co-opted into new offices and convert local standing into national careers. Their exit is constrained: flight abroad, accommodation, or resistance, each of which costs part of what they held.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__exogenous_imposition_reading, local_notable_elites, payer,
    powerful, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(state_commitment_installation_mechanism__exogenous_imposition_reading, local_notable_elites, beneficiary).

% Village elders, lineage heads, clerical jurists, and arbitrators whose authority to define obligations is superseded by codified law. They are typically retained only as subordinate functionaries, or excluded from the drafting entirely. Their jurisdiction, fees, and moral standing shrink with each new court; exit means serving the new system in a diminished role or withdrawing into the informal sphere.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__exogenous_imposition_reading, customary_legal_authorities, payer,
    moderate, generational, constrained, local).

% The rural producers on whom the fiscal and legal demands land: taxes assessed in the new manner, conscription, labor obligations, and family-law provisions that reach into household arrangements they had no voice in designing. They resist by evasion, flight, riot, and appeal to the old authorities, and that resistance is dispersed rather than organized. Exit is essentially unavailable; the new order is the only one that can be lived in.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__exogenous_imposition_reading, peasant_producer_base, payer,
    powerless, biographical, trapped, local).

% Pamphleteers, vernacular jurists, clergy, and local literati who would argue that the commitment order should be deliberated rather than decreed, or adapted to local practice. They are not in the drafting conversation; their objections circulate in newspapers, sermons, and petitions. Some are co-opted as translators and brokers, others are censored.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__exogenous_imposition_reading, literate_dissenting_public, excluded,
    moderate, biographical, constrained, regional).

% The research field that adjudicates between accounts of how commitments become legitimate. It holds archives from many installation episodes, compares them, and finds that decreed orders sometimes stabilize and often do not. It neither collects from nor pays the arrangement; its standing depends on getting the mechanism right.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__exogenous_imposition_reading, comparative_historical_sociologists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_commitment_installation_mechanism__exogenous_imposition_reading, transformation_mandate_holder).
narrative_ontology:fixing_cost_class(state_commitment_installation_mechanism__exogenous_imposition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates one shared legal-administrative standard across a heterogeneous territory: common measures, courts, fiscal categories, and enforceable obligations, so that a state can adjudicate, tax, conscript, and deliver public goods without renegotiating jurisdiction with every local authority.
% TRANSFER_FUNCTION: Moves jurisdictional authority, revenue, and labor from local notables, customary courts, and rural producers to the central state and its cadre: taxes and obligations flow up, enforceable duties flow down, and the power to define obligations moves from local adjudicators to the codified center.
% ABSENT_VOICES: The rural producers whose household arrangements the code governs, and the vernacular jurists and clerics who would argue for deliberation or local adaptation, are not in the drafting conversation; they appear only as objects of administration or as petitioning supplicants. Their objections surface in riot, flight, and sermon rather than in the record of the installation itself.
% DISAPPEARANCE_RATIONALE: If the installation mechanism vanished overnight, the codified order would fragment back into the plural jurisdictions it displaced: local adjudicators would resume defining obligations, fiscal categories would dissolve, and the cadre's offices would lose their warrant. The state would retain territory but not the capacity to act uniformly across it; tax administration, adjudication, and public goods provision would reorganize around whatever local authority filled the vacuum.
% FOUNDING_PROBLEM: How to govern a heterogeneous territory after a rupture in sovereignty, when the old order has lost its legitimacy claim and no shared standards exist for adjudication, obligation, or revenue.
% FOUNDING_PROBLEM_CORROBORATION: The mandate holder attests the problem is still live, pointing to fragmentation and resistance. Comparative historical sociologists working outside the state's own archives document both the coordination gains and the rent extraction, and dispute whether the problem is solved or the arrangement now persists on institutional weight; the rural producers who bear the costs attest their view through evasion and revolt rather than in writing.
narrative_ontology:disappearance_verdict(state_commitment_installation_mechanism__exogenous_imposition_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_commitment_installation_mechanism__exogenous_imposition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_commitment_installation_mechanism__exogenous_imposition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_commitment_installation_mechanism__exogenous_imposition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_commitment_installation_mechanism__exogenous_imposition_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_commitment_installation_mechanism__exogenous_imposition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_commitment_installation_mechanism__exogenous_imposition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_commitment_installation_mechanism__exogenous_imposition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.62) is the size of the transfer relative to what returns: the center gains revenue, labor, and the power to define obligations, and the order does deliver adjudication and public goods that the prior plural order delivered unevenly. It is not higher because the coordination function is real; it is not lower because the transfer is not matched by an equivalent return to the base. Suppression (0.76) is authored higher than extraction because persistence depends on active enforcement: decrees are carried by courts, police, and the coercive monopoly, and that apparatus is what holds the order through post-installation resistance. Theater (0.45) is moderate: the legitimation repertoire (proclamations, plebiscites, ceremonies, school curricula, monuments) is substantial, but the tax rolls and courts actually function, so most activity is not performance. Accessibility collapse (0.60) is middling: the prior order is displaced from official space but survives in kinship property, religious practice, and the informal sphere. Resistance (0.62) is high but dispersed: evasion, flight, riot, and millenarian revolt recur without coalescing into an alternative. Temporal series run on one shared grid (0, 5, 10, 15, 20, 25, 30): extractiveness rises as fiscal and judicial machinery extends and then plateaus at the limit of the taxable economy; suppression peaks at T=5 during the post-installation resistance and decays as the order becomes habitual; theater declines slowly as the legitimation repertoire is routinized into schools and courts.
 *
 * PERSPECTIVAL GAP:
 *   From the mandate holder's seat the same structure is a coordination achievement: a particularistic order is replaced by uniform standards that let a state act across its territory. From the peasant producer's seat it is a series of demands arriving without consultation and backed by force. From the customary adjudicator's seat it is a jurisdictional dispossession. From the notable's seat it is a forced conversion with a partial buy-out. The engine computes these divergences from power, exit, and beneficiary/payer position; the authored claim does not adjudicate among them, and the gap between the apex seat and the base seats is the seat-divergence this story exists to record.
 *
 * DIRECTIONALITY LOGIC:
 *   The mandate holder and the cadre are declared beneficiaries: the mandate holder collects compliance, revenue, and recognition, and the cadre collect offices, salaries, and status. They sit near the beneficiary end (low d) even though the mandate holder's exit is constrained, because the constraint subsidizes their position rather than extracting from it. Notables, customary authorities, and rural producers are declared victims and sit near the target end (high d): they bear the transfer. The rural producers sit nearest the full-target end because their exit is trapped; the notables sit nearer the middle because co-optation gives them a real if subordinate share of the new order's gains. The literate dissenting public is excluded rather than either, and the comparative field is analytical: it neither pays nor collects.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification blocks two mislabelings. Read as pure coordination (rope), the installation would be credited with the coordination it does perform while its transfer to the center and its enforcement apparatus disappear from the account. Read as pure extraction (snare), the coordination story would be dismissed as cover while the courts, fiscal categories, and enforceable obligations that actually function are dismissed with it. The tangled-rope characterization holds both at once: genuine coordination and asymmetric extraction through the same structure, requiring active enforcement to persist. Mandatrophy would be the terminal case in which the founding problem is dead and the order survives on theater; that is why founding_problem_status is authored as contested rather than live or dead, and why the disappearance verdict is world_rearranges: the order is load-bearing, not ornamental.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the installation-mechanism kernel is this, and where does the disagreement with its sibling readings sit structurally?',
    'Hold the kernel fixed and vary only the reading: compare this story''s structural data (beneficiary set, exit options, resistance, epsilon) against the endogenous_climb_reading and the hybrid_cascade_reading, and locate the difference in whether base validation is a condition of legitimacy.',
    'If the readings differ only in the legitimacy narrative and not in what the arrangement moves, they share epsilon and differ in directionality; if base validation changes the extraction borne by the base, they carry different epsilon and are structurally separate constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer frame: this constraint is the exogenous_imposition_reading of the state_commitment_installation_mechanism kernel.').

omega_variable(
    installed_acceptance_vs_legitimation,
    'Does top-down installation produce legitimacy that survives withdrawal of the installing authority, or only compliance that lasts while coercion is present?',
    'Observe the order across a regime change or a collapse of enforcement capacity: persistence through the interregnum indicates internalized legitimacy; dissolution with the authority indicates compliance.',
    'If only compliance, suppression carries the persistence and the constraint sits nearer snare; if legitimacy, the coordination component is real and it sits nearer rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(installed_acceptance_vs_legitimation, empirical, 'Whether installation legitimates or merely compels.').

omega_variable(
    capture_seat_state_or_cadre,
    'Do the gains of installation accrue to the state as an abstract seat or to the cadre class that staffs it?',
    'Trace fiscal and status flows: who consumes the revenue, who holds the new offices, and how offices transfer (merit, kinship, purchase).',
    'If the cadre capture, the constraint is an office-holding class''s snare with the mandate as cover; if the state captures, it is a tangled rope whose extraction funds collective capacity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capture_seat_state_or_cadre, empirical, 'Whether the beneficiary seat is the state or its officials.').

omega_variable(
    kernel_framing_code_vs_mandate_doctrine,
    'Is the kernel the codified legal order itself or the mandate doctrine layered above it?',
    'Compare episodes where the same code was installed under different mandates (colonial, revolutionary, national) and episodes where the same mandate installed different codes.',
    'If the kernel is the mandate doctrine, authority_grounding reads as extraction; if it is the code, it is better rendered as lineage, following the code''s own interpretive tradition.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_framing_code_vs_mandate_doctrine, conceptual, 'Framing under-determination for the cs_structure declaration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_commitment_installation_mechanism__exogenous_imposition_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 0, 0.58).
narrative_ontology:measurement(stat_tr_t5, state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 5, 0.56).
narrative_ontology:measurement(stat_tr_t10, state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 10, 0.53).
narrative_ontology:measurement(stat_tr_t15, state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 15, 0.5).
narrative_ontology:measurement(stat_tr_t20, state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 20, 0.48).
narrative_ontology:measurement(stat_tr_t25, state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 25, 0.46).
narrative_ontology:measurement(stat_tr_t30, state_commitment_installation_mechanism__exogenous_imposition_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_commitment_installation_mechanism__exogenous_imposition_reading, base_extractiveness, 0, 0.54).
narrative_ontology:measurement(stat_be_t5, state_commitment_installation_mechanism__exogenous_imposition_reading, base_extractiveness, 5, 0.58).
narrative_ontology:measurement(stat_be_t10, state_commitment_installation_mechanism__exogenous_imposition_reading, base_extractiveness, 10, 0.61).
narrative_ontology:measurement(stat_be_t15, state_commitment_installation_mechanism__exogenous_imposition_reading, base_extractiveness, 15, 0.63).
narrative_ontology:measurement(stat_be_t20, state_commitment_installation_mechanism__exogenous_imposition_reading, base_extractiveness, 20, 0.63).
narrative_ontology:measurement(stat_be_t25, state_commitment_installation_mechanism__exogenous_imposition_reading, base_extractiveness, 25, 0.62).
narrative_ontology:measurement(stat_be_t30, state_commitment_installation_mechanism__exogenous_imposition_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 0, 0.8).
narrative_ontology:measurement(stat_su_t5, state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 5, 0.86).
narrative_ontology:measurement(stat_su_t10, state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 10, 0.84).
narrative_ontology:measurement(stat_su_t15, state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 15, 0.8).
narrative_ontology:measurement(stat_su_t20, state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 20, 0.79).
narrative_ontology:measurement(stat_su_t25, state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 25, 0.77).
narrative_ontology:measurement(stat_su_t30, state_commitment_installation_mechanism__exogenous_imposition_reading, suppression_requirement, 30, 0.76).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_commitment_installation_mechanism__exogenous_imposition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_commitment_installation_mechanism__exogenous_imposition_reading, state_commitment_installation_mechanism__endogenous_climb_reading).
narrative_ontology:affects_constraint(state_commitment_installation_mechanism__exogenous_imposition_reading, state_commitment_installation_mechanism__hybrid_cascade_reading).

% DUAL FORMULATION NOTE:
% Not a decomposition into components: these are rival readings of one kernel (how new commitments acquire legitimacy), linked because the dominance of one reading changes the legitimacy environment of the others. If the imposition reading is operative, fringe demonstration has fewer resources and less standing, which is a structural influence on the climb reading rather than a logical refutation of it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
