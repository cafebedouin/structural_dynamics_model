% ============================================================================
% CONSTRAINT STORY: magna_carta_constraint_authority__parliamentary_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_constraint_authority__parliamentary_sovereignty_reading, []).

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
 *   constraint_id: magna_carta_constraint_authority__parliamentary_sovereignty_reading
 *   human_readable: Magna Carta's Constraint Authority Absorbed into Parliamentary Statute
 *   domain: constitutional_history/legal_philosophy/political_theory
 *
 * SUMMARY:
 *   Magna Carta's restraints on public power survive in the statute book as a
 *   handful of chapters (the 1297 enrolment) whose meaning is fixed by
 *   Parliament rather than above it. Under this reading the charter's
 *   constraint authority has been inherited by Parliament: the Crown's
 *   prerogative is bound by statute, courts give effect to statute while
 *   construing it, where possible, consistently with charter values, and
 *   Parliament may revise or repeal any charter provision by ordinary
 *   enactment. The constraint is therefore genuinely two-sided. It
 *   coordinates a single hierarchy of law in which liberties such as lawful
 *   judgment, due process, and access to courts are enforceable, and it
 *   concentrates authority over the scope of those liberties in the one body
 *   whose enactments they cannot check. The metrics describe the arrangement
 *   at the end of the interval; the temporal series trace the absorption
 *   process from the 1215 settlement through the 1297 statutory confirmation,
 *   the 1628 Petition of Right, the 1689 settlement, the nineteenth-century
 *   repeal of most chapters, and the late-twentieth-century revival of the
 *   charter as an interpretive touchstone.
 *
 * KEY AGENTS:
 *   - uk_parliament: Agenda setter and beneficiary (institutional/arbitrage) â holds the charter's constraint authority; can revise or repeal any provision
 *   - parliamentary_majority: Beneficiary (organized/mobile) â legislates free of charter-based invalidation
 *   - judiciary: Agenda setter (institutional/constrained) â interprets and applies charter-derived statute but cannot invalidate it
 *   - crown_ministers: Target and secondary agenda setter (organized/constrained) â prerogative bound by statute, yet drives the majority that can amend it
 *   - charter_reliance_litigants: Target (moderate/constrained) â invoke charter protections with no higher-law remedy
 *   - unprotected_minorities: Target (powerless/constrained) â protections revisable by the majority
 *   - charter_entrenchment_advocates: Excluded (moderate/constrained) â argue for an entrenchment the legal system will not hear
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_constraint_authority__parliamentary_sovereignty_reading, 0.42).
domain_priors:suppression_score(magna_carta_constraint_authority__parliamentary_sovereignty_reading, 0.55).
domain_priors:theater_ratio(magna_carta_constraint_authority__parliamentary_sovereignty_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_constraint_authority__parliamentary_sovereignty_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_constraint_authority__parliamentary_sovereignty_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__parliamentary_sovereignty_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_constraint_authority__parliamentary_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(magna_carta_constraint_authority__parliamentary_sovereignty_reading, "Magna Carta's Constraint Authority Absorbed into Parliamentary Statute").
narrative_ontology:topic_domain(magna_carta_constraint_authority__parliamentary_sovereignty_reading, "constitutional_history/legal_philosophy/political_theory").

domain_priors:requires_active_enforcement(magna_carta_constraint_authority__parliamentary_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_constraint_authority__parliamentary_sovereignty_reading, '274c2026-f006-47b4-b4b8-e893fa6cc97f').
narrative_ontology:cs_kernel_codification('274c2026-f006-47b4-b4b8-e893fa6cc97f', fixed_text).
narrative_ontology:cs_authority_grounding('274c2026-f006-47b4-b4b8-e893fa6cc97f', practice).
narrative_ontology:cs_interpretation_layer_present('274c2026-f006-47b4-b4b8-e893fa6cc97f').
narrative_ontology:cs_reading_relation('274c2026-f006-47b4-b4b8-e893fa6cc97f', magna_carta_constraint_authority__living_constitutionalism_reading, influences).
narrative_ontology:cs_reading_relation('274c2026-f006-47b4-b4b8-e893fa6cc97f', magna_carta_constraint_authority__feudal_obsolescence_reading, coexists_with).
narrative_ontology:cs_axiom('274c2026-f006-47b4-b4b8-e893fa6cc97f', foundational, parliamentary_sovereignty_adjudicates_charter_scope).
narrative_ontology:cs_axiom_status(parliamentary_sovereignty_adjudicates_charter_scope, holdable).
narrative_ontology:cs_axiom_grounding('274c2026-f006-47b4-b4b8-e893fa6cc97f', parliamentary_sovereignty_adjudicates_charter_scope, conventional).
narrative_ontology:cs_axiom('274c2026-f006-47b4-b4b8-e893fa6cc97f', foundational, no_judicial_review_of_statute_against_charter).
narrative_ontology:cs_axiom_status(no_judicial_review_of_statute_against_charter, holdable).
narrative_ontology:cs_axiom_grounding('274c2026-f006-47b4-b4b8-e893fa6cc97f', no_judicial_review_of_statute_against_charter, conventional).
narrative_ontology:cs_axiom('274c2026-f006-47b4-b4b8-e893fa6cc97f', secondary, charter_values_guide_statutory_interpretation).
narrative_ontology:cs_axiom_status(charter_values_guide_statutory_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('274c2026-f006-47b4-b4b8-e893fa6cc97f', charter_values_guide_statutory_interpretation, conventional).
narrative_ontology:cs_reference_frame('274c2026-f006-47b4-b4b8-e893fa6cc97f', legislative_supremacy_framework).
narrative_ontology:cs_drift_state('274c2026-f006-47b4-b4b8-e893fa6cc97f', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('274c2026-f006-47b4-b4b8-e893fa6cc97f', '').
narrative_ontology:cs_kernel_id(magna_carta_constraint_authority__parliamentary_sovereignty_reading, magna_carta_constraint_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_constraint_authority__parliamentary_sovereignty_reading, uk_parliament).
narrative_ontology:constraint_beneficiary(magna_carta_constraint_authority__parliamentary_sovereignty_reading, parliamentary_majority).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__parliamentary_sovereignty_reading, crown_ministers).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__parliamentary_sovereignty_reading, charter_reliance_litigants).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__parliamentary_sovereignty_reading, unprotected_minorities).
narrative_ontology:constraint_vindicates(magna_carta_constraint_authority__parliamentary_sovereignty_reading, parliamentary_sovereignty).
narrative_ontology:constraint_vindicates(magna_carta_constraint_authority__parliamentary_sovereignty_reading, magna_carta_as_ordinary_statute).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the charter's constraint authority as ordinary statute. It can leave a provision in force, amend it, or repeal it by majority vote, and its enactments are not subject to invalidation for violating Magna Carta. It also draws on the charter's prestige when it invokes that authority for its own measures.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__parliamentary_sovereignty_reading, uk_parliament, agenda_setter,
    institutional, generational, arbitrage, national).

% The governing majority in the Commons. It can legislate without a charter-based judicial veto and can narrow protections that stand in the way of its program. Its horizon is the electoral cycle, and it can preserve or alter the arrangement through ordinary politics.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__parliamentary_sovereignty_reading, parliamentary_majority, beneficiary,
    organized, biographical, mobile, national).

% Interprets and applies the charter-derived statutes. It may construe ambiguous legislation consistently with charter values and may review executive action against statute, but it must give effect to clear statute. Its authority over the charter's meaning is real yet subordinate to Parliament's.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__parliamentary_sovereignty_reading, judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Exercise prerogative and statutory powers that the surviving charter provisions bind, and cannot claim charter-based immunity from statute. At the same time they ordinarily control the governing majority, so their subjection is negotiable: they can seek amendment of the very provisions that constrain them.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__parliamentary_sovereignty_reading, crown_ministers, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_constraint_authority__parliamentary_sovereignty_reading, crown_ministers, agenda_setter).

% Bring charter arguments in court: habeas corpus, jury trial, access to courts, due process. Their success depends on Parliament not having legislated clearly to the contrary, and when it has, the argument fails. Their only route is to persuade Parliament, not to obtain a higher-law remedy.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__parliamentary_sovereignty_reading, charter_reliance_litigants, payer,
    moderate, immediate, constrained, national).

% Depend on statutory protection for liberty and due process, while the majority that can narrow those protections is the same majority whose legislation defines them. They have no forum in which to argue that a statute violates Magna Carta, and their protection can be revised through the ordinary legislative process.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__parliamentary_sovereignty_reading, unprotected_minorities, payer,
    powerless, biographical, constrained, national).

% Would argue that Magna Carta, or the rights it represents, should be entrenched above statute and enforced by courts against Parliament. No court in this arrangement will hear the argument; they can speak politically but cannot convert it into a remedy.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__parliamentary_sovereignty_reading, charter_entrenchment_advocates, excluded,
    moderate, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_constraint_authority__parliamentary_sovereignty_reading, uk_parliament).
narrative_ontology:fixing_cost_class(magna_carta_constraint_authority__parliamentary_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one sovereign forum and one hierarchy of law in which charter-derived liberties (lawful judgment, due process, proportionate penalty, access to courts) are enforceable as ordinary statute, so that rights claims and legislative action are resolved by the same institutions rather than by competing jurisdictions or by force.
% TRANSFER_FUNCTION: Moves final authority over the meaning and scope of charter liberties from the Crown and the courts to Parliament. The charter's legitimating prestige flows to parliamentary enactment, while protection reaches subjects only as far as Parliament leaves it in force.
% ABSENT_VOICES: Those who would argue that the charter should be entrenched above statute, or that courts should be able to hold statute invalid for violating it, are not in the legal conversation: no court in this reading may entertain the argument, and the excluded seat speaks only politically. Imperial and colonial subjects historically outside the charter's protection are also absent.
% DISAPPEARANCE_RATIONALE: If the charter's statutory embodiment vanished overnight, courts would lose an interpretive touchstone (access to courts, habeas, jury), the executive's statutory constraint would lose a legitimating reference, and a long line of statutory-construction doctrine would have to be rebuilt from other sources. The political settlement would not collapse, but the legal materials and the distribution of claims would reorganize.
% FOUNDING_PROBLEM: Royal power was arbitrary and personal: the king could imprison, disseise, and tax without lawful judgment, and there was no forum in which a subject could hold the Crown to a rule.
% FOUNDING_PROBLEM_CORROBORATION: Parliament and successive governments attest that the founding problem is solved for the executive and that any remaining gap is Parliament's to fill. Judges writing beyond statute (Jackson, Miller, Privacy International) and civil-liberties scholars attest that the problem has migrated to legislative power and remains live. No corroborating source outside the beneficiary set supports the claim that the charter still restrains Parliament itself.
narrative_ontology:disappearance_verdict(magna_carta_constraint_authority__parliamentary_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(magna_carta_constraint_authority__parliamentary_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_constraint_authority__parliamentary_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_constraint_authority__parliamentary_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_constraint_authority__parliamentary_sovereignty_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_constraint_authority__parliamentary_sovereignty_reading_tests).
:- end_tests(magna_carta_constraint_authority__parliamentary_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42): the charter's surviving protections are real but held at Parliament's discretion, and the charter's legitimating weight is available to whatever Parliament enacts. Suppression is 0.55 because charter entrenchment is institutionally foreclosed rather than politically unimaginable: courts may not hold statute invalid for violating Magna Carta, so the alternative exists as argument, not as remedy. Theater is 0.45: the charter is celebrated more than it operates, but the residue is not mere pageant, since habeas, jury, access to courts, and construction presumptions do work. Accessibility collapse (0.6) and resistance (0.45) describe the same asymmetry: the legal alternative collapses once the doctrine is understood, while political resistance to the arrangement persists. The series run on one shared grid (1215, 1297, 1628, 1689, 1863, 1998, 2025) so every tracked metric is authored at every examined point. Extraction declines as statutory rights and the franchise widen, theater rises as the charter's operative content narrows, and suppression is roughly stable after the 1689 settlement.
 *
 * PERSPECTIVAL GAP:
 *   From Parliament's seat the arrangement is coordination: a sovereign legislature capable of updating inherited restraints for changed conditions, with courts and the executive sharing one statute book. From the seats of minorities and charter-reliance litigants the same structure is extraction: the protections invoked against them can be narrowed by the majority that benefits from narrowing them, and the charter's prestige legitimates the narrowing. The executive's seat is intermediate: its prerogative is the one power the charter still binds, yet it ordinarily controls the majority that could loosen the binding. These divergences are structural inputs, not assertions: the engine computes per-seat classifications from role, power, and exit.
 *
 * DIRECTIONALITY LOGIC:
 *   Parliament is declared a beneficiary because the constraint subsidizes its authority: it inherits the charter's legitimacy and holds discretion over its scope, with arbitrage-grade exit from any particular charter provision. The parliamentary majority benefits in the ordinary sense: it collects the practical gain of legislating free of charter-based invalidation. Crown ministers, charter-reliance litigants, and unprotected minorities are declared targets: each bears a cost the arrangement imposes (prerogative restraint; absence of a higher-law remedy; revocability of protection), and their exits are constrained rather than mobile. Entrenchment advocates are excluded: they would argue for a remedy the legal system does not offer, and their argument is audible politically but not in court.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification matters because the arrangement can be mislabeled in both directions. Read only from the charter's symbolic register, it looks like a rope or even a mountain: an ancient settlement everyone affirms. Read only from the majority's power to override, it looks like a pure snare in which the coordination story is cover. The tangled-rope classification holds both: there is a genuine coordination function (one hierarchy of law, enforceable liberties, courts that construe statutes to avoid unjust results) that would be costly to replace, and asymmetric extraction rides on the same structure, since the majority defines the scope of the liberties that bind it and the charter's authority legitimates that definition. Whether the mandate has outlived its function is genuinely contested: the executive's arbitrary power is largely disciplined, while the legislative version of the same problem is by construction undisciplined.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_relative_epsilon,
    'How far does the authored extractiveness depend on this reading, given that sibling readings share the same referent but assess it differently?',
    'Generate the sibling readings against the same referent and compare per-seat classifications; a large spread confirms that epsilon is reading-indexed rather than a property of the charter alone.',
    'If the spread is wide, any kernel-level claim about the charter''s extractiveness must be reported per reading; if narrow, the kernel can be summarized once.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_relative_epsilon, conceptual, 'Whether the charter''s extractiveness is stable across readings of the kernel or reading-indexed.').

omega_variable(
    substitute_protection_sufficiency,
    'Do the Human Rights Act, equality legislation, devolution, and international obligations supply protection equivalent to charter entrenchment for the seats the charter does not shield?',
    'Comparative case analysis of outcomes for groups relying on non-charter instruments against jurisdictions with entrenched bills of rights, controlling for the political environment.',
    'If substitutes are largely sufficient, the extraction measured here is lower than the scalar suggests; if they are weak or repealable, it is higher and the extraction component grows.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(substitute_protection_sufficiency, empirical, 'Whether statutory substitutes close the protection gap left by the charter''s revisability.').

omega_variable(
    sovereignty_fact_or_convention,
    'Is parliamentary sovereignty a legal rule courts must apply, or a political convention they could in principle abandon, as dicta in Jackson, Miller, and Privacy International hint?',
    'Observation of whether a court ever refuses to apply a statute on constitutional grounds; the answer would settle the accessibility-collapse and suppression scores.',
    'If sovereignty is abandonable, suppression is lower because an exit exists, however rarely used, and the arrangement sits nearer rope; if it is a hard rule, suppression is as measured.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereignty_fact_or_convention, conceptual, 'Whether the foreclosure of charter entrenchment is a legal rule or a convention.').

omega_variable(
    legitimation_versus_protection_share,
    'What share of the charter''s contemporary function is legitimation of parliamentary authority rather than protection of subjects?',
    'Count the cases in which a charter provision does operative work (habeas, jury, access to courts, statutory construction) against the occasions in which it functions as ceremonial authority.',
    'A high legitimation share raises the theater ratio and makes an inertial reading of the residue more plausible; a high protection share supports the coordination half of the tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimation_versus_protection_share, empirical, 'The relative weight of legitimation and protection in the charter''s current operation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_constraint_authority__parliamentary_sovereignty_reading, 1215, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t1215, magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 1215, 0.08).
narrative_ontology:measurement(magn_tr_t1297, magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 1297, 0.12).
narrative_ontology:measurement(magn_tr_t1628, magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 1628, 0.18).
narrative_ontology:measurement(magn_tr_t1689, magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 1689, 0.22).
narrative_ontology:measurement(magn_tr_t1863, magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 1863, 0.3).
narrative_ontology:measurement(magn_tr_t1998, magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 1998, 0.38).
narrative_ontology:measurement(magn_tr_t2025, magna_carta_constraint_authority__parliamentary_sovereignty_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(magn_be_t1215, magna_carta_constraint_authority__parliamentary_sovereignty_reading, base_extractiveness, 1215, 0.62).
narrative_ontology:measurement(magn_be_t1297, magna_carta_constraint_authority__parliamentary_sovereignty_reading, base_extractiveness, 1297, 0.6).
narrative_ontology:measurement(magn_be_t1628, magna_carta_constraint_authority__parliamentary_sovereignty_reading, base_extractiveness, 1628, 0.55).
narrative_ontology:measurement(magn_be_t1689, magna_carta_constraint_authority__parliamentary_sovereignty_reading, base_extractiveness, 1689, 0.5).
narrative_ontology:measurement(magn_be_t1863, magna_carta_constraint_authority__parliamentary_sovereignty_reading, base_extractiveness, 1863, 0.46).
narrative_ontology:measurement(magn_be_t1998, magna_carta_constraint_authority__parliamentary_sovereignty_reading, base_extractiveness, 1998, 0.43).
narrative_ontology:measurement(magn_be_t2025, magna_carta_constraint_authority__parliamentary_sovereignty_reading, base_extractiveness, 2025, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(magn_su_t1215, magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 1215, 0.35).
narrative_ontology:measurement(magn_su_t1297, magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 1297, 0.38).
narrative_ontology:measurement(magn_su_t1628, magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 1628, 0.5).
narrative_ontology:measurement(magn_su_t1689, magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 1689, 0.55).
narrative_ontology:measurement(magn_su_t1863, magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 1863, 0.52).
narrative_ontology:measurement(magn_su_t1998, magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 1998, 0.54).
narrative_ontology:measurement(magn_su_t2025, magna_carta_constraint_authority__parliamentary_sovereignty_reading, suppression_requirement, 2025, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_constraint_authority__parliamentary_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_constraint_authority__parliamentary_sovereignty_reading, magna_carta_constraint_authority__living_constitutionalism_reading).
narrative_ontology:affects_constraint(magna_carta_constraint_authority__parliamentary_sovereignty_reading, magna_carta_constraint_authority__feudal_obsolescence_reading).

% DUAL FORMULATION NOTE:
% The Magna Carta constraint-authority kernel decomposes into three readings that share a referent but not an epsilon: the charter's constraint on public power assessed as parliamentary statute, as inherited higher-law precedent, and as obsolete feudal compact. Each is compiled as its own constraint and linked here as a family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
