% ============================================================================
% CONSTRAINT STORY: vatican_ii_authority__composite_overdetermination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_authority__composite_overdetermination_reading, []).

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
 *   constraint_id: vatican_ii_authority__composite_overdetermination_reading
 *   human_readable: Vatican II as Overdetermined Composite: Irreducible Interpretive Strata
 *   domain: theology/ecclesiology/religious authority
 *
 * SUMMARY:
 *   The Second Vatican Council (1962-1965) promulgated sixteen documents that
 *   the Catholic Church treats as authoritative teaching, and the
 *   post-conciliar period has been organized around what they mean. This
 *   story is one reading of that kernel: the composite-overdetermination
 *   reading. On this reading the corpus is not a single interpretable act but
 *   a stratified composite of distinct doctrinal shifts carrying incompatible
 *   theological rationales - ressourcement alongside aggiornamento, juridical
 *   continuity alongside pastoral repositioning, collegiality alongside a
 *   reaffirmed primacy, religious liberty alongside the inherited thesis that
 *   error has no rights. The incompatibility is not an editorial defect
 *   awaiting a better hermeneutic; it is the deposited record of factional
 *   compromise, which is why the continuity reading and the rupture reading
 *   can each cite the same texts and neither can be complete. The arrangement
 *   assessed here is the corpus plus the interpretive regime that administers
 *   it, and the epsilon referent is that standing arrangement, not the
 *   composite reading's preferred alternative.
 *
 * KEY AGENTS:
 *   - vatican_magisterium: institutional authority bound to a polyvalent corpus (institutional/constrained) - administers the texts and bears the univocal claim's cost
 *   - curial_doctrinal_congregations: interpretive office (institutional/arbitrage) - jurisdiction expands with contestation
 *   - professional_theologians: interpretive class (moderate/constrained) - converts irreducible complexity into standing
 *   - conciliar_interpretive_factions: organized claimants (organized/arbitrage) - each finds warrant, none finds decisive warrant
 *   - lay_catholics: primary target (powerless/constrained) - receive contradictory formation and fund the structure
 *   - parish_clergy: implementation target (moderate/constrained) - mediate between magisterium and congregation
 *   - secular_historians_of_the_council: excluded analytical seat (moderate/mobile) - can document the composite but cannot adjudicate it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_authority__composite_overdetermination_reading, 0.62).
domain_priors:suppression_score(vatican_ii_authority__composite_overdetermination_reading, 0.65).
domain_priors:theater_ratio(vatican_ii_authority__composite_overdetermination_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_authority__composite_overdetermination_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(vatican_ii_authority__composite_overdetermination_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(vatican_ii_authority__composite_overdetermination_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_authority__composite_overdetermination_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(vatican_ii_authority__composite_overdetermination_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_authority__composite_overdetermination_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_authority__composite_overdetermination_reading, "Vatican II as Overdetermined Composite: Irreducible Interpretive Strata").
narrative_ontology:topic_domain(vatican_ii_authority__composite_overdetermination_reading, "theology/ecclesiology/religious authority").

domain_priors:requires_active_enforcement(vatican_ii_authority__composite_overdetermination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_authority__composite_overdetermination_reading, '76faaaca-3da5-4208-aac9-7df253629406').
narrative_ontology:cs_kernel_codification('76faaaca-3da5-4208-aac9-7df253629406', fixed_text).
narrative_ontology:cs_authority_grounding('76faaaca-3da5-4208-aac9-7df253629406', lineage).
narrative_ontology:cs_interpretation_layer_present('76faaaca-3da5-4208-aac9-7df253629406').
narrative_ontology:cs_reading_relation('76faaaca-3da5-4208-aac9-7df253629406', vatican_ii_authority__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('76faaaca-3da5-4208-aac9-7df253629406', vatican_ii_authority__rupture_reading, influences).
narrative_ontology:cs_axiom('76faaaca-3da5-4208-aac9-7df253629406', foundational, irreducible_stratification_of_rationales).
narrative_ontology:cs_axiom_status(irreducible_stratification_of_rationales, holdable).
narrative_ontology:cs_axiom_grounding('76faaaca-3da5-4208-aac9-7df253629406', irreducible_stratification_of_rationales, empirically_contingent).
narrative_ontology:cs_axiom('76faaaca-3da5-4208-aac9-7df253629406', secondary, post_conciliar_conflict_structural_not_accidental).
narrative_ontology:cs_axiom_status(post_conciliar_conflict_structural_not_accidental, holdable).
narrative_ontology:cs_axiom_grounding('76faaaca-3da5-4208-aac9-7df253629406', post_conciliar_conflict_structural_not_accidental, empirically_contingent).
narrative_ontology:cs_reference_frame('76faaaca-3da5-4208-aac9-7df253629406', polyvalent_conciliar_corpus).
narrative_ontology:cs_drift_state('76faaaca-3da5-4208-aac9-7df253629406', post_conciliar_reception, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('76faaaca-3da5-4208-aac9-7df253629406', '').
narrative_ontology:cs_kernel_id(vatican_ii_authority__composite_overdetermination_reading, vatican_ii_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_authority__composite_overdetermination_reading, professional_theologians).
narrative_ontology:constraint_beneficiary(vatican_ii_authority__composite_overdetermination_reading, conciliar_interpretive_factions).
narrative_ontology:constraint_victim(vatican_ii_authority__composite_overdetermination_reading, vatican_magisterium).
narrative_ontology:constraint_victim(vatican_ii_authority__composite_overdetermination_reading, lay_catholics).
narrative_ontology:constraint_victim(vatican_ii_authority__composite_overdetermination_reading, parish_clergy).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(vatican_ii_authority__composite_overdetermination_reading, curial_doctrinal_congregations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Promulgated the council's sixteen documents and administers their authoritative interpretation through encyclicals, clarifications, and doctrinal notifications. It can rule what a text means but cannot declare the council void without repudiating its own act, and each definitive reading is answered by rival readings drawn from the same corpus. It carries the cost of defending a univocal account the texts do not obviously support, while holding the binding power no other seat has.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__composite_overdetermination_reading, vatican_magisterium, payer,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_authority__composite_overdetermination_reading, vatican_magisterium, agenda_setter).

% Reviews theological writings, licenses professors, and adjudicates disputes over the council's meaning. Its jurisdiction expands with each contested interpretation, since someone must decide, and it has repositioned itself as papal priorities changed. It receives the interpretive workload and the authority that travels with it.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__composite_overdetermination_reading, curial_doctrinal_congregations, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_authority__composite_overdetermination_reading, curial_doctrinal_congregations, beneficiary).

% Teach in pontifical and secular faculties, write the commentaries, and are consulted when the magisterium wants a reading defended. Contested meaning is their substance: the more irreducible the corpus looks, the more indispensable their expertise, and the more room there is for chairs, journals, and consultancies. Some are disciplined for the conclusions they reach and others are rewarded for reaching the magisterium's; the exit to the secular academy costs them their ecclesial standing.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__composite_overdetermination_reading, professional_theologians, beneficiary,
    moderate, biographical, constrained, global).

% Organized movements - traditionalist, reformist, charismatic, communion-oriented - that cite the same documents for opposed programs. Each can find strands of the corpus that support it and treat the others' strands as marginal, so the composite gives every faction a warrant and no faction a decisive one. They move among texts and among the magisterial acts that interpret them.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__composite_overdetermination_reading, conciliar_interpretive_factions, beneficiary,
    organized, generational, arbitrage, global).

% Receive the council's teaching through catechesis, liturgy, and preaching that transmit conflicting emphases as though they were one doctrine. They bear the work of harmonizing at the level of belief and practice, fund the institutions, and supply the numbers that make the whole structure viable. Their exit is attrition or another denomination, with the community and family costs that carry.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__composite_overdetermination_reading, lay_catholics, payer,
    powerless, biographical, constrained, global).

% Implement liturgical, canonical, and catechetical directives that changed repeatedly, and mediate between a local congregation and a magisterium whose readings shift. They pay with a formation that must be reconciled in practice and with a career structure whose promises bind them to the institution; leaving would mean losing vocation, livelihood, and standing.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__composite_overdetermination_reading, parish_clergy, payer,
    moderate, biographical, constrained, national).

% Work from the archives, the drafting commissions, and the diaries; they can document the stratification of rationales but have no standing in the authoritative interpretation, which is reserved to ecclesial actors. They would argue that meaning is a reception-history question rather than a magisterial one. Exit to purely academic forums is easy; entry into the adjudication is not.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__composite_overdetermination_reading, secular_historians_of_the_council, excluded,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_authority__composite_overdetermination_reading, professional_theologians).
narrative_ontology:fixing_cost_class(vatican_ii_authority__composite_overdetermination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces a single authoritative corpus that lets a global church with rival theological factions share one normative reference after the pre-conciliar regime could no longer carry it, so that liturgy, canon law, and teaching can be revised without a formal schism.
% TRANSFER_FUNCTION: Moves interpretive authority toward the magisterium and its curial offices and moves the assent and funding of the faithful toward the same, while transferring the labor of harmonization onto clergy and laity and the cost of the univocal claim onto the magisterium itself; professional standing flows to the theological academy and leverage to organized interpretive factions.
% ABSENT_VOICES: Women religious and the lay faithful received the council but did not interpret it; Orthodox and Protestant observers shaped the texts on ecumenism and religious freedom but have no standing in the authoritative reading; the historians who can document the composite are excluded from adjudication. They would argue that the meaning of the council is settled in reception rather than in magisterial ruling.
% DISAPPEARANCE_RATIONALE: If the council's authority vanished overnight, the Catholic Church's post-1965 normative reference would go with it: the reformed liturgy, the 1983 code, the ecumenical commitments, and the self-description of most religious orders are built on it. The continuity and rupture parties would lose the object they dispute, the doctrinal offices their jurisdiction, and the academy its central text.
% FOUNDING_PROBLEM: By 1960 the Catholic Church's institutional form was under pressure from the theological revival, the biblical and liturgical movements, decolonization, and the scandal of Christian disunity. The council was convened to update the church's practice and open it to dialogue with the modern world while preserving the deposit of faith.
% FOUNDING_PROBLEM_CORROBORATION: Council historians working outside the benefiting parties, from the archives and drafting records, attest the founding problem and its mixed solution; traditionalist critics outside the magisterial beneficiary set attest that it was misdiagnosed; reformist theologians attest that it remains live. The magisterium attests its own account from inside the administrative seat, and no external source corroborates that the problem is settled in its favor.
narrative_ontology:disappearance_verdict(vatican_ii_authority__composite_overdetermination_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_authority__composite_overdetermination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_authority__composite_overdetermination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_authority__composite_overdetermination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_authority__composite_overdetermination_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_authority__composite_overdetermination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_authority__composite_overdetermination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_authority__composite_overdetermination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness at the interval end (0.62) reflects the real burden of the arrangement: assent to a polyvalent corpus, the labor of harmonization, funding, and the disciplinary apparatus. Suppression (0.65) is a raw structural property and is not scaled by scope or directionality; it reflects the persistence machinery - the 1989 profession of faith and oath of fidelity, the 1990 mandate for teachers, doctrinal notifications, and liturgical restriction - which is what holds the arrangement when consent thins. Theater (0.40) is moderate: anniversary liturgies and reiterated hermeneutic formulas are performative, but the corpus also does functional work in liturgy, canon law, and ecclesial self-description. Accessibility collapse (0.45) and resistance (0.60) mark a construct rather than a natural limit: alternatives - pre-conciliar restoration, decisive rupture, a definitive magisterial reading - remain conceivable but costly, and the arrangement is actively resisted from both traditionalist and reformist directions. The temporal series shares one grid (1965, 1978, 1988, 2005, 2016, 2025) so every metric is authored at every examined point; the series shows the enforcement ratchet of 1978-2005 and a plateau afterward. The interval begins at the council's close so that every measurement describes the settlement itself rather than the pre-conciliar regime it replaced.
 *
 * PERSPECTIVAL GAP:
 *   The seats do not compute alike. From the magisterial seat the corpus is a gift whose meaning it guards; from the curial seat it is a jurisdiction to be administered; from the academy it is an inexhaustible object; from the pew it is a contradictory formation received as doctrine; from the historical seat it is an archive the adjudicating parties cannot read without losing their claim. The gap between the magisterial and the historical seats is the structural core: the seat that binds cannot afford the archive, and the seat that reads the archive cannot bind.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations drive the low-d seats: professional theologians and organized interpretive factions convert ambiguity into standing, and the factions' arbitrage among texts gives them the most exit. Victim declarations drive the high-d seats: lay Catholics are powerless with constrained exit, parish clergy are moderate with constrained exit, and the magisterium is institutional but bound - it can neither abandon the corpus nor settle it, so its high power does not damp its target directionality. No overrides are authored: the derivation from beneficiary/victim declarations plus exit already distinguishes the seats, and an override keyed to a power atom would blur the magisterial and curial seats, which share the institutional atom but differ structurally.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the council's founding purpose - updating the church's relation to modernity - has outlived the arrangement that carries it. Reading the arrangement as pure coordination would hide the enforcement: the profession of faith, the licensing of teachers, and the liturgical restrictions are not coordination costs. Reading it as pure capture would hide the genuine coordination: a global institution with rival theological factions obtained a shared normative reference after the pre-conciliar regime could no longer carry it, and the absence of formal schism is a real product. The composite reading holds both at once, which is why tangled rope rather than either pole is claimed - while the metrics, not the claim, decide what the engine computes. The atrophied-performance possibility is real and is registered as an omega: if the corpus ceases to coordinate anything and only the interpretive industry remains, the structure would have degenerated into theater.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    ambiguity_locus,
    'Is the overdetermination intrinsic to the promulgated texts, or produced downstream by the post-conciliar interpretive regime?',
    'Compare the drafting history (acta, schemata, modi, mixed commissions) against the record of post-conciliar interpretive decisions: if incompatible rationales are visible in the drafts and their redactions, the composite is textual; if they appear only in later disputes, it is regime-produced.',
    'Textual overdetermination supports the claim that the magisterium is bound to a polyvalent corpus; regime-produced ambiguity would instead support a capture account in which the authority manufactures indeterminacy to preserve discretion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ambiguity_locus, empirical, 'Where the ambiguity lives: in the texts or in the interpretive regime.').

omega_variable(
    magisterium_bound_or_capturing,
    'Does the institutional authority bear the costs of the univocal claim, or collect the benefits of the ambiguity it administers?',
    'Trace jurisdiction and resources over the interval: does the doctrinal office''s authority expand as interpretation is contested while the teaching office''s credibility measures fall (defection, non-reception of disputed documents)? Divergent trajectories would confirm the dual position rather than either pure role.',
    'If the magisterium is the capturer, the arrangement is closer to pure extraction for the faithful; if it is bound, the costs are distributed across the interpretive field and the institution is a payer with administrative capacity rather than a collector.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(magisterium_bound_or_capturing, conceptual, 'Whether the univocal-interpretation claim burdens or benefits those who hold it.').

omega_variable(
    scholar_beneficiary_capture,
    'Do the theological professionals genuinely collect the settlement''s proceeds, or are they themselves disciplined by it?',
    'Compare career outcomes for theologians who resolve the ambiguity toward the magisterium, those who resolve it against, and those who dwell on its irreducibility, together with the rate of doctrinal sanctions over the interval.',
    'If sanctions fall hardest on resolvers-against while complexity work is rewarded, the beneficiary claim is corroborated; if the academy is uniformly disciplined, it is a payer and the receipt lies elsewhere.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scholar_beneficiary_capture, empirical, 'Whether the academy captures the ambiguity or bears it.').

omega_variable(
    composite_as_normal_conciliar_form,
    'Is overdetermination unusual for an ecumenical council, or the normal form of conciliar authority (Nicaea''s homoousios, Chalcedon''s two natures, Trent on justification)?',
    'Compare drafting and reception histories across councils: if all councils are negotiated composites later read univocally, the burden lies not in the composite but in the denial of it.',
    'If normal, the distinctive element is the post-conciliar claim to a univocal hermeneutic rather than the council''s texts, which moves the center of the analysis toward the interpretive regime as the source of the cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(composite_as_normal_conciliar_form, conceptual, 'Whether composite texts are exceptional or standard for councils.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located, and what would a sibling reading change structurally?',
    'Hold the kernel fixed and vary the reading. The continuity reading makes the magisterium beneficiary of organic development and dissenting interpreters its targets; the rupture reading makes the faithful victims of doctrinal error and traditionalist interpreters vindicated. This reading makes the magisterium a bound payer, the academy the beneficiary of irreducible complexity, and post-conciliar conflict structural.',
    'The readings differ on whether the corpus has a determinate meaning, which flips the beneficiary/victim assignment and the directionality of the institutional seat. Epsilon is not averaged across them: each reading is a separate constraint with its own value.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of kernel vatican_ii_authority; siblings are continuity_reading and rupture_reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_authority__composite_overdetermination_reading, 1965, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t1965, vatican_ii_authority__composite_overdetermination_reading, theater_ratio, 1965, 0.22).
narrative_ontology:measurement(vati_tr_t1978, vatican_ii_authority__composite_overdetermination_reading, theater_ratio, 1978, 0.3).
narrative_ontology:measurement(vati_tr_t1988, vatican_ii_authority__composite_overdetermination_reading, theater_ratio, 1988, 0.36).
narrative_ontology:measurement(vati_tr_t2005, vatican_ii_authority__composite_overdetermination_reading, theater_ratio, 2005, 0.44).
narrative_ontology:measurement(vati_tr_t2016, vatican_ii_authority__composite_overdetermination_reading, theater_ratio, 2016, 0.42).
narrative_ontology:measurement(vati_tr_t2025, vatican_ii_authority__composite_overdetermination_reading, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(vati_be_t1965, vatican_ii_authority__composite_overdetermination_reading, base_extractiveness, 1965, 0.5).
narrative_ontology:measurement(vati_be_t1978, vatican_ii_authority__composite_overdetermination_reading, base_extractiveness, 1978, 0.55).
narrative_ontology:measurement(vati_be_t1988, vatican_ii_authority__composite_overdetermination_reading, base_extractiveness, 1988, 0.6).
narrative_ontology:measurement(vati_be_t2005, vatican_ii_authority__composite_overdetermination_reading, base_extractiveness, 2005, 0.64).
narrative_ontology:measurement(vati_be_t2016, vatican_ii_authority__composite_overdetermination_reading, base_extractiveness, 2016, 0.63).
narrative_ontology:measurement(vati_be_t2025, vatican_ii_authority__composite_overdetermination_reading, base_extractiveness, 2025, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t1965, vatican_ii_authority__composite_overdetermination_reading, suppression_requirement, 1965, 0.45).
narrative_ontology:measurement(vati_su_t1978, vatican_ii_authority__composite_overdetermination_reading, suppression_requirement, 1978, 0.55).
narrative_ontology:measurement(vati_su_t1988, vatican_ii_authority__composite_overdetermination_reading, suppression_requirement, 1988, 0.68).
narrative_ontology:measurement(vati_su_t2005, vatican_ii_authority__composite_overdetermination_reading, suppression_requirement, 2005, 0.7).
narrative_ontology:measurement(vati_su_t2016, vatican_ii_authority__composite_overdetermination_reading, suppression_requirement, 2016, 0.66).
narrative_ontology:measurement(vati_su_t2025, vatican_ii_authority__composite_overdetermination_reading, suppression_requirement, 2025, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_authority__composite_overdetermination_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_authority__composite_overdetermination_reading, vatican_ii_authority__continuity_reading).
narrative_ontology:affects_constraint(vatican_ii_authority__composite_overdetermination_reading, vatican_ii_authority__rupture_reading).

% DUAL FORMULATION NOTE:
% The kernel vatican_ii_authority decomposes into three readings, each a separate constraint with its own epsilon and its own beneficiary/victim structure. This composite reading is linked to both siblings because it takes their shared premise - determinate conciliar meaning - as its object: the continuity reading's epsilon is low (the corpus as homogeneous development, magisterium as beneficiary), the rupture reading's is high (the corpus as error, faithful as victims), and this reading's sits between, with the magisterium bound and the academy benefiting. Linking them keeps contamination propagation honest: a resolution of one reading's omegas bears on the others' evidence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
