% ============================================================================
% CONSTRAINT STORY: vatican_ii_magisterial_authority__composite_overdetermination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_magisterial_authority__composite_overdetermination_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: vatican_ii_magisterial_authority__composite_overdetermination_reading
 *   human_readable: Vatican II Magisterial Authority as Overdetermined Composite
 *   domain: ecclesiology/institutional_history/hermeneutics
 *
 * SUMMARY:
 *   Vatican II's magisterial authority is analyzed here as an overdetermined
 *   composite: the council's formulations were drafted to secure
 *   supermajority assent by encoding more than one ecclesiology in the same
 *   text. The result is a standing arrangement in which the same passages
 *   authorize incompatible ecclesial visions, while the practical authority
 *   to decide which vision governs migrates to the offices that interpret and
 *   enforce. This story treats implementation divergence as a structural
 *   feature of the composite, not as a failure of reception, and treats the
 *   ten-to-twelve percent negative votes on contested schemata as evidence of
 *   unresolved theological incompatibility embedded in the final documents.
 *   The claimed type is tangled_rope: a genuine coordination function (a
 *   shared authoritative corpus that keeps a global church in communion)
 *   operates together with asymmetric interpretive authority; the metrics
 *   describe how extractive and performative that operation became over the
 *   interval.
 *
 * KEY AGENTS:
 *   - curial_hermeneutical_offices: institutional seat that administers interpretation; this reading locates effective authority here.
 *   - conciliar_majority_architects: organized coalition whose compromise formulations secured supermajorities; gains legitimacy but does not administer interpretation.
 *   - local_episcopal_conferences: organized receivers with implementation latitude, constrained by curial correction.
 *   - rejection_minority_bishops: organized dissenters whose objections were absorbed into the texts they voted against; bear the settlement's costs.
 *   - traditionalist_clergy_communities: moderate, identity-locked communities that reject the council as rupture and bear canonical sanctions.
 *   - lay_faithful: powerless recipients of divergent implementations; bear the confusion without adjudicative standing.
 *   - women_religious_superiors: organized auditors without a vote; excluded from formal decision though affected by the texts.
 *   - historians_of_vatican_ii: analytical observer of drafting records and reception.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_magisterial_authority__composite_overdetermination_reading, 0.62).
domain_priors:suppression_score(vatican_ii_magisterial_authority__composite_overdetermination_reading, 0.45).
domain_priors:theater_ratio(vatican_ii_magisterial_authority__composite_overdetermination_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__composite_overdetermination_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__composite_overdetermination_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__composite_overdetermination_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_magisterial_authority__composite_overdetermination_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_magisterial_authority__composite_overdetermination_reading, "Vatican II Magisterial Authority as Overdetermined Composite").
narrative_ontology:topic_domain(vatican_ii_magisterial_authority__composite_overdetermination_reading, "ecclesiology/institutional_history/hermeneutics").

domain_priors:requires_active_enforcement(vatican_ii_magisterial_authority__composite_overdetermination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_magisterial_authority__composite_overdetermination_reading, '1030cfd4-002e-49fc-807d-4903732e8530').
narrative_ontology:cs_kernel_codification('1030cfd4-002e-49fc-807d-4903732e8530', fixed_text).
narrative_ontology:cs_authority_grounding('1030cfd4-002e-49fc-807d-4903732e8530', extraction).
narrative_ontology:cs_interpretation_layer_present('1030cfd4-002e-49fc-807d-4903732e8530').
narrative_ontology:cs_reading_relation('1030cfd4-002e-49fc-807d-4903732e8530', vatican_ii_magisterial_authority__continuity_reading, influences).
narrative_ontology:cs_reading_relation('1030cfd4-002e-49fc-807d-4903732e8530', vatican_ii_magisterial_authority__rupture_reading, influences).
narrative_ontology:cs_axiom('1030cfd4-002e-49fc-807d-4903732e8530', foundational, conciliar_texts_are_overdetermined_composites).
narrative_ontology:cs_axiom_status(conciliar_texts_are_overdetermined_composites, holdable).
narrative_ontology:cs_axiom_grounding('1030cfd4-002e-49fc-807d-4903732e8530', conciliar_texts_are_overdetermined_composites, empirically_contingent).
narrative_ontology:cs_axiom('1030cfd4-002e-49fc-807d-4903732e8530', foundational, hermeneutical_control_is_the_locus_of_authority).
narrative_ontology:cs_axiom_status(hermeneutical_control_is_the_locus_of_authority, holdable).
narrative_ontology:cs_axiom_grounding('1030cfd4-002e-49fc-807d-4903732e8530', hermeneutical_control_is_the_locus_of_authority, conventional).
narrative_ontology:cs_created_at('1030cfd4-002e-49fc-807d-4903732e8530', '').
narrative_ontology:cs_kernel_id(vatican_ii_magisterial_authority__composite_overdetermination_reading, vatican_ii_magisterial_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__composite_overdetermination_reading, curial_hermeneutical_offices).
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__composite_overdetermination_reading, conciliar_majority_architects).
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__composite_overdetermination_reading, local_episcopal_conferences).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__composite_overdetermination_reading, rejection_minority_bishops).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__composite_overdetermination_reading, traditionalist_clergy_communities).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__composite_overdetermination_reading, lay_faithful).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the conciliar corpus: reviews theological publications, issues clarifications, approves liturgical implementations, and supplies the default interpretation when disputes arise. Because the texts sustain more than one reading, its adjudication function is continuously needed, and its standing grows from that need. It is part of the interpretive machinery rather than a subject of it.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, curial_hermeneutical_offices, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_magisterial_authority__composite_overdetermination_reading, curial_hermeneutical_offices, beneficiary).

% Drafted the compromise formulations and assembled the supermajorities that passed them. Their theological priorities are encoded in at least one readable strand of each contested text, but they do not administer postconciliar interpretation. They gain legitimacy from the settlement without controlling its application.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, conciliar_majority_architects, beneficiary,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_magisterial_authority__composite_overdetermination_reading, conciliar_majority_architects, agenda_setter).

% Receive the texts and implement them within national or regional theological cultures. The ambiguity gives them latitude to emphasize one ecclesiology in one province and another elsewhere; they gain room from the composite while bearing the cost of divergent reception and periodic curial correction.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, local_episcopal_conferences, beneficiary,
    organized, generational, constrained, national).

% Voted against key schemata, roughly ten to twelve percent on contested votes. Their objections are embedded in the final texts as one strand, but the settlement was not resolved in their favor. They bear the cost of living under interpretations they rejected; exit means schism, silence, or irregular status, and their ecclesial identity binds them to the body they dissent from.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, rejection_minority_bishops, payer,
    organized, generational, constrained, global).

% Reject the council's formulations as a break with prior teaching and operate in irregular canonical status. They bear sanctions and suspicion, yet their existence is evidence that the final texts encode unresolved incompatibility. Leaving would abandon the tradition they claim to defend, so their exit is identity-locked.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, traditionalist_clergy_communities, payer,
    moderate, generational, identity_locked, global).

% Receive divergent implementations of the same council: parish liturgies, catechesis, and moral teaching vary by diocese and faction. They lack the theological training or institutional standing to adjudicate which reading is authoritative, and they bear the confusion and polarization that the composite encodes.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, lay_faithful, payer,
    powerless, biographical, constrained, local).

% Attended the council as auditors and led large congregations, but had no vote. Conciliar texts on religious life and on the laity were drafted without their formal consent. They are in the conversation without being in the decision, and would contest the clerical framing of their own vocation.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, women_religious_superiors, excluded,
    organized, generational, constrained, global).

% Analyze drafting records, vote tallies, and reception history. They neither gain nor pay under the arrangement; their analytical seat can see the composite structure but does not exercise interpretive authority.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__composite_overdetermination_reading, historians_of_vatican_ii, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_magisterial_authority__composite_overdetermination_reading, curial_hermeneutical_offices).
narrative_ontology:fixing_cost_class(vatican_ii_magisterial_authority__composite_overdetermination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces a shared authoritative teaching that lets a global church remain in communion while multiple theological schools assent to the same texts; the composite formulations let each school find its position encoded.
% TRANSFER_FUNCTION: Moves interpretive authority from the conciliar assembly and its texts toward the offices and factions that adjudicate meaning; the costs of unresolved incompatibility are borne by the rejection minority, traditionalist communities, and ordinary faithful who must live under readings they did not choose.
% ABSENT_VOICES: Women religious superiors had no vote; lay women and the faithful generally had no deliberative seat; Eastern Catholic churches and non-Catholic observers could speak but not decide. The rejection minority was present but not in control of implementation. They would contest the claim that the council's meaning is settled.
% DISAPPEARANCE_RATIONALE: If the conciliar corpus and the magisterial apparatus that interprets it vanished overnight, Catholic identity, liturgy, theological education, and episcopal governance would reorganize around other authorities and texts; the multiple readings now held together by the composite would separate into distinct communities.
% FOUNDING_PROBLEM: How to address a worldwide church after the mid-twentieth century with authoritative teaching on liturgy, ecclesiology, religious freedom, and the church's relation to the modern world while preserving communion across incompatible theological parties.
% FOUNDING_PROBLEM_CORROBORATION: The Acta Synodalia, drafting records, and recorded negative votes attest the compromise structure from outside the curial offices that administer it; rejection-minority bishops and traditionalist communities attest that the theological incompatibility remains unresolved; historians of the council corroborate both. No party outside the benefiting interpretive offices attests that the council's meaning is fully settled.
narrative_ontology:disappearance_verdict(vatican_ii_magisterial_authority__composite_overdetermination_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_magisterial_authority__composite_overdetermination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_magisterial_authority__composite_overdetermination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_magisterial_authority__composite_overdetermination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_magisterial_authority__composite_overdetermination_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_magisterial_authority__composite_overdetermination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_magisterial_authority__composite_overdetermination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_magisterial_authority__composite_overdetermination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.62) because the composite transfers interpretive authority to those who adjudicate meaning, and because the costs of unresolved incompatibility fall on seats that cannot set the terms. Suppression is 0.45: the arrangement disciplines through canonical status, appointments, and doctrinal review rather than physical force; alternatives remain partly available in traditionalist bodies, local variation, and secular exit. Theater is 0.55 because a substantial share of activity is the repeated performance of hermeneutical fidelity: appeals to the spirit of the council, authoritative clarifications that restate rather than resolve, and commemorative claims that the meaning is settled. Accessibility collapse is 0.55: once the composite is understood, the possibility of a single plain meaning collapses, but alternative ecclesial homes and interpretations remain. Resistance is 0.45: the rejection minority, traditionalist communities, and some local churches actively contest the governing interpretation. Measurements use one shared time grid so every tracked metric is authored at every point; the final values match the base_properties scalars. Claim and metrics are authored independently: the tangled_rope claim reflects the genuine coordination function, while the metrics record asymmetric and increasingly performative operation.
 *
 * PERSPECTIVAL GAP:
 *   From the curial seat the composite appears as a service of unity: because the texts are ambiguous, someone must adjudicate, and that office understands itself as faithful to the council. From the rejection minority's seat the same structure appears as a settlement imposed after their objections were absorbed into a text that can be read against them. From the lay seat the composite appears as divergent parishes and competing authorities with no accessible way to decide. The engine computes these seat differences from power, exit, and role; the narrative does not assign a final verdict among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The curial offices sit near the beneficiary end: they collect interpretive authority and have arbitrage-grade exit because they are part of the interpretive machinery. The conciliar majority architects are beneficiaries without administrative control: their legacy gains legitimacy from the composite, but they do not hold current interpretive office. Local episcopal conferences are partial beneficiaries: ambiguity gives them implementation latitude, yet they remain constrained by curial correction. The rejection minority, traditionalist communities, and lay faithful sit near the target end: they bear the costs of the settlement and have constrained or identity-locked exit. Traditionalist communities are the most target-like because their Catholic identity binds them to the tradition they say the council betrayed; lay faithful are target-like but powerless. No overrides are needed; the beneficiary and victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The composite is not classified as a snare because the coordination function is real: the same corpus sustains global communion, shared liturgy, and a common doctrinal vocabulary that no party could replace cheaply. It is not a rope because the coordination is not symmetric: interpretive authority is concentrated, and the costs of unresolved incompatibility fall unevenly. The mandate of the council has not simply expired; it persists in a form whose ambiguity continues to require administration. If the founding problem is judged dead while the arrangement persists, the mismatch would indicate capture; the story marks the status as contested because the parties dispute whether the council resolved or encoded the problem. The tangled_rope reading keeps that ambiguity visible instead of collapsing it into either pure coordination or pure extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of Vatican II''s magisterial authority structurally located?',
    'Compare the same conciliar passages under the continuity and rupture readings; identify which seats, beneficiaries, and authority claims each reading assigns.',
    'If the readings differ only in observer valuation, the kernel is an observer axis; if they assign different loci of authority and different victim sets, the composite reading is structurally distinct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this constraint is the composite_overdetermination_reading of kernel vatican_ii_magisterial_authority.').

omega_variable(
    intentionality_of_ambiguity,
    'Were the ambiguous conciliar formulations deliberately overdetermined to secure supermajority votes, or did they emerge from ordinary drafting compromise?',
    'Drafting history: relatio clauses, modi responses, periti correspondence, and vote tallies on contested schemata.',
    'Deliberate overdetermination supports the composite reading; accidental ambiguity would strengthen the continuity or rupture reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intentionality_of_ambiguity, empirical, 'Whether the composite encoding was designed or emergent.').

omega_variable(
    negative_vote_interpretation,
    'Do the ten-to-twelve percent negative votes on key schemata indicate unresolved theological incompatibility embedded in the final texts, or ordinary conciliar dissent?',
    'Analysis of the written modi and the theological positions of the negative voters against the final text''s formulations.',
    'If the negative voters'' objections track the other encoded strand, the final texts encode incompatibility rather than a settled majority position.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(negative_vote_interpretation, empirical, 'Whether the negative votes signal embedded incompatibility.').

omega_variable(
    hermeneutical_control_locus,
    'Is authoritative interpretation actually exercised by the Roman Curia, the pope, local bishops, or the texts'' historical meaning?',
    'Trace which interpretations were enforced in appointments, censures, liturgical approvals, and reception over the interval.',
    'If curial offices capture interpretation, the extraction is concentrated; if local conferences retain latitude, the constraint is more coordinated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hermeneutical_control_locus, empirical, 'Where effective interpretive authority sits.').

omega_variable(
    composite_vs_single_meaning,
    'Can the conciliar corpus be read as a single coherent ecclesiology, or only as a composite of incompatible strands?',
    'Systematic comparison of the major constitutions'' ecclesiological claims; test whether a single model satisfies all texts without equivocation.',
    'If a single coherent model exists, the composite reading collapses into one of the siblings; if not, the composite reading is vindicated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(composite_vs_single_meaning, conceptual, 'Whether the corpus admits a single coherent reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_magisterial_authority__composite_overdetermination_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t0, vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(vati_tr_t10, vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(vati_tr_t20, vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement(vati_tr_t30, vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 30, 0.45).
narrative_ontology:measurement(vati_tr_t40, vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 40, 0.5).
narrative_ontology:measurement(vati_tr_t50, vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 50, 0.54).
narrative_ontology:measurement(vati_tr_t60, vatican_ii_magisterial_authority__composite_overdetermination_reading, theater_ratio, 60, 0.55).

% Extraction over time
narrative_ontology:measurement(vati_be_t0, vatican_ii_magisterial_authority__composite_overdetermination_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(vati_be_t10, vatican_ii_magisterial_authority__composite_overdetermination_reading, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(vati_be_t20, vatican_ii_magisterial_authority__composite_overdetermination_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(vati_be_t30, vatican_ii_magisterial_authority__composite_overdetermination_reading, base_extractiveness, 30, 0.58).
narrative_ontology:measurement(vati_be_t40, vatican_ii_magisterial_authority__composite_overdetermination_reading, base_extractiveness, 40, 0.6).
narrative_ontology:measurement(vati_be_t50, vatican_ii_magisterial_authority__composite_overdetermination_reading, base_extractiveness, 50, 0.62).
narrative_ontology:measurement(vati_be_t60, vatican_ii_magisterial_authority__composite_overdetermination_reading, base_extractiveness, 60, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t0, vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(vati_su_t10, vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 10, 0.3).
narrative_ontology:measurement(vati_su_t20, vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 20, 0.38).
narrative_ontology:measurement(vati_su_t30, vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 30, 0.42).
narrative_ontology:measurement(vati_su_t40, vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 40, 0.45).
narrative_ontology:measurement(vati_su_t50, vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 50, 0.46).
narrative_ontology:measurement(vati_su_t60, vatican_ii_magisterial_authority__composite_overdetermination_reading, suppression_requirement, 60, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_magisterial_authority__composite_overdetermination_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_magisterial_authority__composite_overdetermination_reading, vatican_ii_magisterial_authority__continuity_reading).
narrative_ontology:affects_constraint(vatican_ii_magisterial_authority__composite_overdetermination_reading, vatican_ii_magisterial_authority__rupture_reading).

% DUAL FORMULATION NOTE:
% The kernel vatican_ii_magisterial_authority decomposes into three readings: continuity, rupture, and composite overdetermination. They share the same referent, the standing conciliar magisterial arrangement, but author different extractiveness because each reading assesses that arrangement by its own lights. This reading treats both sibling readings as encoded strands rather than as the council's single meaning.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
