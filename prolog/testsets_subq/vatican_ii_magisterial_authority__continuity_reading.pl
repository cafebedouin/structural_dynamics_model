% ============================================================================
% CONSTRAINT STORY: vatican_ii_magisterial_authority__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_magisterial_authority__continuity_reading, []).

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
 *   constraint_id: vatican_ii_magisterial_authority__continuity_reading
 *   human_readable: Vatican II as organic development within unbroken magisterial tradition
 *   domain: ecclesiology/institutional_history/hermeneutics
 *
 * SUMMARY:
 *   The Second Vatican Council (1962-1965) produced sixteen documents that
 *   reshaped Catholic liturgy, ecclesiology, religious freedom, and the
 *   Church's relation to the world. This constraint is the continuity reading
 *   of the Council's magisterial authority: the Council is organic
 *   development within an unbroken tradition, with no rupture from the prior
 *   magisterium. On this reading the conciliar texts constrain implementation
 *   so as to preserve pre-conciliar doctrine; appeals to the 'spirit of
 *   Vatican II' are unauthorized; the Latin preservation mandate of
 *   Sacrosanctum Concilium 36 is binding; and Dignitatis Humanae's religious
 *   freedom is reconciled with the Syllabus of Errors through the
 *   thesis/hypothesis distinction or a development-of-doctrine account. The
 *   constraint is not the Council itself but the interpretive-authority
 *   arrangement that governs who may claim the Council for what. It is one of
 *   three declared readings of the vatican_ii_magisterial_authority kernel;
 *   the rupture reading and the composite-overdetermination reading are
 *   separate constraints, linked in the network.
 *
 * KEY AGENTS:
 *   - roman_magisterium: Agenda setter and beneficiary (institutional/arbitrage) - administers the Council's authoritative interpretation and collects legitimacy from the continuity framing
 *   - continuity_aligned_traditionalist_institutes: Beneficiary (organized/constrained) - communities of pre-conciliar observance whose place is legitimized by the continuity reading
 *   - postconciliar_liturgical_reformers: Primary target (organized/constrained) - bishops, periti, liturgists, and pastors whose implementation is judged unauthorized or in need of re-reading
 *   - postconciliar_lay_faithful: Primary target (powerless/constrained) - ordinary Catholics whose devotional and liturgical life was formed by the implementation now at issue
 *   - traditionalist_dissidents: Excluded (organized/constrained) - traditionalists who reject the Council's binding force and sit outside canonical regularity
 *   - conciliar_historiographers: Analytical observer (analytical/analytical) - historians who can see the drafting record, the relationes, and the competing text-weightings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_magisterial_authority__continuity_reading, 0.58).
domain_priors:suppression_score(vatican_ii_magisterial_authority__continuity_reading, 0.62).
domain_priors:theater_ratio(vatican_ii_magisterial_authority__continuity_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__continuity_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__continuity_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__continuity_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__continuity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__continuity_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_magisterial_authority__continuity_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_magisterial_authority__continuity_reading, "Vatican II as organic development within unbroken magisterial tradition").
narrative_ontology:topic_domain(vatican_ii_magisterial_authority__continuity_reading, "ecclesiology/institutional_history/hermeneutics").

domain_priors:requires_active_enforcement(vatican_ii_magisterial_authority__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_magisterial_authority__continuity_reading, '9c851b77-d524-4cd2-a071-4ddc76d9dc2b').
narrative_ontology:cs_kernel_codification('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', fixed_text).
narrative_ontology:cs_authority_grounding('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', lineage).
narrative_ontology:cs_interpretation_layer_present('9c851b77-d524-4cd2-a071-4ddc76d9dc2b').
narrative_ontology:cs_reading_relation('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', vatican_ii_magisterial_authority__rupture_reading, forecloses).
narrative_ontology:cs_reading_relation('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', vatican_ii_magisterial_authority__composite_overdetermination_reading, coexists_with).
narrative_ontology:cs_axiom('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', foundational, no_rupture_in_magisterial_transmission).
narrative_ontology:cs_axiom_status(no_rupture_in_magisterial_transmission, holdable).
narrative_ontology:cs_axiom_grounding('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', no_rupture_in_magisterial_transmission, theological).
narrative_ontology:cs_axiom('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', foundational, conciliar_texts_bind_implementation_to_prior_doctrine).
narrative_ontology:cs_axiom_status(conciliar_texts_bind_implementation_to_prior_doctrine, holdable).
narrative_ontology:cs_axiom_grounding('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', conciliar_texts_bind_implementation_to_prior_doctrine, conventional).
narrative_ontology:cs_axiom('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', secondary, spirit_of_council_claims_lack_authorization).
narrative_ontology:cs_axiom_status(spirit_of_council_claims_lack_authorization, holdable).
narrative_ontology:cs_axiom_grounding('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', spirit_of_council_claims_lack_authorization, conventional).
narrative_ontology:cs_reference_frame('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', organic_development_within_unbroken_tradition).
narrative_ontology:cs_drift_state('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', postconciliar_reception, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('9c851b77-d524-4cd2-a071-4ddc76d9dc2b', '').
narrative_ontology:cs_kernel_id(vatican_ii_magisterial_authority__continuity_reading, vatican_ii_magisterial_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__continuity_reading, roman_magisterium).
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__continuity_reading, continuity_aligned_traditionalist_institutes).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__continuity_reading, postconciliar_liturgical_reformers).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__continuity_reading, postconciliar_lay_faithful).
narrative_ontology:constraint_vindicates(vatican_ii_magisterial_authority__continuity_reading, hermeneutic_of_continuity).
narrative_ontology:constraint_vindicates(vatican_ii_magisterial_authority__continuity_reading, thesis_hypothesis_distinction).
narrative_ontology:constraint_vindicates(vatican_ii_magisterial_authority__continuity_reading, development_of_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Approves or withholds recognition of readings of the Council, licenses theologians to teach, governs liturgical permissions, and can shift emphasis among readings without formally repudiating any of them. On this reading it holds that the conciliar texts bind implementation to the preservation of prior doctrine. Its own authority rests on the Council not contradicting what was taught before, so it collects legitimacy from the continuity framing while retaining room to adjust practice.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__continuity_reading, roman_magisterium, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_magisterial_authority__continuity_reading, roman_magisterium, beneficiary).

% Communities of pre-conciliar liturgical observance whose canonical standing is justified by the claim that nothing in the Council abolished what they preserve. They receive legitimacy, access to the older rites, and a theological home from this reading. Their place depends on magisterial goodwill and can be narrowed by later legislation, so they benefit without controlling the terms of the arrangement.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__continuity_reading, continuity_aligned_traditionalist_institutes, beneficiary,
    organized, generational, constrained, global).

% Bishops, periti, liturgical commissions, and pastors who built the vernacular liturgy and the postconciliar structures on the Council's authority. On this reading their implementation must be re-read as continuous with prior doctrine, and parts of it judged unauthorized. They bear the cost of having their work reclassified; they cannot leave the Church's interpretive field without leaving the Church, though they can migrate to other readings.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__continuity_reading, postconciliar_liturgical_reformers, payer,
    organized, biographical, constrained, global).

% Ordinary Catholics whose prayer, catechesis, and parish life were formed by the postconciliar implementation. The norm is universal but its bite is delivered parish by parish: availability of the older Mass, catechetical framing of the Council, and diocesan policy all vary by place, and moving diocese does not restore a voice. They have almost no seat in the adjudication that decides what their religious life meant.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__continuity_reading, postconciliar_lay_faithful, payer,
    powerless, biographical, constrained, local).

% Traditionalists who hold that the Council taught error and that continuity claims paper over a real break. They sit outside canonical regularity or in a contested canonical status, and are excluded from the interpretive conversation even though their objections are the raw material the continuity reading must answer. Their position is a rejection of the Council's binding force rather than a reading of continuity.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__continuity_reading, traditionalist_dissidents, excluded,
    organized, generational, constrained, global).

% Historians and theologians who work through the drafting record, the relationes, and the comparative text history. They can see that the documents assemble formulations of different provenance and that implementations departed from pre-conciliar norms. They have no vote in the magisterial adjudication, but their work supplies the evidence every reading cites, and their reputations are affected by which reading is authorized.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__continuity_reading, conciliar_historiographers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_magisterial_authority__continuity_reading, roman_magisterium).
narrative_ontology:fixing_cost_class(vatican_ii_magisterial_authority__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains the identity of a living teaching tradition across a council that changed worship, ecclesiology, and the Church's stance toward other religions: it lets a community receive substantial change while holding one continuous authoritative deposit, so that conciliar decisions bind without dissolving prior commitments.
% TRANSFER_FUNCTION: Moves interpretive authority, and the legitimacy attached to it, from conciliar-era reformers, local liturgical initiative, and academic readings toward the Roman magisterium and communities aligned with pre-conciliar forms; it also shifts the burden of proof onto any implementation, which must now demonstrate continuity with prior doctrine.
% ABSENT_VOICES: Historiographers who read the drafting record as showing incompatible formulations are consulted ad hoc but not seated in the adjudication; traditionalist dissidents who reject the Council's binding force are outside canonical regularity; the postconciliar lay faithful, whose religious life was formed by the implementation now judged unauthorized, have no seat at all; Eastern Catholic churches with their own liturgical and canonical traditions are barely audible in a debate framed around the Latin rite.
% DISAPPEARANCE_RATIONALE: If the continuity reading ceased to govern interpretation, the magisterium would have to choose among asserting rupture (undermining its own indefectibility claims), accepting composite ambiguity (returning adjudication to local churches, historians, and theologians), or a traditionalist reversal. Liturgical permissions, the canonical standing of the traditionalist institutes, the licensing of theologians, and the catechetical framing of the Council would all reorganize within a generation.
% FOUNDING_PROBLEM: How a community with an authoritative deposit can receive an ecumenical council whose documents reshaped worship, religious freedom, and the Church's relation to the world, without either rejecting the council or severing continuity with the magisterium that preceded it.
% FOUNDING_PROBLEM_CORROBORATION: The magisterium attests that the problem is interpretive and substantially solved, but that attestation comes from inside the beneficiary set. Outside it, historians of the drafting commissions document both genuinely new formulations (notably on religious freedom) and continuity claims in the relationes; traditionalist theologians hold that the problem was never solved because the council taught error; postconciliar theologians hold that it was solved by renewal rather than continuity. No party outside the beneficiary set attests the continuity resolution as such.
narrative_ontology:disappearance_verdict(vatican_ii_magisterial_authority__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_magisterial_authority__continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_magisterial_authority__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_magisterial_authority__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_magisterial_authority__continuity_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_magisterial_authority__continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_magisterial_authority__continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_magisterial_authority__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the arrangement reallocates interpretive authority and requires a lived reform to be re-read, which is a real cost, but it also performs a genuine coordination service by holding one authoritative tradition across a council that changed a great deal. Suppression is 0.62 rather than higher because compliance is largely internalized through religious submission and professional formation rather than imposed by force; it is nonetheless real, running through theological licensing, liturgical permissions, and canonical discipline. Theater is 0.45: the hermeneutical labor is genuine but its success is exactly what the siblings dispute, and part of what the arrangement does is retrospective harmonization. Accessibility collapse is 0.55 because the sibling readings stay accessible in academic work and in traditionalist and progressive subcultures even where they are not authorized. Resistance is 0.60, arriving from both directions at once: traditionalists find continuity insufficient, reformers find it a retraction, and historians find the text-history awkward. The temporal record is non-monotonic: the reading was marginal in the first postconciliar decades, was reasserted from the late 1970s, peaked in the 2005-2013 formalization, and was rebalanced afterward (the 2021 restrictions on the older Mass cut against the traditionalist institutes while the continuity framing itself remained official). All three series share one grid (0, 12, 24, 36, 48, 60 years from the Council's close) so that no metric's end-state value is substituted into an earlier row.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterium's seat the arrangement is a service of unity: it prevents a council from being read as a repudiation of the faith once delivered. From the reformers' seat the same structure is a retroactive disciplining of a legitimately received council, in which the implementation that shaped two generations is reclassified as unauthorized. From the continuity-aligned institutes' seat it is a lifeline that can be narrowed at will. From the dissidents' seat it is a cover for a rupture that ought to be named as error. The engine computes these divergences from the seats' power and exit data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The Roman magisterium is the beneficiary: it administers the interpretation and its authority is preserved by the continuity framing, with arbitrage-grade freedom to shift emphasis. The continuity-aligned traditionalist institutes are beneficiaries with constrained exit: they collect legitimacy but do not control the terms, so their position sits nearer the middle than the magisterium's. The postconciliar liturgical reformers and the lay faithful are the target seats: they bear the costs and cannot leave the interpretive field without leaving the Church, with the lay seat nearer the full-target end because it has the least voice and the least mobility. Traditionalist dissidents are excluded rather than coordinated: they neither collect from the arrangement nor are disciplined by it in the same way, and their exclusion is part of what it maintains. The historiographers are analytical: they hold no stake in the outcome as a matter of faith but supply the evidence every reading cites.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has a real coordination core: without an authoritative account of how a council relates to prior teaching, a tradition either rejects its own councils or dissolves into factions. That core argues against reading the arrangement as pure extraction. But it also persists well past the settlement of the question: the texts are fixed, the drafting record is open, and the parties have not converged. The R5 mismatch discipline is the relevant test: a founding problem declared dead while the world would plainly rearrange without the arrangement is the capture signature. Here the status is declared contested rather than dead, because the parties genuinely dispute whether the problem was solved in 1965, in 2005, or not at all. The continuity reading's distinctive risk is that it can convert a contested interpretation into an administrative fact; the composite reading is the standing evidence that the texts alone do not settle it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Is the continuity reading forced by the conciliar texts, or is it one selection among the kernel''s sibling readings (rupture, composite overdetermination) that the same texts also support?',
    'Line-by-line comparison of conciliar formulations with pre-conciliar magisterial statements; archival study of the drafting commissions'' relationes; the magisterium''s own authoritative adjudication. The sibling readings instantiate the same kernel with different weightings of the same texts.',
    'If the texts underdetermine the reading, the continuity reading''s authority is institutional rather than textual, and its effective extraction is higher than the authored base value suggests because the justification is thinner than claimed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Whether this reading is text-forced or interpreter-selected among the kernel''s sibling readings.').

omega_variable(
    thesis_hypothesis_reconciliation,
    'Does the thesis/hypothesis distinction, or a development-of-doctrine account, genuinely reconcile Dignitatis Humanae with the Syllabus of Errors, or does it redescribe the conflict?',
    'Historical analysis of the Syllabus''s condemned propositions in their original context against DH 1-2; assessment of whether the distinction is a legitimate doctrinal category or an ad hoc harmonization; comparison with the composite reading''s claim that the texts encode incompatible visions.',
    'If the reconciliation fails, religious freedom marks a genuine discontinuity and the continuity reading collapses at that point toward the rupture or composite reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(thesis_hypothesis_reconciliation, conceptual, 'Whether religious freedom is reconciled with the Syllabus or merely redescribed.').

omega_variable(
    spirit_claims_authorization,
    'Are ''spirit of Vatican II'' claims unauthorized, or do they name the Council''s own intention (aggiornamento, ressourcement, the pastoral self-designation) that the continuity reading underweights?',
    'Examination of the Council''s own vocabulary and of Paul VI''s closing allocutions; comparison of the texts'' pastoral self-designation with the continuity reading''s claim that they constrain implementation to preserve prior doctrine.',
    'If the spirit-claims are authorized by the Council''s own intention, the continuity reading''s suppression of them is extraction rather than coordination, and the claimed type moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(spirit_claims_authorization, empirical, 'Whether the Council''s own intention authorizes the readings this reading deauthorizes.').

omega_variable(
    sc36_binding_force,
    'Is the Latin preservation mandate of Sacrosanctum Concilium 36 binding on later liturgical legislation, given section 54''s authorization of vernacular extension?',
    'Canonical analysis of SC 36 and 54 together with the postconciliar instructions and later legislation; magisterial statements on the Council''s authority for the reform.',
    'If section 36 is binding as this reading holds, the vernacular reform was ultra vires and the cost imposed on postconciliar liturgical communities is restorative; if not, the reading imposes a retroactive discipline on a legitimate development.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sc36_binding_force, empirical, 'Whether the Latin mandate binds later liturgical legislation.').

omega_variable(
    lineage_claim_as_extraction_mechanism,
    'Is the magisterium''s lineage-based authority claim a genuine transmission of tradition, or is it the mechanism by which interpretive authority is concentrated?',
    'Counterfactual analysis: how would the magisterium''s authority change if it acknowledged discontinuity? Compare with the historical behavior of the interpretive apparatus across the Council''s reception.',
    'If lineage is the mechanism of concentration, then the commitment-system reading should treat authority_grounding as extraction rather than lineage, and the constraint''s classification shifts toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(lineage_claim_as_extraction_mechanism, conceptual, 'Whether lineage grounds authority or masks its concentration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_magisterial_authority__continuity_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t0, vatican_ii_magisterial_authority__continuity_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(vati_tr_t12, vatican_ii_magisterial_authority__continuity_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(vati_tr_t24, vatican_ii_magisterial_authority__continuity_reading, theater_ratio, 24, 0.28).
narrative_ontology:measurement(vati_tr_t36, vatican_ii_magisterial_authority__continuity_reading, theater_ratio, 36, 0.36).
narrative_ontology:measurement(vati_tr_t48, vatican_ii_magisterial_authority__continuity_reading, theater_ratio, 48, 0.44).
narrative_ontology:measurement(vati_tr_t60, vatican_ii_magisterial_authority__continuity_reading, theater_ratio, 60, 0.45).

% Extraction over time
narrative_ontology:measurement(vati_be_t0, vatican_ii_magisterial_authority__continuity_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(vati_be_t12, vatican_ii_magisterial_authority__continuity_reading, base_extractiveness, 12, 0.3).
narrative_ontology:measurement(vati_be_t24, vatican_ii_magisterial_authority__continuity_reading, base_extractiveness, 24, 0.45).
narrative_ontology:measurement(vati_be_t36, vatican_ii_magisterial_authority__continuity_reading, base_extractiveness, 36, 0.55).
narrative_ontology:measurement(vati_be_t48, vatican_ii_magisterial_authority__continuity_reading, base_extractiveness, 48, 0.65).
narrative_ontology:measurement(vati_be_t60, vatican_ii_magisterial_authority__continuity_reading, base_extractiveness, 60, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t0, vatican_ii_magisterial_authority__continuity_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(vati_su_t12, vatican_ii_magisterial_authority__continuity_reading, suppression_requirement, 12, 0.4).
narrative_ontology:measurement(vati_su_t24, vatican_ii_magisterial_authority__continuity_reading, suppression_requirement, 24, 0.5).
narrative_ontology:measurement(vati_su_t36, vatican_ii_magisterial_authority__continuity_reading, suppression_requirement, 36, 0.55).
narrative_ontology:measurement(vati_su_t48, vatican_ii_magisterial_authority__continuity_reading, suppression_requirement, 48, 0.58).
narrative_ontology:measurement(vati_su_t60, vatican_ii_magisterial_authority__continuity_reading, suppression_requirement, 60, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_magisterial_authority__continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_magisterial_authority__continuity_reading, vatican_ii_magisterial_authority__rupture_reading).
narrative_ontology:affects_constraint(vatican_ii_magisterial_authority__continuity_reading, vatican_ii_magisterial_authority__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% The kernel vatican_ii_magisterial_authority decomposes into three readings, each a separate constraint with its own extractiveness, beneficiary set, and type: continuity_reading (this story), rupture_reading, and composite_overdetermination_reading. They share a referent (the Council's authority relative to the prior magisterium) but differ in what they take the texts to mean, so their values are authored independently rather than averaged. Each sibling id is a decomposition of the same kernel; none of them is a measurement of this one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
