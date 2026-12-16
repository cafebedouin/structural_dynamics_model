% ============================================================================
% CONSTRAINT STORY: vatican_ii_doctrinal_authority__composite_overdetermination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_doctrinal_authority__composite_overdetermination_reading, []).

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
 *   constraint_id: vatican_ii_doctrinal_authority__composite_overdetermination_reading
 *   human_readable: Vatican II Unified Reform Package as Doctrinal Authority (Composite Overdetermination Reading)
 *   domain: religious/institutional/hermeneutic
 *
 * SUMMARY:
 *   The Second Vatican Council (1962-65) produced sixteen documents across
 *   liturgical, ecclesiological, ecumenical, and political-religious domains.
 *   This story is one reading of the contested kernel
 *   vatican_ii_doctrinal_authority: the composite-overdetermination reading,
 *   which holds that 'Vatican II' names a convergence of structurally
 *   distinct shifts packaged as a single reform, and that the
 *   continuity/rupture dispute is a category error because each component
 *   exhibits a different degree of change and a different extractiveness. The
 *   standing arrangement under contest is the unified-package framing of
 *   conciliar authority and the interpretive enforcement that maintains it.
 *   The extractiveness authored here is assessed for that arrangement by this
 *   reading's own lights, not for the component-wise alternative the reading
 *   would prefer. The claim (tangled rope) and the metrics are authored
 *   independently: the reading believes the arrangement does real
 *   coordination work and also extracts asymmetrically, and the numbers say
 *   what the historical record says.
 *
 * KEY AGENTS:
 *   - papal_magisterium: agenda setter (institutional/constrained) - authentic interpreter of the package
 *   - roman_curia_offices: agenda setter (institutional/constrained) - administrative enforcement apparatus
 *   - conciliar_interpretive_class: beneficiary (organized/arbitrage) - authorized explainers of the documents
 *   - national_episcopal_conferences: beneficiary + payer (organized/constrained) - implementers who gained capacity
 *   - traditionalist_communities: payer (organized/identity_locked) - bear canonical and sacramental costs
 *   - progressive_reform_networks: payer (moderate/constrained) - bounded by the texts they champion
 *   - lay_catholic_faithful: payer (powerless/trapped) - receive the package without interlocutory standing
 *   - eastern_orthodox_observers: excluded (organized/mobile) - consulted but not seated at adjudication
 *   - conciliar_historians: analytical observer - reconstruct the drafting record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__composite_overdetermination_reading, 0.58).
domain_priors:suppression_score(vatican_ii_doctrinal_authority__composite_overdetermination_reading, 0.62).
domain_priors:theater_ratio(vatican_ii_doctrinal_authority__composite_overdetermination_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__composite_overdetermination_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__composite_overdetermination_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__composite_overdetermination_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_doctrinal_authority__composite_overdetermination_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_doctrinal_authority__composite_overdetermination_reading, "Vatican II Unified Reform Package as Doctrinal Authority (Composite Overdetermination Reading)").
narrative_ontology:topic_domain(vatican_ii_doctrinal_authority__composite_overdetermination_reading, "religious/institutional/hermeneutic").

domain_priors:requires_active_enforcement(vatican_ii_doctrinal_authority__composite_overdetermination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_doctrinal_authority__composite_overdetermination_reading, '7f012a05-cdff-4ea2-896b-686e4a8d3038').
narrative_ontology:cs_kernel_codification('7f012a05-cdff-4ea2-896b-686e4a8d3038', fixed_text).
narrative_ontology:cs_authority_grounding('7f012a05-cdff-4ea2-896b-686e4a8d3038', lineage).
narrative_ontology:cs_interpretation_layer_present('7f012a05-cdff-4ea2-896b-686e4a8d3038').
narrative_ontology:cs_reading_relation('7f012a05-cdff-4ea2-896b-686e4a8d3038', vatican_ii_doctrinal_authority__continuity_reading, influences).
narrative_ontology:cs_reading_relation('7f012a05-cdff-4ea2-896b-686e4a8d3038', vatican_ii_doctrinal_authority__rupture_progressive_reading, coexists_with).
narrative_ontology:cs_reading_relation('7f012a05-cdff-4ea2-896b-686e4a8d3038', vatican_ii_doctrinal_authority__rupture_traditionalist_reading, coexists_with).
narrative_ontology:cs_axiom('7f012a05-cdff-4ea2-896b-686e4a8d3038', foundational, component_wise_epsilon_independence).
narrative_ontology:cs_axiom_status(component_wise_epsilon_independence, holdable).
narrative_ontology:cs_axiom_grounding('7f012a05-cdff-4ea2-896b-686e4a8d3038', component_wise_epsilon_independence, empirically_contingent).
narrative_ontology:cs_axiom('7f012a05-cdff-4ea2-896b-686e4a8d3038', foundational, negotiated_ambiguity_is_structural).
narrative_ontology:cs_axiom_status(negotiated_ambiguity_is_structural, holdable).
narrative_ontology:cs_axiom_grounding('7f012a05-cdff-4ea2-896b-686e4a8d3038', negotiated_ambiguity_is_structural, conventional).
narrative_ontology:cs_reference_frame('7f012a05-cdff-4ea2-896b-686e4a8d3038', composite_structural_shift_framework).
narrative_ontology:cs_drift_state('7f012a05-cdff-4ea2-896b-686e4a8d3038', contemporary_magisterial_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7f012a05-cdff-4ea2-896b-686e4a8d3038', '').
narrative_ontology:cs_kernel_id(vatican_ii_doctrinal_authority__composite_overdetermination_reading, vatican_ii_doctrinal_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__composite_overdetermination_reading, papal_magisterium).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__composite_overdetermination_reading, roman_curia_offices).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__composite_overdetermination_reading, conciliar_interpretive_class).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__composite_overdetermination_reading, national_episcopal_conferences).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__composite_overdetermination_reading, traditionalist_communities).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__composite_overdetermination_reading, progressive_reform_networks).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__composite_overdetermination_reading, lay_catholic_faithful).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__composite_overdetermination_reading, national_episcopal_conferences).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the office that adjudicates what counts as the council's authentic interpretation. It convenes synods, issues motu proprios, approves liturgical books, and can declare a reading of the documents binding or a practice abrogated. Every component dispute is routed back to it for a single verdict, so it must simultaneously maintain continuity with the pre-conciliar past and deliver the reform's promised goods. Exit would mean abandoning the office's own claim to be the council's interpreter.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, papal_magisterium, agenda_setter,
    institutional, generational, constrained, global).

% The dicasteries that administer the conciliar texts: reviewing liturgical translations, examining theologians, supervising religious institutes, and processing requests for the older rites. They issue the responses, notifications, and permissions through which the package is applied day to day. They gain jurisdiction from the fact that the package must be interpreted centrally, and they bear the cost of defending components they did not draft.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, roman_curia_offices, agenda_setter,
    institutional, generational, constrained, global).

% The periti, theological consultors, and academic conciliar scholars who drafted the texts and then became their authorized explainers. They hold the interpretive capital of knowing the drafting history, and their careers move with their ability to render the package coherent. They can move between universities, seminaries, and commissions, and their value rises when the aggregate framing is contested.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, conciliar_interpretive_class, beneficiary,
    organized, biographical, arbitrage, global).

% Bodies that receive the package and must implement it: catechetical programs, liturgical translations, seminary curricula, and the pastoral handling of dissenters in their territories. They gained governing capacity from the council's teaching on collegiality while bearing the local cost of every component's unpopularity. Their room to deviate is bounded by the same texts that empower them.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, national_episcopal_conferences, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(vatican_ii_doctrinal_authority__composite_overdetermination_reading, national_episcopal_conferences, payer).

% Communities attached to the pre-conciliar Mass, catechism, and disciplines, ranging from societies in irregular canonical standing to communities in full communion using the older rites. They bear canonical penalties, restricted sacramental access, and the burden of proving loyalty while rejecting parts of the package. Their identity is constituted by the continuity claim, so leaving the dispute would mean leaving who they are.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, traditionalist_communities, payer,
    organized, generational, identity_locked, global).

% Theologians, religious, and pastoral networks formed by the council's promises of collegiality, religious freedom, and a renewed church-world relationship. They bear the gap between the texts' opening and the later disciplinary consolidation, and they are bounded by the same documents when they argue beyond them. They can remain, dissent, or leave for another institution, but their life's work is indexed to these texts.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, progressive_reform_networks, payer,
    moderate, biographical, constrained, global).

% The ordinary Catholics who received the liturgical change, the new catechesis, and the ensuing disputes without being consulted as interlocutors. They carry the practical cost of every component's uncertainty and the sacramental cost of departure. Exit is formally available and practically heavy: leaving means losing a communal, ritual, and family world.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, lay_catholic_faithful, payer,
    powerless, biographical, trapped, global).

% Orthodox churches and theologians who were invited observers and remain outside the communion. They are the council's intended ecumenical interlocutor, and their judgment of the council shapes whether the ecumenical component succeeds. They are not bound by the package and can withdraw from dialogue at low cost; their exclusion from adjudication is what keeps their voice consultative.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, eastern_orthodox_observers, excluded,
    organized, generational, mobile, global).

% Academic historians and theologians of the council, working from the Acta Synodalia, diaries, and archives. They neither collect nor pay in the doctrinal sense; they reconstruct what the documents actually did, and their reconstructions feed every other seat's arguments.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__composite_overdetermination_reading, conciliar_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_doctrinal_authority__composite_overdetermination_reading, papal_magisterium).
narrative_ontology:fixing_cost_class(vatican_ii_doctrinal_authority__composite_overdetermination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common authoritative reference for a global communion that otherwise has no way to settle disputes without infinite regress: a shared body of teaching, a shared liturgical form, and a shared credential for ministry.
% TRANSFER_FUNCTION: Moves interpretive authority and legitimacy upward to the magisterium, the curia, and the authorized interpretive class, and moves compliance labor, liturgical disruption, and the cost of unresolved ambiguity downward to bishops, clergy, religious, and laity who must live inside the package.
% ABSENT_VOICES: Lay Catholics who experienced the liturgical change as imposed rather than received; Eastern Catholic churches and Orthodox interlocutors whose traditions the ecclesiology invokes but whose participation was consultative; women religious whose congregations were restructured after the council by mandates they did not author. They sit outside the drafting commissions and outside the interpretive offices that adjudicate the package.
% DISAPPEARANCE_RATIONALE: If the unified-package framing vanished overnight, each component would be adjudicated on its own record: liturgical reform, religious freedom, ecumenical discipline, and ecclesiology would find separate authorities and separate constituencies. The magisterium would lose the single object it authenticates; traditionalists and progressives would both gain the ability to accept some components and reject others. That is a substantial rearrangement of the church's institutional adjudication, not a null change.
% FOUNDING_PROBLEM: How to reconcile a church claiming unchanging doctrinal authority with a century of historical criticism, liturgical movement, ecumenical pressure, and the collapse of the political Catholicism that had organized it, without formally conceding that doctrine had changed.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the council outside the magisterium (Alberigo, O'Malley, Melloni) attest the reconciliation problem and read the council as a negotiated assemblage; traditionalist theologians attest it from the opposite seat, arguing the reconciliation failed; secular historians attest the church's political repositioning independently. No source outside the benefiting institutional seats attests that the package is a genuine unity.
narrative_ontology:disappearance_verdict(vatican_ii_doctrinal_authority__composite_overdetermination_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_doctrinal_authority__composite_overdetermination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_doctrinal_authority__composite_overdetermination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_doctrinal_authority__composite_overdetermination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_doctrinal_authority__composite_overdetermination_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_doctrinal_authority__composite_overdetermination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__composite_overdetermination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_doctrinal_authority__composite_overdetermination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the unified-package arrangement, not the council's individual documents. Extractiveness is moderate-high (0.58) because the package obliges a global body to accept components it would reject individually and to route every dispute through one adjudicating office; it is not higher because the components do deliver real goods (a vernacular liturgy, a coherent religious-freedom teaching, working ecumenical diplomacy). Suppression (0.62) reflects the documented disciplinary record rather than any claim about doctrine: the silencing of dissent after 1968, the 1988 excommunications and the Ecclesia Dei structures, the 1998 profession of faith, and the 2021 restrictions on the older Mass. Theater (0.45) is substantial: hermeneutic production ('continuity', 'rupture', 'reform in continuity') has grown far faster than the package's functional capacity to adjudicate, and each document is accompanied by commentary that performs the unity it is supposed to establish. Accessibility collapse (0.45) is intermediate: component-wise readings are thinkable and have been tried, but the institutional cost of holding them is high. Resistance (0.60) is high because the two principal dissenting constituencies oppose the package from opposite directions. The measurement series shares one time grid (t=0 is 1962, t=63 is 2025) so no metric is silently substituted at a point where it was not authored.
 *
 * PERSPECTIVAL GAP:
 *   The seats do not see the same object. From the magisterial seat, the package is a single authoritative act whose parts interpret each other (Sacrosanctum Concilium, Lumen Gentium, Unitatis Redintegratio, Nostra Aetate as one corpus). From the traditionalist seat, it is a rupture in practice dressed as continuity of doctrine, and the ambiguities are the mechanism of the dress. From the progressive seat, it is continuity of institution dressed as rupture of spirit, and the same ambiguities are the leash. From the lay seat it is an accomplished fact presented as reception. From the Orthodox observer's seat it is an internal Latin settlement asking for ecumenical credit without conceding adjudication. The engine computes each seat from power, exit options, and role; the divergence is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries sit near the beneficiary end: the magisterium and curia control interpretation with constrained exit (they cannot leave the office without dissolving it); the interpretive class has arbitrage-grade mobility between institutions and gains most when the aggregate framing is contested; bishops' conferences gain governing capacity but bear implementation costs, so they are declared beneficiaries with a payer secondary role. The victims sit nearer the target end: traditionalist communities are identity-locked, so their directionality approaches the full-target value; progressive networks are constrained rather than locked; lay faithful are trapped in practice by sacramental and communal costs. Eastern Orthodox observers are excluded rather than targeted: they are not extracted from, they are simply not seated at the adjudication.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the unified-package framing was to reconcile a claim of unchanging authority with irreversible historical change. Whether that mandate is live is precisely the R5 question, and the composite reading refuses to answer it in the aggregate: the liturgical mandate is arguably exhausted (the reform was delivered), the ecclesiological mandate is contested (collegiality was declared and then administratively narrowed), the ecumenical mandate is live (dialogue continues), and the political mandate is transformed (religious freedom is now a settled teaching that sits awkwardly with its pre-conciliar condemnation). Treating the aggregate as one constraint would either overstate the coordination function, labeling the whole as pure coordination, or overstate the extraction, labeling the whole as pure capture. The composite reading keeps each judgment separate, which is what the mandate's actual condition requires.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located: in the content of the aggregate verdict, or in the criteria by which any aggregate verdict is licensed?',
    'Compare sibling drift_state and axioms: continuity_reading asserts organic development of a single subject; the rupture readings assert a single break in opposite directions; this reading asserts the aggregate is ill-posed and each component has its own trajectory.',
    'If the disagreement is really about the aggregate verdict''s content, this reading collapses into a fourth verdict and the category-error claim fails; if it is about the licensing criteria, the sibling readings are answerable only component by component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame record: one reading of the Vatican II kernel among four, and where the readings diverge.').

omega_variable(
    component_epsilon_independence,
    'Are the components'' extractiveness values genuinely independent, or does one component''s change carry the others?',
    'Comparative analysis of the drafting sequences in the Acta Synodalia and of per-component reception histories (liturgy, religious freedom, ecumenism, ecclesiology).',
    'If the components are strongly coupled, the composite reading degenerates toward a single-extractiveness story with a factor structure, and the category-error claim weakens to a claim about emphasis.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(component_epsilon_independence, empirical, 'Whether the four components are structurally independent or coupled.').

omega_variable(
    aggregate_verdict_licensing,
    'Is any aggregate verdict (continuity or rupture) ever legitimate, for example for juridical or institutional purposes?',
    'Examine whether canonical acts, credal professions, and ecclesiastical law reference the council as a whole, and whether those references do work that component-wise references could not.',
    'If aggregate reference is functionally necessary, this reading must license a higher-order verdict and the category-error claim is weakened to a warning about over-aggregation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aggregate_verdict_licensing, conceptual, 'Whether the aggregate framing has any legitimate function at all.').

omega_variable(
    ambiguity_intent,
    'Were the documents'' ambiguities deliberate negotiated compromises, or drafting failures?',
    'Examine the drafting commissions'' minutes, relatio notes, and the recorded interventions that produced the contested formulations.',
    'If they were failures, the traditionalist reading''s premise gains support and this reading''s axiom that ambiguity is structural is undermined; if deliberate, the traditionalist reading mistakes a negotiated text for a defective one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ambiguity_intent, empirical, 'Whether the ambiguities are structural features or defects.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_doctrinal_authority__composite_overdetermination_reading, 0, 63).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t0, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(vati_tr_t9, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 9, 0.2).
narrative_ontology:measurement(vati_tr_t18, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 18, 0.28).
narrative_ontology:measurement(vati_tr_t27, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 27, 0.35).
narrative_ontology:measurement(vati_tr_t36, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 36, 0.39).
narrative_ontology:measurement(vati_tr_t45, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 45, 0.42).
narrative_ontology:measurement(vati_tr_t54, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 54, 0.44).
narrative_ontology:measurement(vati_tr_t63, vatican_ii_doctrinal_authority__composite_overdetermination_reading, theater_ratio, 63, 0.45).

% Extraction over time
narrative_ontology:measurement(vati_be_t0, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(vati_be_t9, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 9, 0.36).
narrative_ontology:measurement(vati_be_t18, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 18, 0.45).
narrative_ontology:measurement(vati_be_t27, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 27, 0.51).
narrative_ontology:measurement(vati_be_t36, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 36, 0.55).
narrative_ontology:measurement(vati_be_t45, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 45, 0.57).
narrative_ontology:measurement(vati_be_t54, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 54, 0.58).
narrative_ontology:measurement(vati_be_t63, vatican_ii_doctrinal_authority__composite_overdetermination_reading, base_extractiveness, 63, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t0, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(vati_su_t9, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 9, 0.3).
narrative_ontology:measurement(vati_su_t18, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 18, 0.4).
narrative_ontology:measurement(vati_su_t27, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 27, 0.62).
narrative_ontology:measurement(vati_su_t36, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 36, 0.66).
narrative_ontology:measurement(vati_su_t45, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 45, 0.55).
narrative_ontology:measurement(vati_su_t54, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 54, 0.52).
narrative_ontology:measurement(vati_su_t63, vatican_ii_doctrinal_authority__composite_overdetermination_reading, suppression_requirement, 63, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_doctrinal_authority__composite_overdetermination_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__composite_overdetermination_reading, vatican_ii_doctrinal_authority__continuity_reading).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__composite_overdetermination_reading, vatican_ii_doctrinal_authority__rupture_progressive_reading).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__composite_overdetermination_reading, vatican_ii_doctrinal_authority__rupture_traditionalist_reading).

% DUAL FORMULATION NOTE:
% This story is one of four readings of the vatican_ii_doctrinal_authority kernel. Each reading is a separate constraint with its own extractiveness; they are not four perspectives on one constraint. This reading's extractiveness is measured on the standing unified-package arrangement, not on the component-wise arrangement it argues for. Sibling links here record that each reading is cited in the others' arguments.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
