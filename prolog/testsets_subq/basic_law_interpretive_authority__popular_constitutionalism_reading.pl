% ============================================================================
% CONSTRAINT STORY: basic_law_interpretive_authority__popular_constitutionalism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_basic_law_interpretive_authority__popular_constitutionalism_reading, []).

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
 *   constraint_id: basic_law_interpretive_authority__popular_constitutionalism_reading
 *   human_readable: Popular Constitutionalism Reading of Basic-Law Interpretive Authority
 *   domain: legal/political
 *
 * SUMMARY:
 *   This story models one reading of basic-law interpretive authority: the
 *   claim that constitutional meaning is produced by ongoing contestation
 *   among courts, legislatures, executives, and mobilized publics rather than
 *   settled terminally by any one of them. On this reading the arrangement's
 *   coordination function is real, since disagreement gets processed without
 *   rupturing the polity and constitutional change happens without formal
 *   amendment, and so is its asymmetry: the costs of unsettled meaning land
 *   on the parties least able to sustain contestation, while the institution
 *   holding the enforcement machinery keeps agenda priority. The interval
 *   indexes roughly 1955 to 2025, the period in which judicial review
 *   consolidated while popular-constitutionalist critique of it matured.
 *
 * KEY AGENTS:
 *   - constitutional_court: agenda setter and secondary beneficiary (institutional/constrained) - administers the interpretive apparatus and keeps de facto priority while denying terminal authority
 *   - national_legislature: agenda setter and secondary beneficiary (institutional/constrained) - asserts constitutional meaning through statute and democratic mandate
 *   - elected_executive: agenda setter (organized/constrained) - makes meaning through enforcement and prosecution
 *   - organized_social_movements: beneficiary and secondary payer (organized/constrained) - does the contestation labor that shifts meaning, bears repression and burnout
 *   - minority_rights_claimants: primary target (powerless/trapped) - governed by meanings they cannot contest; provisional settlements reopen their claims
 *   - dispersed_public: target and secondary beneficiary (moderate/constrained) - receives settlement goods, bears uncertainty and compliance obligations
 *   - non_citizen_residents: excluded (powerless/constrained) - subject to constitutional meaning, absent from every contestation site
 *   - legal_academy: analytical observer (moderate/mobile) - supplies vocabulary, certification, and critique
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(basic_law_interpretive_authority__popular_constitutionalism_reading, 0.52).
domain_priors:suppression_score(basic_law_interpretive_authority__popular_constitutionalism_reading, 0.45).
domain_priors:theater_ratio(basic_law_interpretive_authority__popular_constitutionalism_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(basic_law_interpretive_authority__popular_constitutionalism_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(basic_law_interpretive_authority__popular_constitutionalism_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__popular_constitutionalism_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(basic_law_interpretive_authority__popular_constitutionalism_reading, tangled_rope).
narrative_ontology:human_readable(basic_law_interpretive_authority__popular_constitutionalism_reading, "Popular Constitutionalism Reading of Basic-Law Interpretive Authority").
narrative_ontology:topic_domain(basic_law_interpretive_authority__popular_constitutionalism_reading, "legal/political").

domain_priors:requires_active_enforcement(basic_law_interpretive_authority__popular_constitutionalism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(basic_law_interpretive_authority__popular_constitutionalism_reading, '9fd57e5d-3e60-4344-9aff-75a02fc4d4e1').
narrative_ontology:cs_kernel_codification('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', fixed_text).
narrative_ontology:cs_authority_grounding('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', distributed).
narrative_ontology:cs_reading_relation('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', basic_law_interpretive_authority__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', basic_law_interpretive_authority__parliamentary_sovereignty_reading, coexists_with).
narrative_ontology:cs_axiom('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', foundational, no_terminal_interpretive_authority).
narrative_ontology:cs_axiom_status(no_terminal_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', no_terminal_interpretive_authority, deontological).
narrative_ontology:cs_axiom('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', secondary, amendment_as_sole_popular_channel).
narrative_ontology:cs_axiom_status(amendment_as_sole_popular_channel, overridden).
narrative_ontology:cs_axiom_grounding('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', amendment_as_sole_popular_channel, conventional).
narrative_ontology:cs_reference_frame('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', multi_site_popular_contestation).
narrative_ontology:cs_drift_state('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', contemporary_judicial_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9fd57e5d-3e60-4344-9aff-75a02fc4d4e1', '').
narrative_ontology:cs_kernel_id(basic_law_interpretive_authority__popular_constitutionalism_reading, basic_law_interpretive_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__popular_constitutionalism_reading, constitutional_court).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__popular_constitutionalism_reading, organized_social_movements).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__popular_constitutionalism_reading, national_legislature).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__popular_constitutionalism_reading, minority_rights_claimants).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__popular_constitutionalism_reading, dispersed_public).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__popular_constitutionalism_reading, dispersed_public).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__popular_constitutionalism_reading, organized_social_movements).
narrative_ontology:constraint_vindicates(basic_law_interpretive_authority__popular_constitutionalism_reading, popular_sovereignty).
narrative_ontology:constraint_vindicates(basic_law_interpretive_authority__popular_constitutionalism_reading, departmental_constitutionalism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hears constitutional cases and issues opinions that other institutions treat as authoritative until something displaces them. It holds the practical agenda: it decides when to take a question, how narrowly to answer it, and how long a settlement lasts. Its authority is not formally terminal under this arrangement, but its rulings set the default from which contestation proceeds. Exit for the institution would mean giving up interpretive authority, which it cannot do without ceasing to be a court.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_authority__popular_constitutionalism_reading, constitutional_court, beneficiary).

% Enacts statutes that assert constitutional meaning, holds hearings, controls jurisdiction and appropriations, and can propose amendments. It gains from the arrangement because it can move constitutional meaning without amending the text, and it pays because its enactments are subject to years of litigation and to reversal.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, national_legislature, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_authority__popular_constitutionalism_reading, national_legislature, beneficiary).

% Makes constitutional meaning through enforcement: which laws are prosecuted, which orders are complied with, how agencies interpret. It commits its legitimacy to its reading of the constitution and bears the cost when courts or successors repudiate that reading.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, elected_executive, agenda_setter,
    organized, biographical, constrained, national).

% Mobilize outside the institutions to shift what counts as constitutionally required, supplying the pressure that makes judicial and legislative change plausible. They collect gains when meaning moves their way and bear costs in repression, litigation expense, and internal burnout. Leaving contestation means abandoning the claims that motivated participation.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, organized_social_movements, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_authority__popular_constitutionalism_reading, organized_social_movements, payer).

% Bring constitutional claims and wait for a settlement that is provisional by construction: a favorable decision can be reopened, narrowed, or reversed when the contestation coalition weakens. They are governed by meanings they had little part in making and cannot sustain the contestation long enough to protect the outcome. The alternative to litigating is living under the contested rule.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, minority_rights_claimants, payer,
    powerless, biographical, trapped, national).

% Receives the benefits of settlement when disputes are resolved enough to govern, and bears the costs of unsettled meaning: obligations whose validity is contested, shifting rules, and prolonged uncertainty. It has aggregated electoral power but no organization, and it appears in contestation only through representation by the other seats.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, dispersed_public, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_authority__popular_constitutionalism_reading, dispersed_public, beneficiary).

% Live under constitutional meanings produced in rooms they cannot enter: no vote, limited standing, and no role in the contestation that determines their obligations. They would have a claim to a hearing if a seat existed for them.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, non_citizen_residents, excluded,
    powerless, biographical, constrained, national).

% Produces the vocabulary and the critiques the other seats use, and certifies some readings as serious and others as fringe. It neither collects the extraction nor pays its costs, but it shapes which contestation is intelligible. Exit is easy: positions and jurisdictions are mobile.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__popular_constitutionalism_reading, legal_academy, observer,
    moderate, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(basic_law_interpretive_authority__popular_constitutionalism_reading, constitutional_court).
narrative_ontology:fixing_cost_class(basic_law_interpretive_authority__popular_constitutionalism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared process in which constitutional disagreement can be prosecuted across courts, legislatures, executives, and mobilized publics without rupturing the polity: questions get answered enough to govern, and meaning can change without formal amendment.
% TRANSFER_FUNCTION: Moves interpretive authority, and the burden of unsettled meaning, among institutional sites: from contestation participants to the court that sets the default, from the court back to legislatures and movements when pressure is sustained, and from all of them to administrators, litigants, and residents who must comply in the meantime.
% ABSENT_VOICES: Non-citizen residents, future generations, and people without litigation capacity would object that they are governed by meanings they cannot contest; they are absent from every site where contestation happens. Losing coalitions object as well, but they are in the room.
% DISAPPEARANCE_RATIONALE: If the multi-site contestation arrangement vanished overnight, interpretive finality would consolidate in whichever institution holds the enforcement machinery, the amendment process would become the only channel of change, and the movements, legislatures, and executives that currently move meaning would lose their access points; obligations now contested would become settled without a new contest.
% FOUNDING_PROBLEM: How to allocate final interpretive authority under a written constitution without creating either an unchecked judiciary or an unchecked majority.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting institutions: constitutional historians document both the Federalist case for judicial settlement and the republican and Anti-Federalist insistence on popular contestation, and comparative scholars show other systems allocating finality differently. Courts, legislatures, and movements each attest a different status of the founding problem, and none of their accounts is corroborated by the others.
narrative_ontology:disappearance_verdict(basic_law_interpretive_authority__popular_constitutionalism_reading, world_rearranges).
narrative_ontology:founding_problem_status(basic_law_interpretive_authority__popular_constitutionalism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(basic_law_interpretive_authority__popular_constitutionalism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(basic_law_interpretive_authority__popular_constitutionalism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(basic_law_interpretive_authority__popular_constitutionalism_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(basic_law_interpretive_authority__popular_constitutionalism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(basic_law_interpretive_authority__popular_constitutionalism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(basic_law_interpretive_authority__popular_constitutionalism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.52: the arrangement's benefits are real, but the settlement default favors the resource-rich and the burdens of unresolved meaning fall unevenly, so a substantial share of what is transferred is not coordination cost. Suppression is 0.45, reflecting exit closure rather than violence: once a question is answered, the losing party must keep contesting inside a framework that presumes the answer valid. Theater is 0.40, since opinion-writing and hearing present determinacy while meaning keeps moving. Accessibility collapse is low (0.30) because rival allocations of finality remain live and are held by real actors, and resistance is high (0.60) because courts, legislatures, and movements each resist the others' settlements. The claimed type is what I believe structurally true (genuine coordination plus asymmetric extraction); the metrics are authored descriptively and are not tuned to it. Axiom statuses: the foundational claim that no institution holds terminal interpretive authority is live; the older claim that formal amendment is the sole channel of popular authority has been superseded within the tradition itself by extra-amendment accounts of constitutional change.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat the arrangement is coordination it maintains with expertise under criticism; from the rights claimant's seat the same structure is extraction, since a settlement can be reversed by actors she cannot influence; from the movement's seat it is opportunity; from the excluded resident's seat it is a closed room. The engine computes this divergence from power and exit data rather than from any authored classification.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries - the court, the legislature, and organized movements - collect interpretive gains and should sit toward the beneficiary end, though the court's constrained exit moderates it. Victims - rights claimants and the dispersed public - bear compliance and uncertainty costs and should sit toward the target end, with claimants nearer full target because their exit is closed. Non-citizen residents are excluded rather than coordinated; their exclusion is what the contestation sites jointly maintain.
 *
 * MANDATROPHY ANALYSIS:
 *   The tangled_rope claim holds only because both components are present: if the coordination function were dead and courts absorbed everything, the arrangement would read as extraction with a participatory cover story; if extraction were negligible it would read as pure coordination. The R5 mismatch cell is not triggered: the founding problem is contested while the disappearance verdict is world_rearranges, which is not the dead-problem-persists configuration that flags capture.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_popular_constitutionalism,
    'What changes structurally if the kernel basic_law_interpretive_authority is read through a sibling reading rather than popular_constitutionalism_reading?',
    'Generate judicial_supremacy_reading and parliamentary_sovereignty_reading as separate epsilon-invariant constraints and compare beneficiary and victim sets, the directionality of the constitutional court, and the extraction attributable to gridlock costs.',
    'Under judicial_supremacy_reading the court moves toward the beneficiary end and the extraction borne by contestation participants rises; under parliamentary_sovereignty_reading the legislature becomes the terminal seat and the court becomes a payer. This story''s epsilon is authored only for the popular-constitutionalism reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_popular_constitutionalism, conceptual, 'Committer structure: which reading of the interpretive-authority kernel this constraint instantiates.').

omega_variable(
    contestation_causality,
    'Does popular contestation actually shift constitutional meaning, or does judicial doctrine absorb and domesticate it?',
    'Historical case comparison: instances where sustained mobilization preceded doctrinal change versus instances where mobilization was absorbed without doctrinal movement.',
    'If absorption dominates, the coordination function is largely performative and the extraction borne by contestation participants is higher than authored; if contestation dominates, the coordination function is genuine and extractiveness should be lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(contestation_causality, empirical, 'Whether contestation is causal or absorbed.').

omega_variable(
    gridlock_cost_incidence,
    'Who actually bears the costs of unresolved constitutional contestation?',
    'Track compliance obligations, litigation burden, and delay across seats during periods of unsettled meaning, especially for rights claimants and administrators.',
    'If the costs concentrate on powerless claimants rather than being distributed across institutional sites, the constraint''s asymmetry is understated and the claimed tangled_rope moves toward snare; if institutional sites genuinely share them, the tangled_rope claim is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gridlock_cost_incidence, empirical, 'Incidence of gridlock costs across seats.').

omega_variable(
    cs_framing_text_vs_practice,
    'Is the commitment system the written constitutional text''s allocation of interpretive authority, or the legitimacy narrative institutions tell about that allocation?',
    'Compare cs_structure classifications under both framings: fixed_text with distributed authority (text as kernel) versus implicit with practice-grounded authority (the operating settlement as kernel).',
    'The text framing yields kernel_codification=fixed_text with drift migrating into interpretation; the practice framing yields kernel_codification=implicit with authority grounded in practice. The computed cs_pattern differs and the drift_state magnitude changes from substantial to severe.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_framing_text_vs_practice, conceptual, 'Alternative framings of the commitment system.').

omega_variable(
    contestability_valuation,
    'Is perpetual contestability a democratic achievement or a failure to settle?',
    'Not resolvable by data: depends on the weight given to democratic responsiveness versus legal certainty.',
    'Under a preference for settlement the arrangement''s extraction is weighted higher and it reads as snare-like; under a preference for responsiveness the coordination function dominates and it reads as rope-like. The metrics are authored without resolving this.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(contestability_valuation, preference, 'Normative weighting of contestability versus settlement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(basic_law_interpretive_authority__popular_constitutionalism_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(basi_tr_t0, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(basi_tr_t10, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 10, 0.25).
narrative_ontology:measurement(basi_tr_t20, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(basi_tr_t30, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 30, 0.29).
narrative_ontology:measurement(basi_tr_t40, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(basi_tr_t50, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 50, 0.35).
narrative_ontology:measurement(basi_tr_t60, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(basi_tr_t70, basic_law_interpretive_authority__popular_constitutionalism_reading, theater_ratio, 70, 0.4).

% Extraction over time
narrative_ontology:measurement(basi_be_t0, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(basi_be_t10, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 10, 0.33).
narrative_ontology:measurement(basi_be_t20, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(basi_be_t30, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 30, 0.41).
narrative_ontology:measurement(basi_be_t40, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 40, 0.44).
narrative_ontology:measurement(basi_be_t50, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 50, 0.47).
narrative_ontology:measurement(basi_be_t60, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 60, 0.5).
narrative_ontology:measurement(basi_be_t70, basic_law_interpretive_authority__popular_constitutionalism_reading, base_extractiveness, 70, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(basi_su_t0, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(basi_su_t10, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 10, 0.31).
narrative_ontology:measurement(basi_su_t20, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 20, 0.34).
narrative_ontology:measurement(basi_su_t30, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 30, 0.35).
narrative_ontology:measurement(basi_su_t40, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 40, 0.38).
narrative_ontology:measurement(basi_su_t50, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 50, 0.4).
narrative_ontology:measurement(basi_su_t60, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 60, 0.43).
narrative_ontology:measurement(basi_su_t70, basic_law_interpretive_authority__popular_constitutionalism_reading, suppression_requirement, 70, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(basic_law_interpretive_authority__popular_constitutionalism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(basic_law_interpretive_authority__popular_constitutionalism_reading, basic_law_interpretive_authority__judicial_supremacy_reading).
narrative_ontology:affects_constraint(basic_law_interpretive_authority__popular_constitutionalism_reading, basic_law_interpretive_authority__parliamentary_sovereignty_reading).

% DUAL FORMULATION NOTE:
% Constraint family: three readings of one kernel (basic_law_interpretive_authority). Each reading is a separate epsilon-invariant constraint with its own beneficiary and victim structure and its own metrics; they are linked for contamination propagation, not merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
