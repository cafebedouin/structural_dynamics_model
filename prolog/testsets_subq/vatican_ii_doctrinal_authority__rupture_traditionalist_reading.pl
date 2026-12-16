% ============================================================================
% CONSTRAINT STORY: vatican_ii_doctrinal_authority__rupture_traditionalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_doctrinal_authority__rupture_traditionalist_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: vatican_ii_doctrinal_authority__rupture_traditionalist_reading
 *   human_readable: Vatican II Doctrinal Authority (Rupture-Traditionalist Reading)
 *   domain: ecclesiology/institutional-history/hermeneutics
 *
 * SUMMARY:
 *   The constraint under contest is the doctrinal authority of the Second
 *   Vatican Council as it has operated in the Latin Church since 1965: the
 *   sixteen documents, their official interpretation by the post-conciliar
 *   magisterium, and the liturgical and canonical settlement built on them.
 *   This story instantiates one reading of the vatican_ii_doctrinal_authority
 *   kernel: the rupture-traditionalist reading, which holds that the Council
 *   marks a real discontinuity with the prior magisterium, that its documents
 *   contain ambiguities and in places errors, and that the heterodox
 *   implementation after the Council is the predictable consequence of those
 *   textual indeterminacies rather than a betrayal of them. The epsilon
 *   referent is the standing arrangement under contest (the post-conciliar
 *   settlement as it operates), assessed by this reading's own lights; it is
 *   not the arrangement the reading would prefer, which would be a restored
 *   pre-conciliar discipline and would score near zero. Metrics are authored
 *   as descriptively true of the settlement's operation; the claimed type is
 *   authored independently as the structural type I take to be true of it,
 *   which is a hybrid (genuine coordination plus asymmetric extraction), not
 *   the pure extraction that the reading's own seat experiences.
 *
 * KEY AGENTS:
 *   - postconciliar_magisterium: agenda setter (institutional / arbitrage) â administers the settlement and holds the authoritative interpretation
 *   - episcopal_conferences: beneficiary (organized / mobile) â collects the devolved governance authority
 *   - conciliar_theologians: beneficiary (moderate / mobile) â professional standing depends on the settlement
 *   - postconciliar_laity: beneficiary (powerless / constrained) â receives the vernacular liturgy and the wider lectionary
 *   - latin_mass_laity: primary target (powerless / identity_locked) â bears the liturgical loss
 *   - sspx_clergy: target (organized / constrained) â bears censure and canonical irregularity
 *   - ecclesia_dei_fraternities: target (moderate / constrained) â depends on withdrawable faculties
 *   - conciliar_minority_bishops: excluded (organized / constrained) â defeated at the Council and kept off the implementing bodies
 *   - conciliar_historians: analytical observer (analytical / analytical) â reconstructs drafting history and intention
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 0.74).
domain_priors:suppression_score(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 0.62).
domain_priors:theater_ratio(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, "Vatican II Doctrinal Authority (Rupture-Traditionalist Reading)").
narrative_ontology:topic_domain(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, "ecclesiology/institutional-history/hermeneutics").

domain_priors:requires_active_enforcement(vatican_ii_doctrinal_authority__rupture_traditionalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 'b829ebb7-e296-4148-a7f7-652ccee0b99c').
narrative_ontology:cs_kernel_codification('b829ebb7-e296-4148-a7f7-652ccee0b99c', fixed_text).
narrative_ontology:cs_authority_grounding('b829ebb7-e296-4148-a7f7-652ccee0b99c', extraction).
narrative_ontology:cs_interpretation_layer_present('b829ebb7-e296-4148-a7f7-652ccee0b99c').
narrative_ontology:cs_reading_relation('b829ebb7-e296-4148-a7f7-652ccee0b99c', vatican_ii_doctrinal_authority__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('b829ebb7-e296-4148-a7f7-652ccee0b99c', vatican_ii_doctrinal_authority__rupture_progressive_reading, coexists_with).
narrative_ontology:cs_axiom('b829ebb7-e296-4148-a7f7-652ccee0b99c', foundational, ambiguity_in_doctrinal_texts_is_culpable_defect).
narrative_ontology:cs_axiom_status(ambiguity_in_doctrinal_texts_is_culpable_defect, holdable).
narrative_ontology:cs_axiom_grounding('b829ebb7-e296-4148-a7f7-652ccee0b99c', ambiguity_in_doctrinal_texts_is_culpable_defect, deontological).
narrative_ontology:cs_axiom('b829ebb7-e296-4148-a7f7-652ccee0b99c', secondary, postconciliar_reception_follows_from_textual_indeterminacy).
narrative_ontology:cs_axiom_status(postconciliar_reception_follows_from_textual_indeterminacy, holdable).
narrative_ontology:cs_axiom_grounding('b829ebb7-e296-4148-a7f7-652ccee0b99c', postconciliar_reception_follows_from_textual_indeterminacy, empirically_contingent).
narrative_ontology:cs_reference_frame('b829ebb7-e296-4148-a7f7-652ccee0b99c', unbroken_magisterial_tradition).
narrative_ontology:cs_drift_state('b829ebb7-e296-4148-a7f7-652ccee0b99c', post_conciliar_implementation, gap(codification_collapse, substantial, false)).
narrative_ontology:cs_created_at('b829ebb7-e296-4148-a7f7-652ccee0b99c', '').
narrative_ontology:cs_kernel_id(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, vatican_ii_doctrinal_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, postconciliar_magisterium).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, episcopal_conferences).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, conciliar_theologians).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, postconciliar_laity).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, latin_mass_laity).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, sspx_clergy).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, ecclesia_dei_fraternities).
narrative_ontology:constraint_vindicates(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, collegiality_as_ordinary_governance).
narrative_ontology:constraint_vindicates(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, religious_liberty_doctrine).
narrative_ontology:constraint_vindicates(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, ecumenical_engagement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the authoritative interpretation of the Council: the liturgical books, the catechism, canon law, and the doctrinal offices. It can grant or withdraw the traditional Mass by decree, as it has done repeatedly (the 1984 indult, Ecclesia Dei in 1988, Summorum Pontificum in 2007, Traditionis Custodes in 2021), and it holds the legal power to erect, restrict, or suppress the traditionalist institutes. It collects the legitimating authority of the settlement and does not bear its costs, but it cannot repudiate the Council without undercutting the basis of its own post-conciliar office.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, postconciliar_magisterium, agenda_setter,
    institutional, generational, arbitrage, global).

% National and regional assemblies of bishops that gained governing authority from the Council's teaching on collegiality. They implement the liturgical reform, run seminaries and catechesis, and hold local property and personnel structures in their territories, collecting the devolved authority that previously sat with the Roman dicasteries. Individual bishops may be sympathetic to traditionalists, but none can restore the old rite without Roman permission, and their standing depends on the settlement continuing.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, episcopal_conferences, beneficiary,
    organized, generational, mobile, national).

% The theological academy formed by the Council's opening: scriptural scholars, ecumenists, and systematic theologians whose work presupposes the post-conciliar framework. They hold university and seminary posts, publishing venues, and influence over the formation of clergy. Their professional standing depends on the settlement's continuation, and a reversal would be professionally dispossessing for them; they collect this without administering the constraint.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, conciliar_theologians, beneficiary,
    moderate, biographical, mobile, global).

% The mass of Catholic faithful who received a vernacular liturgy, a much wider lectionary, and easier access to the sacraments. They are the reform's constituency and its benefit is real on the reform's own terms. They hold no authority over the settlement, can leave the Church or seek out a traditional Mass, and carry the diffuse costs of the doctrinal uncertainty that the reading attributes to the Council.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, postconciliar_laity, beneficiary,
    powerless, biographical, constrained, global).

% Lay faithful attached to the pre-conciliar liturgy. They lost the ordinary availability of the old Mass, the traditional catechism and devotions, and often the parish where they worshipped. Many travel to find a traditional Mass, and since 2021 the places they attend can be closed or reassigned by diocesan decision. Their attachment is experienced as part of Catholic identity rather than as a preference, so exit means joining a traditionalist society, adopting sedevacantism, or remaining where the Mass they go for is a concession.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, latin_mass_laity, payer,
    powerless, generational, identity_locked, global).

% The Society of St. Pius X, founded by Archbishop Lefebvre in 1970, canonically irregular since the 1976 suspension and the 1988 episcopal consecrations that the Holy See judged schismatic. It runs seminaries, ordains priests, and administers chapels without canonical mission, bearing censure and irregularity. Its exit options are reconciliation, which requires accepting the Council, or further separation into sedevacantist or conclavist positions; it cannot simply leave the dispute without ceasing to be what it is.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, sspx_clergy, payer,
    organized, generational, constrained, global).

% Traditionalist institutes canonically erected to celebrate the old rite (the Priestly Fraternity of St. Peter, the Institute of Christ the King Sovereign Priest, the Institute of the Good Shepherd, and others). They accept the Council and the legitimacy of the new Mass, but their charism depends on faculties that can be withdrawn at any time; the 2013 restrictions on the Franciscan Friars of the Immaculate are the standing cautionary example. They are sheltered in some pontificates and narrowed in others, and their members carry the cost of that dependence.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, ecclesia_dei_fraternities, payer,
    moderate, biographical, constrained, global).

% The bishops who voted against the key documents or for amendments that were not accepted, coordinated in part through the Coetus Internationalis Patrum. Their votes were counted, but their theological line was not represented on the bodies that implemented the Council, and most remained in the Church and were absorbed into the post-conciliar episcopate. They had something to say about the settlement and were excluded from its construction.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, conciliar_minority_bishops, excluded,
    organized, biographical, constrained, global).

% Historians and theologians who work on the Council's records (the Acta Synodalia, the Council archive, the papers of the periti). They reconstruct drafting history, the weight of the minority, and the gap between text and intention. They neither collect nor pay under the constraint, and their reconstructions are cited and disputed by both traditionalist and continuity arguments.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, conciliar_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, postconciliar_magisterium).
narrative_ontology:fixing_cost_class(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared authoritative teaching and a common liturgical discipline for a worldwide communion, so that one body can hold one doctrine and one worship across languages, cultures, and generations, and can adjudicate disputes without fragmenting into competing confessions.
% TRANSFER_FUNCTION: Moves doctrinal authority and liturgical legitimacy from the inherited Roman rite and the communities attached to it toward the post-conciliar magisterium, the episcopal conferences, and the vernacular liturgical establishments; traditionalist communities surrender their rite, their institutions, and their standing as the price of remaining in communion.
% ABSENT_VOICES: The conciliar minority bishops, whose amendments on religious liberty and collegiality were voted down and who were kept off the implementing bodies; the traditionalist laity, who had no vote in drafting or approval and appear in the process only as recipients; and the Eastern Catholic churches, whose rites survived but whose voice in the Latin reform was advisory. They would object that the settlement's authors and its implementers were substantially the same population.
% DISAPPEARANCE_RATIONALE: The ordinary-form liturgy, the vernacular lectionary, the ecumenical relationships, the conference-based governance, and the theological academy built on the Council would all have to reorganize; the traditionalist communities would expand into the vacuum; and the magisterium would lose the framework it currently administers and would have to choose between the pre-conciliar settlement and a new one.
% FOUNDING_PROBLEM: The pre-conciliar Church's estrangement from modern society, from scripture, and from other Christians: a defensive anti-modernist posture, a Latin liturgy unintelligible to most of the faithful, limited access to the Bible, a highly centralized curia, and a standoff with the modern state and with other churches.
% FOUNDING_PROBLEM_CORROBORATION: The conciliar historians (Alberigo, Komonchak, O'Malley), working from the Council's own records and sitting outside the beneficiary set, attest that this crisis was the Council's stated problem. The magisterium attests that the problem is still live by insisting that the Council must be implemented. The Society of St. Pius X and traditionalist historians attest that it was misdiagnosed and that the Council's remedy produced the current collapse. Independent secular historiography corroborates both the reality of the pre-conciliar crisis and the substantial discontinuity in practice.
narrative_ontology:disappearance_verdict(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_doctrinal_authority__rupture_traditionalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_doctrinal_authority__rupture_traditionalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.74: the settlement demands assent to formulations whose meaning is disputed, displaced the inherited liturgy, and reweighted or reversed teachings the prior magisterium had treated as settled (religious liberty against the Syllabus, collegiality against the practical reading of Pastor Aeternus, ecumenism against Mortalium Animos). It is not higher because the dogmatic core (Trinity, Christology, the sacraments, the creed) is unchanged and the coordination function is real. Suppression 0.62: enforcement has been substantial but oscillating rather than maximal â the effective displacement of the old rite after 1970, the 1976 suspension of Lefebvre, the 1988 excommunications, the partial liberalization of 1984-2007, the re-restriction of 2021. Theater 0.45 captures the continuity performance: official rhetoric asserts that nothing was ruptured while the liturgical books and disciplinary practice changed substantially, and both sides of the dispute trade in continuity rhetoric. Accessibility collapse 0.5: alternatives remained available (the Society of St. Pius X, sedevacantism, the Eastern Catholic rites, the Anglican ordinariates, exit from religion), so the settlement has not closed every route. Resistance 0.72: sixty years of organized traditionalist resistance, from the Coetus Internationalis Patrum through the Society of St. Pius X to the online traditionalist movement. All three temporal series share one grid (1962, 1965, 1970, 1976, 1988, 2007, 2021) so no metric is sampled at a time where another is not. The claim/metric independence is deliberate: a reader who took the traditionalist reading at face value would expect a snare, while the structural data support a hybrid; the divergence between the reading's seat-level experience and the story-level type is the measurement, not an error to be reconciled.
 *
 * PERSPECTIVAL GAP:
 *   From the traditionalist payer seats the settlement is experienced as extraction: they lose the Mass they consider the Church's own worship, their institutions are restricted, and their doctrinal dissent is censured, while the benefits of the reform accrue to others. From the agenda-setter seat the same arrangement is coordination: a worldwide body holding one teaching and one worship, with the magisterium absorbing the cost of maintaining unity. From the ordinary post-conciliar laity's seat it is closer to a rope: intelligible worship and scripture without much felt coercion. The engine computes these divergences from the structural data; the story-level claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get d toward 0: the post-conciliar magisterium (administers the settlement and holds the authoritative interpretation), the episcopal conferences (gained governance authority through collegiality), the conciliar theologians (positions and influence depend on the settlement), and the post-conciliar laity (received the vernacular liturgy and the widened lectionary). Victims get d toward 1: the Latin-Mass laity (powerless, identity-locked, since their attachment is to their own Catholic identity and exit is not a preference change), the Society of St. Pius X clergy (organized but canonically constrained), and the Ecclesia Dei fraternities (moderate power, constrained by faculties that can be withdrawn). One override is authored: institutional power is moved from the derived beneficiary end to d = 0.30, because the magisterium is not a free beneficiary â it cannot reverse the settlement without undermining the legitimacy of the Council on which its own post-conciliar authority rests, which is why the old-rite policy has oscillated within the settlement rather than moved outside it. No other override is used: because overrides operate per power atom, an override on 'organized' or 'moderate' would contaminate the victims who share those atoms, and the derivation already produces the correct direction for them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of the settlement (the pre-conciliar Church's estrangement from modern society, from scripture, and from other Christians) is contested in status: the magisterium attests it is still live and that the Council must be implemented further; the traditionalist reading attests it was misdiagnosed and that the Council's medicine produced the disease; secular historiography attests that the Council addressed a real crisis while producing a substantial change in practice. Because the founding-problem status is contested and the disappearance verdict is world_rearranges, the R5 mismatch consumer sees no dead-problem/live-arrangement pair and does not flag a zombie. The classification also guards against two mislabels: against rope, because the coordination function is real but a concentrated victim set pays for it under enforcement; against snare, because the sacraments, the creed, and the shared worship are genuinely coordinated goods that the traditionalist communities themselves continue to use. A purely traditionalist-seat classification would say snare; a purely curial-seat classification would say rope; the hybrid is the structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the rupture-traditionalist reading disagree with its sibling readings of vatican_ii_doctrinal_authority?',
    'Structural comparison across the kernel family: if the readings differ only in valuation (same epsilon, same beneficiary and victim structure) they are one constraint with an observer axis; if epsilon, victim set, or enforcement differ, they are separate constraints under the epsilon-invariance principle.',
    'If the disagreement is axiological only, the family collapses into one constraint with a normative parameter; if it is structural, the readings remain separate constraint stories linked in the network.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: locating the kernel disagreement.').

omega_variable(
    textual_ambiguity_intentionality,
    'Were the conciliar ambiguities a deliberate compromise among drafting factions, ordinary legislative indeterminacy, or pastoral prudence?',
    'Drafting history from the Acta Synodalia and the periti archives: comparison of the rejected schemas, the amendments, and the final redactions (for example the subsistit in formulation and the two paragraphs on religious liberty).',
    'Deliberate compromise supports the reading''s claim that implementation followed the text''s indeterminacy; ordinary indeterminacy would lower the extraction attributed to the texts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(textual_ambiguity_intentionality, empirical, 'Whether the ambiguities are compromise artifacts.').

omega_variable(
    measurement_observable_doctrinal_vs_liturgical,
    'Is the rupture measured on doctrinal propositions or on liturgical and disciplinary practice?',
    'Decompose per epsilon-invariance: write separate stories for doctrinal rupture (religious liberty, collegiality, ecumenism) and liturgical rupture (the 1969-1970 missal and the lectionary).',
    'Epsilon differs sharply between the two observables; measuring them as one constraint violates epsilon-invariance and would let the classification depend on the chosen observable.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(measurement_observable_doctrinal_vs_liturgical, conceptual, 'Observable-dependence of the rupture epsilon.').

omega_variable(
    victim_set_persons_vs_goods,
    'The reading names doctrinal clarity, traditional liturgy, and missionary zeal as victims: can non-agents bear extraction, or only persons?',
    'Restrict the victim set to the persons who carry those goods (traditionalist laity, clergy, institutes) and record the goods as the content of their loss; then test whether the classification changes.',
    'If goods count as victims, the victim set expands and directionality is diluted across non-agents; if only persons count, the extraction concentrates on a few organized communities.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(victim_set_persons_vs_goods, conceptual, 'Agenthood of the goods the reading names as victims.').

omega_variable(
    suppression_trajectory_structural_vs_contingent,
    'Is the post-2007 oscillation of the old-rite policy (liberalization, then re-restriction in 2021) evidence that the suppression is a contingent policy dial rather than a structural requirement?',
    'Observation across subsequent pontificates of whether the concessions expand or contract, together with the enforcement applied to the fraternities'' faculties.',
    'If suppression is contingent, the suppression score should be read as an average rather than a structural property, and the boundary between inertial performance and active enforcement shifts for the traditionalist seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_trajectory_structural_vs_contingent, empirical, 'Structural versus contingent suppression of the traditional rites.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, 1962, 2021).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t1962, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 1962, 0.15).
narrative_ontology:measurement(vati_tr_t1965, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 1965, 0.25).
narrative_ontology:measurement(vati_tr_t1970, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 1970, 0.35).
narrative_ontology:measurement(vati_tr_t1976, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 1976, 0.4).
narrative_ontology:measurement(vati_tr_t1988, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 1988, 0.42).
narrative_ontology:measurement(vati_tr_t2007, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 2007, 0.5).
narrative_ontology:measurement(vati_tr_t2021, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, theater_ratio, 2021, 0.45).

% Extraction over time
narrative_ontology:measurement(vati_be_t1962, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, base_extractiveness, 1962, 0.3).
narrative_ontology:measurement(vati_be_t1965, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, base_extractiveness, 1965, 0.45).
narrative_ontology:measurement(vati_be_t1970, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, base_extractiveness, 1970, 0.68).
narrative_ontology:measurement(vati_be_t1976, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, base_extractiveness, 1976, 0.75).
narrative_ontology:measurement(vati_be_t1988, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, base_extractiveness, 1988, 0.78).
narrative_ontology:measurement(vati_be_t2007, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, base_extractiveness, 2007, 0.68).
narrative_ontology:measurement(vati_be_t2021, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, base_extractiveness, 2021, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t1962, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 1962, 0.2).
narrative_ontology:measurement(vati_su_t1965, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 1965, 0.25).
narrative_ontology:measurement(vati_su_t1970, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 1970, 0.55).
narrative_ontology:measurement(vati_su_t1976, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 1976, 0.7).
narrative_ontology:measurement(vati_su_t1988, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 1988, 0.68).
narrative_ontology:measurement(vati_su_t2007, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 2007, 0.35).
narrative_ontology:measurement(vati_su_t2021, vatican_ii_doctrinal_authority__rupture_traditionalist_reading, suppression_requirement, 2021, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, vatican_ii_doctrinal_authority__continuity_reading).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, vatican_ii_doctrinal_authority__rupture_progressive_reading).

% DUAL FORMULATION NOTE:
% The vatican_ii_doctrinal_authority kernel is decomposed into separate readings because the same conciliar texts yield different epsilon, different victim sets, and different enforcement histories under different hermeneutics; by the epsilon-invariance principle these are separate constraints, not one constraint with a perspective parameter. This story is the rupture-traditionalist member, linked to the continuity and rupture-progressive members so that contamination and legitimacy effects can propagate across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(vatican_ii_doctrinal_authority__rupture_traditionalist_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
