% ============================================================================
% CONSTRAINT STORY: john_1_1_logos__subordinationist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_john_1_1_logos__subordinationist, []).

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
 *   constraint_id: john_1_1_logos__subordinationist
 *   human_readable: Subordinationist Reading of the Johannine Logos
 *   domain: theology/biblical_hermeneutics/christology
 *
 * SUMMARY:
 *   The kernel is the Logos of John 1:1-14, a fixed text that different
 *   traditions read as saying different things about the relation of the
 *   Logos to God. This story is the subordinationist reading: the Logos is
 *   the first and highest of what God made, an agent through whom the world
 *   came to be, but neither co-eternal with the Father nor of the same being.
 *   The standing arrangement the reading assesses is the
 *   Nicene-consubstantialist settlement that has governed most Christian
 *   worship, exegesis, and institutional authority since the fourth century.
 *   From this seat the settlement is tangled: it really did coordinate a
 *   canon, a liturgy, and a transcontinental community, and it also
 *   transferred property, legal standing, and sacramental authority away from
 *   subordinate-reading communities by coercion and exclusion. Îµ is authored
 *   for the settlement as it stands, not for the subordinate alternative this
 *   reading would put in its place; the alternative as referent would score
 *   near zero.
 *
 * KEY AGENTS:
 *   - nicene_episcopate: primary agenda-setter and beneficiary (institutional/mobile) â administers the formula and collects its authority
 *   - high_church_consubstantialist_traditions: primary beneficiary (organized/identity_locked) â collects sacramental authority and cannot concede the claim
 *   - imperial_church_patrons: beneficiary (institutional/mobile) â draws political legitimacy from the settlement
 *   - homoian_subordinationist_churches: primary target (organized/constrained) â lost basilicas, legal standing, and teaching rights
 *   - unitarian_dissenters: target (moderate/constrained) â bore bans, exile, and execution
 *   - modern_subordinationist_communities: target (moderate/constrained) â bear ongoing exclusion
 *   - non_elite_subordinationist_believers: excluded (powerless/trapped) â no seat in the conversation
 *   - historical_critical_scholarship: analytical observer (analytical/analytical) â reconstructs the record without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(john_1_1_logos__subordinationist, 0.58).
domain_priors:suppression_score(john_1_1_logos__subordinationist, 0.66).
domain_priors:theater_ratio(john_1_1_logos__subordinationist, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(john_1_1_logos__subordinationist, extractiveness, 0.58).
narrative_ontology:constraint_metric(john_1_1_logos__subordinationist, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(john_1_1_logos__subordinationist, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(john_1_1_logos__subordinationist, accessibility_collapse, 0.64).
narrative_ontology:constraint_metric(john_1_1_logos__subordinationist, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(john_1_1_logos__subordinationist, tangled_rope).
narrative_ontology:human_readable(john_1_1_logos__subordinationist, "Subordinationist Reading of the Johannine Logos").
narrative_ontology:topic_domain(john_1_1_logos__subordinationist, "theology/biblical_hermeneutics/christology").

domain_priors:requires_active_enforcement(john_1_1_logos__subordinationist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(john_1_1_logos__subordinationist, 'c91b2213-8d2e-42cb-92c5-c47e436a44b3').
narrative_ontology:cs_kernel_codification('c91b2213-8d2e-42cb-92c5-c47e436a44b3', fixed_text).
narrative_ontology:cs_authority_grounding('c91b2213-8d2e-42cb-92c5-c47e436a44b3', extraction).
narrative_ontology:cs_interpretation_layer_present('c91b2213-8d2e-42cb-92c5-c47e436a44b3').
narrative_ontology:cs_reading_relation('c91b2213-8d2e-42cb-92c5-c47e436a44b3', john_1_1_logos__orthodox_christological, forecloses).
narrative_ontology:cs_reading_relation('c91b2213-8d2e-42cb-92c5-c47e436a44b3', john_1_1_logos__non_incarnational_monotheist, coexists_with).
narrative_ontology:cs_axiom('c91b2213-8d2e-42cb-92c5-c47e436a44b3', foundational, father_alone_is_unoriginate_source).
narrative_ontology:cs_axiom_status(father_alone_is_unoriginate_source, holdable).
narrative_ontology:cs_axiom_grounding('c91b2213-8d2e-42cb-92c5-c47e436a44b3', father_alone_is_unoriginate_source, theological).
narrative_ontology:cs_axiom('c91b2213-8d2e-42cb-92c5-c47e436a44b3', foundational, logos_owed_relative_veneration_not_latreia).
narrative_ontology:cs_axiom_status(logos_owed_relative_veneration_not_latreia, holdable).
narrative_ontology:cs_axiom_grounding('c91b2213-8d2e-42cb-92c5-c47e436a44b3', logos_owed_relative_veneration_not_latreia, deontological).
narrative_ontology:cs_reference_frame('c91b2213-8d2e-42cb-92c5-c47e436a44b3', logos_as_derived_agent).
narrative_ontology:cs_drift_state('c91b2213-8d2e-42cb-92c5-c47e436a44b3', contemporary_creedal_christianity, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('c91b2213-8d2e-42cb-92c5-c47e436a44b3', '').
narrative_ontology:cs_kernel_id(john_1_1_logos__subordinationist, john_1_1_logos).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(john_1_1_logos__subordinationist, nicene_episcopate).
narrative_ontology:constraint_beneficiary(john_1_1_logos__subordinationist, imperial_church_patrons).
narrative_ontology:constraint_beneficiary(john_1_1_logos__subordinationist, high_church_consubstantialist_traditions).
narrative_ontology:constraint_victim(john_1_1_logos__subordinationist, homoian_subordinationist_churches).
narrative_ontology:constraint_victim(john_1_1_logos__subordinationist, unitarian_dissenters).
narrative_ontology:constraint_victim(john_1_1_logos__subordinationist, modern_subordinationist_communities).
narrative_ontology:constraint_vindicates(john_1_1_logos__subordinationist, consubstantiality_of_the_son).
narrative_ontology:constraint_vindicates(john_1_1_logos__subordinationist, coequal_trinity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The episcopal body that holds the consubstantialist formula and controls ordination, creedal liturgy, and authorized interpretation of the prologue. It receives legitimacy, offices, and the offerings of the churches. It has repeatedly reinterpreted and relocated rather than abandoned the settlement, so its authority depends on the formula staying settled while its own institutional form stays adaptable.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, nicene_episcopate, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(john_1_1_logos__subordinationist, nicene_episcopate, beneficiary).

% Emperors, kings, and confessional states that grant the creedal church legal privilege, property, tax exemption, and coercive support, and draw legitimacy from patronizing a unified cult. They do not administer doctrine but collect the political yield of its enforcement, and they can shift patronage if the political calculus changes.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, imperial_church_patrons, beneficiary,
    institutional, generational, mobile, national).

% Eastern and Western liturgical bodies whose orders, sacraments, and claims to mediate salvation rest on the Logos being fully divine and of one being with the Father. They collect prestige and sacramental authority from the settlement and could not concede the formula without losing the ground of their ministry. Their interest is fused with the settlement; they are bound to it as to their own identity.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, high_church_consubstantialist_traditions, beneficiary,
    organized, generational, identity_locked, global).

% Churches holding that the Logos is the highest creature, begotten before the ages, with the Father alone unbegotten. They had imperial patronage in the mid-fourth century and royal patronage among the Gothic peoples, then lost basilicas, legal standing, and teaching rights after 381, being re-catechized, dispossessed, or absorbed over the following centuries. Their worship of the Logos was denounced as creature-worship by the other side, while they held it to be honor given to the one God through his first-made agent.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, homoian_subordinationist_churches, payer,
    organized, biographical, constrained, continental).

% Anti-Trinitarian communities in Poland, Transylvania, England, and America, holding the Son subordinate and not consubstantial. They faced book bans, exile, civil exclusion, and in some cases execution, as with Servetus at Geneva in 1553. They carry the settlement's costs as legal disability and lost transmission, gaining toleration only gradually in the nineteenth century.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, unitarian_dissenters, payer,
    moderate, biographical, constrained, regional).

% Contemporary bodies, including restorationist groups, biblical unitarians, and Christadelphians, that hold the Logos to be a created or subordinate agent. In liberal democracies they are tolerated but kept out of councils, seminaries, and mainstream ecumenical standing; in some countries they face legal restriction or imprisonment. They bear ongoing social and institutional costs rather than civil death.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, modern_subordinationist_communities, payer,
    moderate, biographical, constrained, national).

% Village and artisan believers who held a subordinate account of the Logos without access to councils, print, or theological training. Their positions survive mostly in inquisitorial records and visitation reports; they were re-catechized, excommunicated, or quietly absorbed. They bear the settlement's costs and have no seat in the conversation that decides the doctrine.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, non_elite_subordinationist_believers, excluded,
    powerless, biographical, trapped, local).

% Historians and textual scholars reconstructing how Logos traditions developed from Proverbs 8, Wisdom, Philo, and the Johannine community, and how councils settled them. They neither collect the settlement's gains nor bear its exclusions, though all parties cite their work.
narrative_ontology:constraint_stakeholder(john_1_1_logos__subordinationist, historical_critical_scholarship, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(john_1_1_logos__subordinationist, nicene_episcopate).
narrative_ontology:fixing_cost_class(john_1_1_logos__subordinationist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared canon, a common liturgy, and a transcontinental worshipping community by fixing the reference of Logos: the settlement lets a movement rooted in Jewish monotheism say at once that God is one and that the Son is divine, and it gives councils, bishops, and congregations a single vocabulary for adjudicating disputes about both.
% TRANSFER_FUNCTION: Moves interpretive authority, sacramental access, and social standing from subordinate-reading congregations to the creedal magisterium and its patrons; historically it also moved property, basilicas, and legal protection in the same direction, away from the dissenters.
% ABSENT_VOICES: Subordinationist believers outside the episcopal elite, the banned or destroyed libraries of the homoians and later unitarians, and the Logos itself as the silent object of the dispute. They would contest the settlement's account of the prologue, but their exegesis survives mostly as quotations inside the refutations that condemned it.
% DISAPPEARANCE_RATIONALE: If the consubstantialist settlement vanished overnight, creedal liturgies, the conciliar structure, the sacramental economies that mediate through the Logos, and the self-description of most Christian bodies would have to reorganize; worship of the Logos would become an open question again, and subordinate-reading communities would move from the margin to the center of the dispute.
% FOUNDING_PROBLEM: Early Logos speculation from Proverbs 8, Wisdom, and Philo met the church's devotion to Christ inside second-temple monotheism: how can there be one God and yet the Son be honored, and how does the Logos relate to the Father? The settlement was built to answer who the Logos is while preserving both the unity of God and the church's Christ-devotion.
% FOUNDING_PROBLEM_CORROBORATION: The Nicene episcopate and the high-church traditions attest that the problem is live and that the consubstantial formula is required by scripture. Subordinate-reading communities attest that it was mis-solved or that it is now a dead doctrinal question. Independent historians of doctrine, outside the beneficiary set, attest that the fourth-century outcome was one contingent settlement among several live candidates. Corroboration of the settlement's own account therefore comes overwhelmingly from inside the beneficiary set.
narrative_ontology:disappearance_verdict(john_1_1_logos__subordinationist, world_rearranges).
narrative_ontology:founding_problem_status(john_1_1_logos__subordinationist, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(john_1_1_logos__subordinationist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(john_1_1_logos__subordinationist, 'none', 1).
narrative_ontology:epsilon_provenance(john_1_1_logos__subordinationist, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(john_1_1_logos__subordinationist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(john_1_1_logos__subordinationist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(john_1_1_logos__subordinationist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as of the interval's end in 2026, and the measurement series carries the history on one shared grid (325, 381, 553, 1553, 1965, 2026) so no metric is backfilled from an end state. Extractiveness 0.58: conformity is still demanded for ordination, sacramental access, and institutional standing, though legal coercion has largely receded; the series peaks in the confessional early-modern period at 0.78 and falls after toleration. Suppression 0.66: the settlement's persistence has rested on anathemas, disestablishment of rival churches, book bans, and civil penalties; these are weaker now but not gone globally. Theater 0.35: creedal repetition and jurisdictional ceremony are substantial, but liturgy, community maintenance, and moral instruction are functional. Accessibility collapse 0.64: once the settlement is understood, the subordinate alternative is textually available yet institutionally almost closed in mainstream churches. Resistance 0.52: subordinate-reading communities have resisted continuously but never at a scale that restored legal standing before toleration.
 *
 * PERSPECTIVAL GAP:
 *   Per-seat classifications should diverge sharply. From the Nicene episcopate's seat the settlement is coordination it maintains at cost: low d, near the beneficiary pole. From the homoian or unitarian seat the same structure is enforced exclusion with a coordination story: high d, near the target pole. The high-church traditions are the instructive middle: they collect real benefits yet are identity-locked to the formula, so their exit is as closed as the dissenters' while their directionality sits on the beneficiary side. The engine computes these per-seat; tangled_rope is the authoring seat's aggregate claim, not an average over seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries declared: the episcopate, which administers and collects authority; state patrons, which draw legitimacy; high-church traditions, which collect sacramental authority. Victims declared: homoian churches, unitarian dissenters, and modern subordinationist communities, each carried as a payer in the stakeholder list. The Logos itself is not a stakeholder: it is the object of the dispute, not an actor in the arrangement. Non-elite believers are carried as excluded rather than as victims in the derivation, because their defining structural fact is absence from the conversation, though their situation records that they also bear its costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the settlement's founding problem is still live. It is contested: the episcopate says the question of God and Christ is perennial and the formula required; the dissenters say the fourth-century problem was political and the doctrinal one is either dead or mis-solved. The R5 consumer reads the mismatch of status and disappearance verdict: with status contested and verdict world_rearranges, no capture or zombie flag is asserted. The tangled_rope claim guards against two errors: calling the settlement pure extraction would erase the canon and liturgy that subordinate-reading communities also use; calling it pure coordination would erase confiscations, anathemas, and executions. The omega snare_or_tangled_rope_in_the_creedal_settlement records what evidence would move the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_disagreement_location,
    'Where is the disagreement among the three readings of kernel john_1_1_logos actually located?',
    'Compare how each reading construes the anarthrous theos of John 1:1c, whether the Logos is a distinct agent, and what 1:14 asserts. This reading takes the Logos as a derived subordinate agent; the orthodox reading takes it as consubstantial; the non-incarnational reading takes it as God''s word or wisdom without a distinct hypostasis.',
    'If the disagreement is located in the exegesis of 1:1c, the kernel is one textual crux; if it is located in the metaphysics of personhood, the readings cannot be adjudicated in one framework and separate constraints are the only stable representation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_disagreement_location, conceptual, 'Committer-structure omega: this constraint is the subordinationist reading of the john_1_1_logos kernel; siblings are orthodox_christological and non_incarnational_monotheist.').

omega_variable(
    theos_reference_in_john_1_1c,
    'Is the anarthrous theos of John 1:1c qualitative, indefinite, or definite by context?',
    'Linguistic analysis of John''s own usage and the predicate-nominative literature, plus reception history: which reading the Greek fathers actually took.',
    'Indefinite would make the position a demiurge claim and raise Îµ; qualitative supports a genuine but derived divinity; definite would move the reading toward the orthodox sibling.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(theos_reference_in_john_1_1c, empirical, 'The referential force of theos in the prologue''s key clause.').

omega_variable(
    worship_regime_stability,
    'Is a regime that venerates the Logos but offers latreia only to the Father stable over generations?',
    'Compare homoian liturgies, unitarian worship, and restorationist practice: does the distinction between veneration and worship survive, or collapse into either full worship or non-veneration?',
    'If unstable, this reading either becomes functionally orthodox in worship or becomes non-incarnational in doctrine; either outcome would change its claimed type and victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(worship_regime_stability, conceptual, 'Whether veneration without latreia is a stable practice.').

omega_variable(
    snare_or_tangled_rope_in_the_creedal_settlement,
    'From the subordinationist seat, is the Nicene settlement genuine coordination with asymmetric extraction, or extraction with coordination as cover?',
    'Counterfactual test: did the church''s coordination functions of canon, liturgy, and communal continuity survive in regions governed by homoian or other subordinate-reading establishments? If yes, coordination is separable and the extraction is pure; if no, coordination is real and shared.',
    'If it resolves toward pure extraction, claimed_type should move from tangled_rope to snare and the payer seat''s extraction figure should rise; if toward coordination, the settlement''s shared goods must be counted in its benefit profile.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(snare_or_tangled_rope_in_the_creedal_settlement, conceptual, 'The classification of the settlement from this reading''s seat.').

omega_variable(
    sacramental_exclusivity_delta,
    'Does the subordinate Logos reduce sacramental exclusivity, or does it retain an exclusive mediatorial economy?',
    'Compare eucharistic admission, ordination requirements, and disciplinary practice in subordinate-reading communities against the creedal churches.',
    'If exclusivity is retained, the expected structural delta of reduced sacramental exclusivity is wrong and this reading''s extraction profile is closer to the orthodox sibling''s than the kernel decomposition assumes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sacramental_exclusivity_delta, empirical, 'Whether the subordinate Logos loosens the sacramental monopoly.').

omega_variable(
    epsilon_referent_standing_arrangement,
    'Is Îµ assessed for the standing Nicene settlement, or for the subordinate alternative the reading prefers?',
    'Apply the OQ-26 referent rule: for a kernel reading, Îµ''s referent is the standing arrangement under contest as the reading sees it; the endorsed alternative is never the referent.',
    'Flipping the referent would invert the profile from 0.58 to roughly 0.1 and change the claimed type, destroying cross-reading comparability.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(epsilon_referent_standing_arrangement, conceptual, 'Declares that Îµ here is for the standing settlement, not the reading''s preferred alternative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(john_1_1_logos__subordinationist, 325, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(john_tr_t325, john_1_1_logos__subordinationist, theater_ratio, 325, 0.18).
narrative_ontology:measurement(john_tr_t381, john_1_1_logos__subordinationist, theater_ratio, 381, 0.24).
narrative_ontology:measurement(john_tr_t553, john_1_1_logos__subordinationist, theater_ratio, 553, 0.3).
narrative_ontology:measurement(john_tr_t1553, john_1_1_logos__subordinationist, theater_ratio, 1553, 0.44).
narrative_ontology:measurement(john_tr_t1965, john_1_1_logos__subordinationist, theater_ratio, 1965, 0.38).
narrative_ontology:measurement(john_tr_t2026, john_1_1_logos__subordinationist, theater_ratio, 2026, 0.35).

% Extraction over time
narrative_ontology:measurement(john_be_t325, john_1_1_logos__subordinationist, base_extractiveness, 325, 0.48).
narrative_ontology:measurement(john_be_t381, john_1_1_logos__subordinationist, base_extractiveness, 381, 0.62).
narrative_ontology:measurement(john_be_t553, john_1_1_logos__subordinationist, base_extractiveness, 553, 0.7).
narrative_ontology:measurement(john_be_t1553, john_1_1_logos__subordinationist, base_extractiveness, 1553, 0.78).
narrative_ontology:measurement(john_be_t1965, john_1_1_logos__subordinationist, base_extractiveness, 1965, 0.6).
narrative_ontology:measurement(john_be_t2026, john_1_1_logos__subordinationist, base_extractiveness, 2026, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(john_su_t325, john_1_1_logos__subordinationist, suppression_requirement, 325, 0.55).
narrative_ontology:measurement(john_su_t381, john_1_1_logos__subordinationist, suppression_requirement, 381, 0.75).
narrative_ontology:measurement(john_su_t553, john_1_1_logos__subordinationist, suppression_requirement, 553, 0.82).
narrative_ontology:measurement(john_su_t1553, john_1_1_logos__subordinationist, suppression_requirement, 1553, 0.88).
narrative_ontology:measurement(john_su_t1965, john_1_1_logos__subordinationist, suppression_requirement, 1965, 0.68).
narrative_ontology:measurement(john_su_t2026, john_1_1_logos__subordinationist, suppression_requirement, 2026, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(john_1_1_logos__subordinationist, identity_coordination).
narrative_ontology:affects_constraint(john_1_1_logos__subordinationist, john_1_1_logos__orthodox_christological).
narrative_ontology:affects_constraint(john_1_1_logos__subordinationist, john_1_1_logos__non_incarnational_monotheist).

% DUAL FORMULATION NOTE:
% All three constraints read one kernel, john_1_1_logos. They share the referent, the doctrinal settlement over the prologue, and differ in Îµ because each reading assesses that settlement from its own seat: near-zero extraction from the orthodox seat, substantial extraction from this one. The edges are mutual-constitution links: this reading defines the pole the orthodox settlement anathematizes, and the settlement defines this reading as its foil.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
