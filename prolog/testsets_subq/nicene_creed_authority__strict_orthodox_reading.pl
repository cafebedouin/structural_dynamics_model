% ============================================================================
% CONSTRAINT STORY: nicene_creed_authority__strict_orthodox_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nicene_creed_authority__strict_orthodox_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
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
 *   constraint_id: nicene_creed_authority__strict_orthodox_reading
 *   human_readable: Nicene Creed as Binding Ontology and Heresy-Sanction Regime (strict orthodox reading)
 *   domain: religious/doctrinal/institutional
 *
 * SUMMARY:
 *   The Nicene-Constantinopolitan creed is a short text recited by a
 *   worldwide body of Christians, but under this reading it does more than
 *   mark a liturgy: it states the ontology a believer must hold, and
 *   departure from it is heresy, a condition the church is authorized to
 *   sanction. The reading runs from the fourth-century councils through
 *   medieval inquisition and confessional state churches into the modern
 *   magisterium's continuing doctrinal discipline. It is a hybrid constraint.
 *   It coordinates something real: a common language for communion across
 *   sees and tongues, a shared standard for resolving disputes, a stable
 *   identity across generations. Through the same structure it concentrates
 *   authority, office, and revenue in a clerical hierarchy while imposing
 *   costs on communities and lay interpreters whose readings are excluded. It
 *   is authored as tangled_rope from structural judgment; the metrics are
 *   authored independently from the historical record and describe
 *   substantially extractive, actively enforced operation.
 *
 * KEY AGENTS:
 *   - episcopal_magisterium: agenda setter (institutional/constrained) â defines and adjudicates the creedal boundary
 *   - hierarchical_clergy: primary beneficiary (institutional/constrained) â holds the offices and revenues the boundary protects
 *   - heterodox_communities: primary target (powerless/trapped) â bear anathema, confiscation, exile
 *   - lay_interpreters: secondary target (moderate/constrained) â bound to a text they do not define
 *   - state_enforcement_arm: co-agenda setter (institutional/mobile) â supplies the coercive machinery
 *   - rival_communions: excluded (organized/constrained) â separated over the definitions, not party to them
 *   - secular_historians_of_doctrine: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nicene_creed_authority__strict_orthodox_reading, 0.66).
domain_priors:suppression_score(nicene_creed_authority__strict_orthodox_reading, 0.62).
domain_priors:theater_ratio(nicene_creed_authority__strict_orthodox_reading, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nicene_creed_authority__strict_orthodox_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(nicene_creed_authority__strict_orthodox_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(nicene_creed_authority__strict_orthodox_reading, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nicene_creed_authority__strict_orthodox_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(nicene_creed_authority__strict_orthodox_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nicene_creed_authority__strict_orthodox_reading, tangled_rope).
narrative_ontology:human_readable(nicene_creed_authority__strict_orthodox_reading, "Nicene Creed as Binding Ontology and Heresy-Sanction Regime (strict orthodox reading)").
narrative_ontology:topic_domain(nicene_creed_authority__strict_orthodox_reading, "religious/doctrinal/institutional").

domain_priors:requires_active_enforcement(nicene_creed_authority__strict_orthodox_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nicene_creed_authority__strict_orthodox_reading, 'a5bdc332-39f2-4eb4-8650-7f0b3602f87c').
narrative_ontology:cs_kernel_codification('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', formalized).
narrative_ontology:cs_authority_grounding('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', lineage).
narrative_ontology:cs_interpretation_layer_present('a5bdc332-39f2-4eb4-8650-7f0b3602f87c').
narrative_ontology:cs_reading_relation('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', nicene_creed_authority__symbolic_confessional_reading, forecloses).
narrative_ontology:cs_reading_relation('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', nicene_creed_authority__liturgical_habituation_reading, coexists_with).
narrative_ontology:cs_axiom('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', foundational, creed_defines_binding_ontology).
narrative_ontology:cs_axiom_status(creed_defines_binding_ontology, holdable).
narrative_ontology:cs_axiom_grounding('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', creed_defines_binding_ontology, theological).
narrative_ontology:cs_axiom('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', foundational, heresy_warrants_ecclesial_sanction).
narrative_ontology:cs_axiom_status(heresy_warrants_ecclesial_sanction, holdable).
narrative_ontology:cs_axiom_grounding('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', heresy_warrants_ecclesial_sanction, deontological).
narrative_ontology:cs_axiom('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', secondary, state_coercion_enforces_doctrine).
narrative_ontology:cs_axiom_status(state_coercion_enforces_doctrine, overridden).
narrative_ontology:cs_axiom_grounding('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', state_coercion_enforces_doctrine, conventional).
narrative_ontology:cs_reference_frame('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', conciliar_orthodox_consensus).
narrative_ontology:cs_drift_state('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', post_confessional_pluralism, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('a5bdc332-39f2-4eb4-8650-7f0b3602f87c', '').
narrative_ontology:cs_kernel_id(nicene_creed_authority__strict_orthodox_reading, nicene_creed_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nicene_creed_authority__strict_orthodox_reading, hierarchical_clergy).
narrative_ontology:constraint_victim(nicene_creed_authority__strict_orthodox_reading, heterodox_communities).
narrative_ontology:constraint_victim(nicene_creed_authority__strict_orthodox_reading, lay_interpreters).
narrative_ontology:constraint_vindicates(nicene_creed_authority__strict_orthodox_reading, apostolic_deposit_of_faith).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convokes councils, drafts and promulgates the creedal text, and adjudicates whether a given teaching falls inside or outside it. Holds the powers of ordination and excommunication, so its rulings determine who may teach, preside at the altar, and hold office. Individual bishops can be overruled or deposed by the wider college, which limits any one member's personal exit, while the body as a whole faces no external check on its authority to define.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__strict_orthodox_reading, episcopal_magisterium, agenda_setter,
    institutional, generational, constrained, global).

% Occupies the offices, benefices, and teaching posts that the creedal boundary creates and protects. Doctrinal conformity is the credential for stipend, residence, and authority over the laity; a cleric who dissents risks suspension, removal, or loss of livelihood. Receives tithes, honor, and jurisdictional authority from the settlement the creed underwrites, and administers the sanctions that fall on others.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__strict_orthodox_reading, hierarchical_clergy, beneficiary,
    institutional, generational, constrained, global).

% Hold theologies the majority has declared outside the creed, from fourth-century Arians and later Nestorians and Monophysites through Anabaptists, Unitarians, and modernist Catholics. Face anathema, confiscation, exile, and in some periods execution; their churches, schools, and burial grounds are restricted. Their children are raised inside the sanctioned identity, so leaving is not the simple exit it appears to be from outside.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__strict_orthodox_reading, heterodox_communities, payer,
    powerless, generational, trapped, regional).

% Read, translate, preach, or write about the creed without holding office. Their readings are admissible only when approved; unapproved ones bring denunciation, examination, and discipline. They have no vote in the councils that define the text they are bound to, yet they remain inside the community, so exit means abandoning parish, family, and sacraments rather than merely changing an opinion.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__strict_orthodox_reading, lay_interpreters, payer,
    moderate, biographical, constrained, global).

% Convenes councils, funds churches, and supplies the magistracy, prisons, and armies that make anathema enforceable. Has backed successive doctrinal lines as the court changed, and later enforced confessional uniformity within particular territories. Its commitment to any ontology is instrumental; it moves off a doctrinal settlement when political conditions change.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__strict_orthodox_reading, state_enforcement_arm, agenda_setter,
    institutional, generational, mobile, continental).

% Churches that separated over the creedal definitions themselves and are not parties to the councils that draw the boundary. Their exegetical and philosophical arguments would bear directly on the settlement, but they are treated as outside the conversation, and their testimony survives mainly in refutation.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__strict_orthodox_reading, rival_communions, excluded,
    organized, generational, constrained, global).

% Document the councils' political context, the shifting enforcement coalitions, and the manuscript record. Take no side in the doctrinal dispute, but supply the external account against which the magisterium's own genealogy can be checked.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__strict_orthodox_reading, secular_historians_of_doctrine, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nicene_creed_authority__strict_orthodox_reading, hierarchical_clergy).
narrative_ontology:fixing_cost_class(nicene_creed_authority__strict_orthodox_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared, portable formulation of Christian belief so that communities speaking different languages and governed by different bishops can recognize one another as a single communion, settle disputes by a common text rather than local custom, and transmit a stable identity across generations.
% TRANSFER_FUNCTION: Moves legitimacy, office, benefice revenue, and sacramental authority toward the clerical hierarchy, and moves the burden of proof and the risk of discipline onto lay interpreters and heterodox communities: the latter supply the labor of belief and often the property, while the former administer the boundary.
% ABSENT_VOICES: Heterodox communities condemned as heretics, lay interpreters (especially women) whose writings survive mainly in quotation by their refuters, and the churches of the East and South that rejected the councils' definitions and were never admitted to the conversation. They would contest both the ontology and the authority of the body that defined it.
% DISAPPEARANCE_RATIONALE: If the creed's binding authority vanished overnight, the offices, seminaries, canon law, and property regime that rest on doctrinal conformity would have to reorganize. The liturgical text might survive as poetry while the institutions that enforced it lose their organizing principle, and the communities currently under sanction would enter a different relationship with the majority.
% FOUNDING_PROBLEM: Fourth-century Christians held incompatible accounts of the relation of Father and Son while competing for the same churches and imperial favor; a common baptismal formula and a conciliar tribunal were needed to make communion possible and to end the cycle of mutual condemnation.
% FOUNDING_PROBLEM_CORROBORATION: The acts of the councils, patristic historians, and contemporary late-antique scholarship (all outside the benefiting hierarchy) attest that the fourth-century disputes were real and that the councils were convened amid them. What is contested is whether that problem is still live: the magisterium attests an ongoing need for doctrinal unity, while secular historians and the excluded communions attest that the settlement itself produced and perpetuates the fragmentation it claims to cure.
narrative_ontology:disappearance_verdict(nicene_creed_authority__strict_orthodox_reading, world_rearranges).
narrative_ontology:founding_problem_status(nicene_creed_authority__strict_orthodox_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nicene_creed_authority__strict_orthodox_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nicene_creed_authority__strict_orthodox_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nicene_creed_authority__strict_orthodox_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nicene_creed_authority__strict_orthodox_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nicene_creed_authority__strict_orthodox_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(nicene_creed_authority__strict_orthodox_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high because the creedal boundary is not merely a standard but a title to office, revenue, and jurisdiction: conformity is the credential for benefice, and the hierarchy that administers the test is the body that collects from it. The trajectory tracks the growth of enforcement capacity rather than the growth of the text: the fourth-century settlement was contested and only fitfully enforced (0.44), the medieval penitential and inquisitorial apparatus made it systematic (0.72 at 1215), and confessional state churches hardened it further (0.74 at Trent). The modern decline (0.66) reflects the loss of the coercive arm, not the loss of the ecclesial one. Suppression follows the same arc, from 0.34 at Nicaea to 0.84 in the confessional state and back to 0.62 where discipline is now exercised through sacramental access, employment, and community rather than through the magistrate. Theater is moderate and rising: the creed's liturgical and catechetical functions are genuine, but a growing share of enforcement activity polices the boundary's institutional consequences rather than the belief it names. Accessibility collapse is only 0.58 because rival churches and dissenting readings repeatedly survived and offered real alternatives, even if they were costly to reach. Resistance is 0.55 because heterodox communities and lay interpreters contested the settlement continuously, though rarely with the power to alter it.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the magisterium the creed is a gift of unity, a defense of the deposit entrusted to it, and a burden of guardianship; from the hierarchy it is also the charter of their offices. From heterodox communities the same text is an instrument of dispossession backed by the magistrate. From lay interpreters it is a text they must affirm but may not author. These are not different opinions about the same fact so much as different positions inside it: the beneficiary seat experiences the constraint as coordination, the payer seats experience it as coercion, and both are structurally correct from where each stands.
 *
 * DIRECTIONALITY LOGIC:
 *   The clerical hierarchy is declared beneficiary: the creedal boundary generates its offices, revenues, and jurisdictional authority, and its members bear little of the sanction they administer. Heterodox communities are declared victims: they bear the sanction and are excluded from the definition, with trapped exit because the identity they are condemned for is often the identity they were raised inside. Lay interpreters are declared victims with constrained exit: they are not outside the community, so dissenting means losing family and sacraments rather than merely changing a view. The state enforcement arm sits near symmetric: it supplies coercion and receives legitimacy, and its mobile exit lets it change doctrinal sides when politics shifts. Rival communions are excluded rather than coordinated; their absence from the conversation is what the boundary produces. No directionality overrides are authored: the beneficiary and victim declarations plus the exit options already distinguish the seats, and a per-power-atom override would apply uniformly to all three institutional agents, blurring the magisterium, the clergy, and the state rather than separating them.
 *
 * MANDATROPHY ANALYSIS:
 *   There is a real mandatrophy question here, and it is why the classification matters. If the Arian controversy is long dead and the creed persists mainly because an institution cannot afford to lose it, the constraint would read as a degraded form maintained by inertia. The evidence is mixed: the creed still performs live coordination work (a shared text across separated churches, a stable catechetical core), but a substantial share of the doctrinal apparatus answers a problem that no longer exists in the form it was built for. The framework's job is to keep this from collapsing in either direction: to avoid calling genuine coordination pure extraction just because the extraction is real, and to avoid calling the institutional residue genuine coordination just because the text is recited. The R5 genealogy fields carry the mismatch check rather than the verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_contest_location,
    'Where does the disagreement between the kernel''s readings actually sit, and would a sibling reading change the beneficiary/victim structure or only its description?',
    'Generate the sibling readings as separate constraints and compare their declared beneficiary and victim sets against this one''s.',
    'If the sibling readings yield the same payer and beneficiary seats, the contest is interpretive rather than structural and the extraction measured here would survive under any reading; if the seats differ, the extraction is a property of this reading''s commitment to binding ontology rather than of the creed as such.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_contest_location, conceptual, 'Whether the kernel contest is about doctrine''s meaning or about who pays for it.').

omega_variable(
    assent_versus_habituation,
    'Does the creed bind through cognitive assent to its propositions, or through the bodily and communal practice of reciting it?',
    'Comparative study of communities where assent and practice diverge: reciters who reject the propositions, and assenting believers who never participate in the liturgy.',
    'If habituation is the primary mechanism, then the epistemic policing attributed to the strict reading is largely mislocated, and the extraction runs through liturgical and communal access rather than through doctrine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(assent_versus_habituation, conceptual, 'Whether assent or practice carries the binding force.').

omega_variable(
    outward_conformity_fraction,
    'What proportion of the faithful across the interval actually held the creedal ontology, as opposed to conforming outwardly?',
    'Parish records, inquisitorial dossiers, sermon literature, and the survival of popular heterodox practices (syncretic cults, witchcraft, millenarian movements) give indirect estimates.',
    'High outward-conformity with low inward assent would indicate that measured uniformity is produced by suppression rather than by convergence, raising effective extraction and lowering the constraint''s coordination content.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(outward_conformity_fraction, empirical, 'Assent versus conformity across the interval.').

omega_variable(
    coercion_share_of_uniformity,
    'How much of the doctrinal uniformity the constraint produces is attributable to coercion rather than to persuasion, education, or genuine conviction?',
    'Comparison of periods of high and low coercive capacity: uniformity should track enforcement where coercion dominates and persist where it does not.',
    'If uniformity persists after the coercive arm withdraws, more of the constraint is genuine coordination than the suppression metric suggests; if it decays, the suppression was doing the work.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_share_of_uniformity, empirical, 'The causal share of coercion in doctrinal uniformity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nicene_creed_authority__strict_orthodox_reading, 325, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nice_tr_t325, nicene_creed_authority__strict_orthodox_reading, theater_ratio, 325, 0.16).
narrative_ontology:measurement_basis(nice_tr_t325, observed).
narrative_ontology:measurement(nice_tr_t451, nicene_creed_authority__strict_orthodox_reading, theater_ratio, 451, 0.21).
narrative_ontology:measurement_basis(nice_tr_t451, observed).
narrative_ontology:measurement(nice_tr_t787, nicene_creed_authority__strict_orthodox_reading, theater_ratio, 787, 0.27).
narrative_ontology:measurement_basis(nice_tr_t787, observed).
narrative_ontology:measurement(nice_tr_t1215, nicene_creed_authority__strict_orthodox_reading, theater_ratio, 1215, 0.36).
narrative_ontology:measurement_basis(nice_tr_t1215, observed).
narrative_ontology:measurement(nice_tr_t1545, nicene_creed_authority__strict_orthodox_reading, theater_ratio, 1545, 0.44).
narrative_ontology:measurement_basis(nice_tr_t1545, observed).
narrative_ontology:measurement(nice_tr_t2025, nicene_creed_authority__strict_orthodox_reading, theater_ratio, 2025, 0.41).
narrative_ontology:measurement_basis(nice_tr_t2025, projected).

% Extraction over time
narrative_ontology:measurement(nice_be_t325, nicene_creed_authority__strict_orthodox_reading, base_extractiveness, 325, 0.44).
narrative_ontology:measurement_basis(nice_be_t325, observed).
narrative_ontology:measurement(nice_be_t451, nicene_creed_authority__strict_orthodox_reading, base_extractiveness, 451, 0.52).
narrative_ontology:measurement_basis(nice_be_t451, observed).
narrative_ontology:measurement(nice_be_t787, nicene_creed_authority__strict_orthodox_reading, base_extractiveness, 787, 0.6).
narrative_ontology:measurement_basis(nice_be_t787, observed).
narrative_ontology:measurement(nice_be_t1215, nicene_creed_authority__strict_orthodox_reading, base_extractiveness, 1215, 0.72).
narrative_ontology:measurement_basis(nice_be_t1215, observed).
narrative_ontology:measurement(nice_be_t1545, nicene_creed_authority__strict_orthodox_reading, base_extractiveness, 1545, 0.74).
narrative_ontology:measurement_basis(nice_be_t1545, observed).
narrative_ontology:measurement(nice_be_t2025, nicene_creed_authority__strict_orthodox_reading, base_extractiveness, 2025, 0.66).
narrative_ontology:measurement_basis(nice_be_t2025, projected).

% Suppression requirement over time
narrative_ontology:measurement(nice_su_t325, nicene_creed_authority__strict_orthodox_reading, suppression_requirement, 325, 0.34).
narrative_ontology:measurement_basis(nice_su_t325, observed).
narrative_ontology:measurement(nice_su_t451, nicene_creed_authority__strict_orthodox_reading, suppression_requirement, 451, 0.46).
narrative_ontology:measurement_basis(nice_su_t451, observed).
narrative_ontology:measurement(nice_su_t787, nicene_creed_authority__strict_orthodox_reading, suppression_requirement, 787, 0.6).
narrative_ontology:measurement_basis(nice_su_t787, observed).
narrative_ontology:measurement(nice_su_t1215, nicene_creed_authority__strict_orthodox_reading, suppression_requirement, 1215, 0.78).
narrative_ontology:measurement_basis(nice_su_t1215, observed).
narrative_ontology:measurement(nice_su_t1545, nicene_creed_authority__strict_orthodox_reading, suppression_requirement, 1545, 0.84).
narrative_ontology:measurement_basis(nice_su_t1545, observed).
narrative_ontology:measurement(nice_su_t2025, nicene_creed_authority__strict_orthodox_reading, suppression_requirement, 2025, 0.62).
narrative_ontology:measurement_basis(nice_su_t2025, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nicene_creed_authority__strict_orthodox_reading, identity_coordination).
narrative_ontology:affects_constraint(nicene_creed_authority__strict_orthodox_reading, nicene_creed_authority__symbolic_confessional_reading).
narrative_ontology:affects_constraint(nicene_creed_authority__strict_orthodox_reading, nicene_creed_authority__liturgical_habituation_reading).

% DUAL FORMULATION NOTE:
% Constraint family under kernel nicene_creed_authority. This strict reading is the institutionally dominant member: it is the reading the magisterium holds and the one against which the others define themselves. Its Îµ is authored over the standing arrangement under contest (the creed as enforced ontology), which is why it is high; the symbolic reading, taking the same text as contingent witness, authors a lower Îµ over the same referent because it denies the enforcement is legitimate or necessary to the text's function. The readings are linked rather than merged per the Îµ-invariance principle: the label 'Nicene creed' covers structurally distinct claims about what the text does.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
