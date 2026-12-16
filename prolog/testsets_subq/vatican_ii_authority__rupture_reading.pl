% ============================================================================
% CONSTRAINT STORY: vatican_ii_authority__rupture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_authority__rupture_reading, []).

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
 *   constraint_id: vatican_ii_authority__rupture_reading
 *   human_readable: Vatican II Authority Read as Rupture
 *   domain: theology/ecclesiology/religious authority
 *
 * SUMMARY:
 *   This story instantiates the rupture reading of the vatican_ii_authority
 *   kernel: the claim that the Second Vatican Council (1962-65) and the
 *   magisterial settlement built on it represent a substantive break with
 *   Catholic tradition, and that its documents contain doctrinal errors or
 *   irreconcilable contradictions with prior teaching. The reading is
 *   associated with the Society of St. Pius X (founded 1970; episcopal
 *   consecrations in 1988; canonically irregular) and with a broader
 *   traditionalist milieu extending from sedevacantists on one side to
 *   reform-of-the-reform critics on the other. The constraint is the binding
 *   authority of the Council and the post-conciliar magisterium over Catholic
 *   faith and practice, assessed by this reading's own lights. This is one
 *   reading of a kernel, not the whole contest: the continuity and
 *   composite-overdetermination readings are separate constraints linked in
 *   the network.
 *
 * KEY AGENTS:
 *   - post_conciliar_magisterium: agenda setter (institutional/arbitrage) - administers the Council's authority and controls enforcement
 *   - conciliar_reform_coalition: beneficiary (organized/mobile) - occupies the positions the new framework legitimizes
 *   - episcopal_conferences: agenda setter (institutional/constrained) - implements the settlement nationally
 *   - sspx_traditionalist_clergy: payer (organized/identity_locked) - bears canonical irregularity and liturgical exclusion
 *   - traditional_catholic_faithful: payer (powerless/constrained) - bears the costs without an institutional voice
 *   - ordinary_lay_faithful: beneficiary and payer (moderate/constrained) - receives the reformed liturgy and bears its diffuse costs
 *   - sedevacantist_groups: excluded (moderate/trapped) - denies the authority relation from outside the conversation
 *   - church_historians: analytical observer (analytical/analytical) - studies the record without enforcement power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_authority__rupture_reading, 0.68).
domain_priors:suppression_score(vatican_ii_authority__rupture_reading, 0.72).
domain_priors:theater_ratio(vatican_ii_authority__rupture_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_authority__rupture_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(vatican_ii_authority__rupture_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(vatican_ii_authority__rupture_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_authority__rupture_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(vatican_ii_authority__rupture_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_authority__rupture_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_authority__rupture_reading, "Vatican II Authority Read as Rupture").
narrative_ontology:topic_domain(vatican_ii_authority__rupture_reading, "theology/ecclesiology/religious authority").

domain_priors:requires_active_enforcement(vatican_ii_authority__rupture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_authority__rupture_reading, '0de14ed5-bc29-4f37-8b8a-14629d47108b').
narrative_ontology:cs_kernel_codification('0de14ed5-bc29-4f37-8b8a-14629d47108b', fixed_text).
narrative_ontology:cs_authority_grounding('0de14ed5-bc29-4f37-8b8a-14629d47108b', extraction).
narrative_ontology:cs_interpretation_layer_present('0de14ed5-bc29-4f37-8b8a-14629d47108b').
narrative_ontology:cs_reading_relation('0de14ed5-bc29-4f37-8b8a-14629d47108b', vatican_ii_authority__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('0de14ed5-bc29-4f37-8b8a-14629d47108b', vatican_ii_authority__composite_overdetermination_reading, influences).
narrative_ontology:cs_axiom('0de14ed5-bc29-4f37-8b8a-14629d47108b', foundational, conciliar_texts_irreconcilable_with_prior_teaching).
narrative_ontology:cs_axiom_status(conciliar_texts_irreconcilable_with_prior_teaching, holdable).
narrative_ontology:cs_axiom_grounding('0de14ed5-bc29-4f37-8b8a-14629d47108b', conciliar_texts_irreconcilable_with_prior_teaching, empirically_contingent).
narrative_ontology:cs_axiom('0de14ed5-bc29-4f37-8b8a-14629d47108b', foundational, noninfallible_novelty_cannot_bind_catholic_assent).
narrative_ontology:cs_axiom_status(noninfallible_novelty_cannot_bind_catholic_assent, holdable).
narrative_ontology:cs_axiom_grounding('0de14ed5-bc29-4f37-8b8a-14629d47108b', noninfallible_novelty_cannot_bind_catholic_assent, theological).
narrative_ontology:cs_reference_frame('0de14ed5-bc29-4f37-8b8a-14629d47108b', preconciliar_magisterial_deposit).
narrative_ontology:cs_drift_state('0de14ed5-bc29-4f37-8b8a-14629d47108b', contemporary, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('0de14ed5-bc29-4f37-8b8a-14629d47108b', '').
narrative_ontology:cs_kernel_id(vatican_ii_authority__rupture_reading, vatican_ii_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_authority__rupture_reading, post_conciliar_magisterium).
narrative_ontology:constraint_beneficiary(vatican_ii_authority__rupture_reading, conciliar_reform_coalition).
narrative_ontology:constraint_beneficiary(vatican_ii_authority__rupture_reading, ordinary_lay_faithful).
narrative_ontology:constraint_victim(vatican_ii_authority__rupture_reading, sspx_traditionalist_clergy).
narrative_ontology:constraint_victim(vatican_ii_authority__rupture_reading, traditional_catholic_faithful).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(vatican_ii_authority__rupture_reading, ordinary_lay_faithful).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and administers the teaching authority constituted by the Council and exercised through the popes, the Roman curia, and the doctrinal congregations. Defines the Council's documents as the authorized framework of Catholic faith and practice, requires religious submission of intellect and will to its non-infallible teaching, and controls liturgical permissions, appointments, canonizations, and canonical penalties. It has full discretion over enforcement: it restricted the old rite in 1969, allowed it in 1984 and 2007, and restricted it again in 2021. It receives the obedience, legitimacy, and material support that the arrangement produces.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, post_conciliar_magisterium, agenda_setter,
    institutional, generational, arbitrage, global).

% The theologians, periti, liturgical commissions, and reform-oriented clergy whose program the Council enacted. They hold the academic, curial, and liturgical positions that the new framework legitimizes and supply the terms in which the Council is interpreted. They do not administer penalties, but their standing depends on the Council being accepted as legitimate, so they argue for continuity or for a hermeneutic of reform and against the rupture reading. They collect the institutional and interpretive gains of the settlement.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, conciliar_reform_coalition, beneficiary,
    organized, generational, mobile, global).

% The national bishops' bodies that gained legislative standing after the Council and implement the settlement in seminaries, parishes, and schools. They enforce the reformed liturgy locally and apply penalties to traditionalist clergy. They are also constrained: their authority is delegated from Rome and can be overruled (the 2021 restrictions were imposed on them as much as on traditionalists), and they absorb the pastoral costs of polarization.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, episcopal_conferences, agenda_setter,
    institutional, generational, constrained, national).

% The Society of St. Pius X and aligned traditional communities: priests, seminaries, and bishops who reject the Council's novelties while claiming to be fully Catholic and loyal to the See of Rome. They bear canonical irregularity (the 1988 excommunications after the Econe consecrations, lifted in 2009), the loss of parishes and schools, and the charge of disobedience. Their identity is constituted through the Roman liturgy and the pre-conciliar magisterium, so they refuse the exits that would resolve their position: full submission to the Council or sedevacantism. They maintain parallel altars, seminaries, and schools while seeking regularization.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, sspx_traditionalist_clergy, payer,
    organized, generational, identity_locked, global).

% Lay families attached to the traditional rite and catechism. They travel long distances to irregular chapels, forgo ordinary parish life and social standing, and face liturgical uncertainty that changes with each papal document. Their children's formation depends on institutions that a decree can suppress. They have no vote and no institutional voice; their available exits are geographic (move to an indult parish), juridical (submit to the reformed rite), or ecclesial (join a sedevacantist or Eastern Catholic community).
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, traditional_catholic_faithful, payer,
    powerless, biographical, constrained, local).

% The mass of Catholics who received the vernacular liturgy and post-conciliar catechesis. They gained intelligibility, participation, and a less juridical practice; they also received attenuated doctrinal formation, lost the inherited liturgical patrimony, and bear the polarization between the traditionalist and conciliar wings. Their choices are constrained by geography, family, and belief: they can drift toward secularity, join a traditionalist chapel, or remain in a parish administered by the conference.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, ordinary_lay_faithful, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_authority__rupture_reading, ordinary_lay_faithful, payer).

% Traditionalists who conclude that the post-conciliar popes are not true popes because the Church cannot teach error. They are outside the canonical conversation and are shunned by the SSPX as much as by the conciliar establishment. They would say the Council's documents are not merely defective but non-magisterial. Their exclusion marks the boundary of what mainstream traditionalist organizations permit themselves to say.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, sedevacantist_groups, excluded,
    moderate, generational, trapped, regional).

% Historians and theologians who study the Council's drafting and reception. Some (the Bologna school) read it as a decisive discontinuity in the history of Catholic Christianity; others argue for continuity or for an unresolved composite of incompatible rationales. They hold no enforcement power but can testify to the record: the conciliar debates, the minority fathers, the post-conciliar commissions, and the successive papal policies toward the old rite.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__rupture_reading, church_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_authority__rupture_reading, conciliar_reform_coalition).
narrative_ontology:fixing_cost_class(vatican_ii_authority__rupture_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single canonical and sacramental order over a global church: valid sacraments, juridical governance, a shared vernacular liturgy, and a working accommodation between ecclesial authority and modern pluralist states. Whatever its doctrinal effect, the arrangement coordinates the daily religious life of roughly a billion people.
% TRANSFER_FUNCTION: Moves religious legitimacy and institutional authority from the pre-conciliar magisterium and the traditional liturgical patrimony to the post-conciliar theological establishment. It requires religious submission of intellect and will to non-infallible teaching, extracts liturgical practice, financial support, and obedience from traditional communities, and distributes positions, funding, and interpretive authority to those aligned with the reform.
% ABSENT_VOICES: The traditionalist minority at the Council (the Coetus Internationalis Patrum) was outvoted and its objections were not written into the documents; the lay faithful were not consulted about the liturgical reform; the dead magisterium (Pius IX through Pius XII) cannot testify; sedevacantists and the SSPX are canonically excluded from the conversation. If present, these voices would argue that the Council's texts contradict prior teaching and that the post-conciliar policies amount to a rupture.
% DISAPPEARANCE_RATIONALE: If the post-conciliar settlement vanished overnight, the Tridentine rite would return as the normative liturgy, episcopal conferences would lose their legislative standing, the ecumenical and interreligious apparatus would be reoriented, the reform coalition would lose its institutional positions, and the traditionalist communities would be regularized or vindicated. The Church's governance, finances, and relations with modern states would reorganize around the pre-conciliar framework.
% FOUNDING_PROBLEM: How a global Church should engage twentieth-century modernity after the Second World War: intelligible and participatory liturgy, historical-critical scripture scholarship, ecumenical and interreligious relations, religious liberty, and governance more responsive to local churches and to the laity.
% FOUNDING_PROBLEM_CORROBORATION: The Council's stated aim (aggiornamento) is attested by the conciliar documents, by periti memoirs, and by secular historians. Whether it solved or aggravated the problem is disputed: the post-conciliar magisterium attests renewal and continuity; traditionalist communities attest crisis; the Bologna school of historians reads the Council as a decisive discontinuity; and the successive reversals of papal policy toward the old rite (1984 indult, 2007 Summorum Pontificum, 2021 Traditionis Custodes) attest that the settlement has not stabilized. Independent observers remain divided on whether the founding problem is resolved.
narrative_ontology:disappearance_verdict(vatican_ii_authority__rupture_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_authority__rupture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_authority__rupture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_authority__rupture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_authority__rupture_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_authority__rupture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_authority__rupture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_authority__rupture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are authored for the post-conciliar authority arrangement as the rupture reading assesses it, over the interval 1962-2025. Extractiveness (0.68) is high because the arrangement requires religious submission of intellect and will to teaching the reading holds to contradict prior magisterial teaching, and because the liturgical reform was imposed on the whole Church rather than negotiated. Suppression (0.72) is higher still because persistence has depended on coercion at key moments: the 1969 missal and the restriction of the old rite, the 1988 excommunications after the Econe consecrations, and the 2021 Traditionis Custodes after a period of relief. Theater (0.45) is moderate: the hermeneutic-of-continuity presentation absorbs each reversal into a narrative of uninterrupted fidelity, while the operational record (restrict, permit, restrict) is policy management. Accessibility collapse (0.55) is middling because real exits exist (SSPX, FSSP, Eastern Catholic churches, sedevacantism, Orthodoxy, secular exit), and resistance (0.62) reflects the persistent traditionalist counter-movement. All three tracked metrics share one time grid (1962, 1965, 1969, 1975, 1988, 2007, 2021, 2025).
 *
 * PERSPECTIVAL GAP:
 *   From the magisterial seat the arrangement is the legitimate pastoral governance of a universal Church and enforcement is ordinary canonical discipline. From the SSPX seat the same acts are the coercion of error: the old rite suppressed, the family altars removed, bishops excommunicated for consecrating successors to a tradition the Church had always taught. From the ordinary lay seat it is simply parish life. From the sedevacantist seat it is not even magisterial authority. The engine computes these seat divergences from the declared structural data; this story does not adjudicate the theological truth of the readings.
 *
 * DIRECTIONALITY LOGIC:
 *   The post-conciliar magisterium and the reform coalition sit near the beneficiary end (d low): they hold the offices, define the interpretation, and receive the obedience the arrangement produces. The SSPX clergy and the traditional faithful sit near the target end (d high): they bear the penalties, the liturgical deprivation, and the loss of parochial standing, and identity-lock keeps them from converting their position into a clean exit. The ordinary faithful sit near symmetric (d around 0.5): they receive real goods (intelligibility, participation) and bear diffuse costs (patrimony, polarization). Sedevacantists are structurally excluded: they have exited the authority relation by denying it, which converts suppression into marginality rather than obedience.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading guards against two misclassifications. A pure rope reading would treat the post-conciliar settlement as coordination alone and miss the enforcement record and the concentrated costs on traditionalists. A pure snare reading would treat the sacramental and pastoral coordination as nothing but cover and miss the genuine religious life the institution coordinates. The tangled-rope characterization keeps both: the coordination is real and the extraction is asymmetric. The mandatrophy question is whether the Council's pastoral mandate still serves its founding problem; the oscillation of papal policy (restrict, permit, restrict) indicates that the mandate is contested rather than resolved, which is why the founding problem is authored as contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the vatican_ii_authority kernel: is the rupture reading the correct construal of the Council, or is the continuity reading or the composite-overdetermination reading correct?',
    'Textual comparison of the sixteen conciliar documents against the pre-conciliar magisterial corpus; historical reconstruction of drafting intentions and post-conciliar reception; theological assessment of the nature of doctrinal development.',
    'If continuity is correct, the extraction measured here is a misreading and the constraint sits closer to the rope end. If rupture is correct, the post-conciliar settlement is substantially extractive for traditionalists. If composite overdetermination is correct, no single epsilon applies cleanly and the kernel may need a different decomposition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Which reading of the Vatican II kernel is correct.').

omega_variable(
    doctrinal_contradiction_status,
    'Are the alleged contradictions between conciliar texts and prior teaching genuine irreconcilable contradictions, or apparent contradictions resolvable by a development-of-doctrine account?',
    'Line-by-line comparison of contested texts (Dignitatis Humanae against Quanta Cura and Mirari Vos; Nostra Aetate against prior teaching on the Jews; Unitatis Redintegratio against Mortalium Animos; Sacrosanctum Concilium against Quo Primum), distinguishing the deposit of faith from its formulation.',
    'Determines whether the rupture reading''s foundational axiom is supported; if resolved in continuity''s favor, the beneficiary and victim structure of this story shifts substantially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(doctrinal_contradiction_status, conceptual, 'Whether conciliar texts genuinely contradict prior magisterial teaching.').

omega_variable(
    beneficiary_capture,
    'Do the gains of the post-conciliar settlement accrue to an identifiable reform coalition, or diffusely to the institution and its ordinary members?',
    'Institutional analysis of appointments, funding, and interpretive authority across the curia, universities, and liturgical bodies; comparison with the pre-conciliar distribution of offices.',
    'If concentrated, the arrangement is snare-like at the beneficiary seats and the named gain flow holds; if diffuse, the inertial reading gains force and the gain flow should be revised.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_capture, empirical, 'Whether a reform coalition captures the settlement''s gains.').

omega_variable(
    suppression_mechanism,
    'Is the suppression experienced by traditionalists structural (canonical penalties, liturgical restrictions) or internalized (identity fusion that carries the penalties after formal relief)?',
    'Trajectory after 2007: Summorum Pontificum removed most structural restrictions, yet traditionalist identity and dependence persisted, and 2021 re-imposed restrictions. Post-exit behavior of those who leave the traditionalist milieu would distinguish the mechanisms.',
    'If internalized, effective suppression is higher than the canonical measures suggest and the identity_locked exit dominates; if structural, the suppression series tracks policy directly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of traditionalist identity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_authority__rupture_reading, 1962, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t1962, vatican_ii_authority__rupture_reading, theater_ratio, 1962, 0.2).
narrative_ontology:measurement(vati_tr_t1965, vatican_ii_authority__rupture_reading, theater_ratio, 1965, 0.3).
narrative_ontology:measurement(vati_tr_t1969, vatican_ii_authority__rupture_reading, theater_ratio, 1969, 0.38).
narrative_ontology:measurement(vati_tr_t1975, vatican_ii_authority__rupture_reading, theater_ratio, 1975, 0.42).
narrative_ontology:measurement(vati_tr_t1988, vatican_ii_authority__rupture_reading, theater_ratio, 1988, 0.46).
narrative_ontology:measurement(vati_tr_t2007, vatican_ii_authority__rupture_reading, theater_ratio, 2007, 0.52).
narrative_ontology:measurement(vati_tr_t2021, vatican_ii_authority__rupture_reading, theater_ratio, 2021, 0.5).
narrative_ontology:measurement(vati_tr_t2025, vatican_ii_authority__rupture_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(vati_be_t1962, vatican_ii_authority__rupture_reading, base_extractiveness, 1962, 0.3).
narrative_ontology:measurement(vati_be_t1965, vatican_ii_authority__rupture_reading, base_extractiveness, 1965, 0.42).
narrative_ontology:measurement(vati_be_t1969, vatican_ii_authority__rupture_reading, base_extractiveness, 1969, 0.58).
narrative_ontology:measurement(vati_be_t1975, vatican_ii_authority__rupture_reading, base_extractiveness, 1975, 0.62).
narrative_ontology:measurement(vati_be_t1988, vatican_ii_authority__rupture_reading, base_extractiveness, 1988, 0.72).
narrative_ontology:measurement(vati_be_t2007, vatican_ii_authority__rupture_reading, base_extractiveness, 2007, 0.55).
narrative_ontology:measurement(vati_be_t2021, vatican_ii_authority__rupture_reading, base_extractiveness, 2021, 0.66).
narrative_ontology:measurement(vati_be_t2025, vatican_ii_authority__rupture_reading, base_extractiveness, 2025, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t1962, vatican_ii_authority__rupture_reading, suppression_requirement, 1962, 0.25).
narrative_ontology:measurement(vati_su_t1965, vatican_ii_authority__rupture_reading, suppression_requirement, 1965, 0.35).
narrative_ontology:measurement(vati_su_t1969, vatican_ii_authority__rupture_reading, suppression_requirement, 1969, 0.58).
narrative_ontology:measurement(vati_su_t1975, vatican_ii_authority__rupture_reading, suppression_requirement, 1975, 0.62).
narrative_ontology:measurement(vati_su_t1988, vatican_ii_authority__rupture_reading, suppression_requirement, 1988, 0.8).
narrative_ontology:measurement(vati_su_t2007, vatican_ii_authority__rupture_reading, suppression_requirement, 2007, 0.5).
narrative_ontology:measurement(vati_su_t2021, vatican_ii_authority__rupture_reading, suppression_requirement, 2021, 0.7).
narrative_ontology:measurement(vati_su_t2025, vatican_ii_authority__rupture_reading, suppression_requirement, 2025, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_authority__rupture_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_authority__rupture_reading, vatican_ii_authority__continuity_reading).
narrative_ontology:affects_constraint(vatican_ii_authority__rupture_reading, vatican_ii_authority__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the vatican_ii_authority kernel: the rupture reading (this story), the continuity reading, and the composite-overdetermination reading are three constraints over one persisting commitment. They share the referent (the Council and its post-conciliar settlement) and differ in the reading, so their epsilon values are not comparable as measurements of one thing; each is a reading-indexed assessment. The rupture reading supplies the textual-contradiction evidence that the composite reading treats as unresolvable and that the continuity reading treats as development.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
