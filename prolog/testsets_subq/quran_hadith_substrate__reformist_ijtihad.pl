% ============================================================================
% CONSTRAINT STORY: quran_hadith_substrate__reformist_ijtihad
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_hadith_substrate__reformist_ijtihad, []).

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
 *   constraint_id: quran_hadith_substrate__reformist_ijtihad
 *   human_readable: Reformist Ijtihad Mandate: Quranic Ethical Trajectory over Literalist Hadith Application
 *   domain: religious/legal_interpretive
 *
 * SUMMARY:
 *   This story authors one reading of the quran_hadith_substrate kernel: the
 *   reformist-ijtihad reading, which holds that where classical rulings
 *   conflict with contemporary ethics, human-rights norms, or maslaha,
 *   contextual ijtihad is mandatory rather than optional, and that the
 *   Quran's ethical trajectory outranks literalist application of the hadith
 *   corpus. It is a single reading, not a survey: traditionalist_taqlid and
 *   state_hybrid are separate constraints in the same family, linked here
 *   through network.affects_constraints, each with its own epsilon,
 *   beneficiary and victim sets, and institutional carriers. The reading's
 *   claim is normative-hermeneutic: revelation is ethically progressive and
 *   the canon is historically situated. Its structural position is double:
 *   where it has institutional backing (state fatwa councils, reformed family
 *   codes, universities) it is a moderate-epsilon constraint redistributing
 *   interpretive authority from madhhab and hadith-literalist establishments
 *   to credentialed reformist scholars; where it lacks backing it is itself
 *   the suppressed party. The metrics describe the reading as it operates
 *   with partial institutional backing, across the stylized thirty-unit
 *   interval, which represents roughly three decades of uneven
 *   institutionalization.
 *
 * KEY AGENTS:
 *   - reformist_jurists: agenda setter (moderate power, constrained exit) - formulates the mandate and gains interpretive authority
 *   - state_religious_authorities: agenda setter and beneficiary (institutional power, arbitrage exit) - adopts reformist reasoning selectively for legitimacy
 *   - progressive_muslim_congregants: beneficiary (moderate power, constrained exit) - receives relief, bears community friction
 *   - women_under_classical_family_law_rulings: beneficiary (powerless, constrained exit) - statutory relief is the stake
 *   - queer_muslims: beneficiary with residual cost (powerless, identity-locked exit) - partial relief only
 *   - religious_minorities: beneficiary (powerless, constrained exit) - equal-citizenship arguments
 *   - classical_madhhab_ulema: payer (institutional power, mobile exit) - loses interpretive monopoly, not livelihood
 *   - ahl_al_hadith_establishment: payer (organized power, constrained exit) - evidentiary core attacked
 *   - international_human_rights_bodies: analytical observer (institutional power, analytical exit) - supplies benchmarks, no enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_hadith_substrate__reformist_ijtihad, 0.42).
domain_priors:suppression_score(quran_hadith_substrate__reformist_ijtihad, 0.28).
domain_priors:theater_ratio(quran_hadith_substrate__reformist_ijtihad, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_hadith_substrate__reformist_ijtihad, extractiveness, 0.42).
narrative_ontology:constraint_metric(quran_hadith_substrate__reformist_ijtihad, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(quran_hadith_substrate__reformist_ijtihad, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_hadith_substrate__reformist_ijtihad, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(quran_hadith_substrate__reformist_ijtihad, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_hadith_substrate__reformist_ijtihad, tangled_rope).
narrative_ontology:human_readable(quran_hadith_substrate__reformist_ijtihad, "Reformist Ijtihad Mandate: Quranic Ethical Trajectory over Literalist Hadith Application").
narrative_ontology:topic_domain(quran_hadith_substrate__reformist_ijtihad, "religious/legal_interpretive").

domain_priors:requires_active_enforcement(quran_hadith_substrate__reformist_ijtihad).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_hadith_substrate__reformist_ijtihad, '35da1ec6-771c-497d-a644-54374e7ae1cf').
narrative_ontology:cs_kernel_codification('35da1ec6-771c-497d-a644-54374e7ae1cf', fixed_text).
narrative_ontology:cs_authority_grounding('35da1ec6-771c-497d-a644-54374e7ae1cf', expertise).
narrative_ontology:cs_interpretation_layer_present('35da1ec6-771c-497d-a644-54374e7ae1cf').
narrative_ontology:cs_reading_relation('35da1ec6-771c-497d-a644-54374e7ae1cf', quran_hadith_substrate__traditionalist_taqlid, forecloses).
narrative_ontology:cs_reading_relation('35da1ec6-771c-497d-a644-54374e7ae1cf', quran_hadith_substrate__state_hybrid, influences).
narrative_ontology:cs_axiom('35da1ec6-771c-497d-a644-54374e7ae1cf', foundational, quranic_ethical_trajectory_hermeneutically_prior).
narrative_ontology:cs_axiom_status(quranic_ethical_trajectory_hermeneutically_prior, holdable).
narrative_ontology:cs_axiom_grounding('35da1ec6-771c-497d-a644-54374e7ae1cf', quranic_ethical_trajectory_hermeneutically_prior, theological).
narrative_ontology:cs_axiom('35da1ec6-771c-497d-a644-54374e7ae1cf', foundational, classical_ruling_defeasible_by_contemporary_maslaha).
narrative_ontology:cs_axiom_status(classical_ruling_defeasible_by_contemporary_maslaha, holdable).
narrative_ontology:cs_axiom_grounding('35da1ec6-771c-497d-a644-54374e7ae1cf', classical_ruling_defeasible_by_contemporary_maslaha, instrumental).
narrative_ontology:cs_reference_frame('35da1ec6-771c-497d-a644-54374e7ae1cf', quranic_ethical_progression_as_normative_core).
narrative_ontology:cs_drift_state('35da1ec6-771c-497d-a644-54374e7ae1cf', post_classical_canonization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('35da1ec6-771c-497d-a644-54374e7ae1cf', '').
narrative_ontology:cs_kernel_id(quran_hadith_substrate__reformist_ijtihad, quran_hadith_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__reformist_ijtihad, progressive_muslim_congregants).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__reformist_ijtihad, women_under_classical_family_law_rulings).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__reformist_ijtihad, queer_muslims).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__reformist_ijtihad, religious_minorities).
narrative_ontology:constraint_victim(quran_hadith_substrate__reformist_ijtihad, classical_madhhab_ulema).
narrative_ontology:constraint_victim(quran_hadith_substrate__reformist_ijtihad, ahl_al_hadith_establishment).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__reformist_ijtihad, state_religious_authorities).
narrative_ontology:constraint_victim(quran_hadith_substrate__reformist_ijtihad, queer_muslims).
narrative_ontology:constraint_vindicates(quran_hadith_substrate__reformist_ijtihad, quranic_ethical_progression).
narrative_ontology:constraint_vindicates(quran_hadith_substrate__reformist_ijtihad, maslaha_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Trains in the classical disciplines (fiqh, hadith criticism, usul al-fiqh) but argues that maslaha, human-rights norms, and the Quran's ethical direction defease older rulings when the two conflict. Issues fatwas, teaches in universities, writes, or serves in state councils. This is the seat that formulates the mandate and the seat that gains interpretive authority when the mandate is applied; the credentials and institutions held are the same tradition being revised, which is what constrains exit.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, reformist_jurists, agenda_setter,
    moderate, biographical, constrained, national).

% Ministries, mufti offices, and fatwa councils that can adopt reformist reasoning where it confers legitimacy (family law, finance, minority affairs) and keep classical rulings where political order favors them. They fund or defund the jurists, control courts and curricula, and can switch interpretive line with political change. They collect legitimacy by appearing responsive to human-rights norms while bearing little doctrinal risk.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, state_religious_authorities, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(quran_hadith_substrate__reformist_ijtihad, state_religious_authorities, beneficiary).

% Lay and semi-trained Muslims who want to remain observant while aligning the tradition with modern moral commitments. They cite reformist scholarship, form study circles and advocacy groups, and experience the rulings as either relief or rebuke. They bear the community friction and accusations of dilution, and receive conscience-compatible practice, but they do not administer the interpretation.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, progressive_muslim_congregants, beneficiary,
    moderate, biographical, constrained, global).

% Live under codes assigning guardianship, divorce asymmetry, custody and inheritance weights derived from classical rulings. Reformist ijtihad is the main argumentative resource for statutory change in their favor: where it is applied they gain rights, where it is not they remain bound. Exit from the legal regime is limited by nationality and from the community by social cost.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, women_under_classical_family_law_rulings, beneficiary,
    powerless, biographical, constrained, national).

% Bear the sharpest classical rulings and the sharpest limits of the reformist project: much reformist jurisprudence defends gender reform while declining to affirm same-sex relations, so they receive partial relief (decriminalization discourse, anti-violence protections) without full recognition. Leaving community or faith is a self-rupture, and staying means remaining the subject of the debate rather than a participant in it.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, queer_muslims, beneficiary,
    powerless, biographical, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(quran_hadith_substrate__reformist_ijtihad, queer_muslims, payer).

% Non-Muslim citizens and heterodox Muslim communities (Shia, Ahmadi, Ibadi) living under orders where classical rulings structure personal status, testimony standards, and civic standing. Reformist ijtihad argues for equal citizenship and against apostasy-based coercion; they benefit when it takes institutional effect, but they are rarely seated at the interpretive table and cannot rely on it.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, religious_minorities, beneficiary,
    powerless, biographical, constrained, national).

% Hold the established chairs: courts, universities, awqaf, and chains of transmission in the Hanafi, Maliki, Shafi'i and Hanbali schools. Reformist ijtihad treats their rulings as defeasible by context, which erodes the premise that their consensus is authoritative. They can keep posts in state institutions and adapt their scholarship, so what they lose is interpretive monopoly rather than livelihood.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, classical_madhhab_ulema, payer,
    institutional, generational, mobile, national).

% Organized movements and Gulf-funded institutions whose authority rests on literal application of the hadith corpus and suspicion of ethical reinterpretation. The reformist mandate attacks their evidentiary core directly, so there is little alternative market for their central claim. They are well resourced and campaign vigorously; they pay in legitimacy wherever reformist readings spread.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, ahl_al_hadith_establishment, payer,
    organized, generational, constrained, global).

% Treaty bodies, courts, and NGOs that review state implementation and name the legal effects of classical rulings. Neither collecting from nor paying into the constraint, they supply the vocabularies and benchmarks that reformist jurists invoke and that states cite. They can see the whole structure and have no enforcement power beyond reporting.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__reformist_ijtihad, international_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, textually grounded method for deciding what binds when an inherited ruling and contemporary moral consensus diverge, so that a global community with no central authority can update practice without abandoning revelation.
% TRANSFER_FUNCTION: Moves interpretive authority and its attached goods (institutional posts, legal effect, legitimacy) from madhhab and hadith-literalist establishments to reformist jurists and the state councils adopting their reasoning; secondarily moves relief from legal burdens toward women, queer Muslims, and religious minorities where the reasoning is applied.
% ABSENT_VOICES: Lay believers without scholarly credentials, especially women and queer Muslims, are structurally absent from the councils that produce the rulings even where they are the stated beneficiaries; conservative rural congregations and traditionalist scholars excluded from reformist fora would object that the reading makes modern ethics the master and the text the servant. They sit outside the credentialed institutions that generate interpretation.
% DISAPPEARANCE_RATIONALE: If the mandate vanished overnight, fatwa councils, family-law codes, university curricula, and the activist networks pressing them would reorganize; women, queer Muslims, and minorities would face the classical rulings without the countervailing interpretation, and traditionalist institutions would recover monopoly. The Quranic text would remain, so the underlying tension would regenerate, but the institutional forms and the distribution of authority would shift materially.
% FOUNDING_PROBLEM: Classical jurisprudence was canonized in agrarian, pre-modern societies; Muslims now live under states, legal systems, and moral vocabularies (human rights, medical ethics, gender equality) that did not exist at canonization, and they need an account of how the revealed sources bind them in these conditions.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the reformist beneficiary set by: (a) classical madhhab and hadith-literalist authorities themselves, who concede the historical situatedness of many rulings while denying the ijtihad remedy; (b) international human-rights bodies and domestic courts documenting the continuing legal effects on women and minorities; (c) historians of the canonization period, who are not dependent on any theological party. No traditionalist authority corroborates that the problem demands contextual ijtihad; the divergence is over the remedy, not the existence of the tension.
narrative_ontology:disappearance_verdict(quran_hadith_substrate__reformist_ijtihad, world_rearranges).
narrative_ontology:founding_problem_status(quran_hadith_substrate__reformist_ijtihad, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_hadith_substrate__reformist_ijtihad, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_hadith_substrate__reformist_ijtihad, 'none', 1).
narrative_ontology:epsilon_provenance(quran_hadith_substrate__reformist_ijtihad, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_hadith_substrate__reformist_ijtihad_tests).
:- end_tests(quran_hadith_substrate__reformist_ijtihad_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.42 (moderate): the reading transfers interpretive authority and its attached institutional goods from established seats, and it also concentrates adjudication in a credentialed class while lay believers bear the cost of contested rulings; it delivers real relief at the same time, and its operation is largely argumentative, with exits left open, so it sits below the midpoint. Suppression 0.28 is the reading's own coercive footprint: it argues rather than coerces, and its state-backed impositions (family codes) are a small part of what it does; the coercion it meets is far larger than the coercion it deploys. Theater 0.32: conferences, statements, and state-sponsored reform that changes little in courtrooms form a performative layer that grows across the interval as discourse institutionalizes faster than practice. Accessibility collapse 0.35: alternatives persist (taqlid, other madhhabs, secular exit), so nothing closes off once the reading is understood. Resistance 0.66: strong from traditionalist and hadith-literalist quarters, and internal, as feminist and queer readings press further than the reformist mainstream wants to go. Claimed type tangled_rope is a structural judgment, not a reading of the metrics: the arrangement solves a genuine coordination problem and in the same structure transfers authority asymmetrically and requires institutional enforcement to have legal effect. The claim and the metrics are authored independently; where the engine diverges, the divergence is the data. All temporal metrics share one grid (0, 6, 12, 18, 24, 30) so no value is backfilled from an end state; suppression_requirement falls because the reading's maintenance shifted from institutional coercion toward normalized discourse.
 *
 * PERSPECTIVAL GAP:
 *   From the reformist jurist's seat the constraint is coordination: it keeps Muslims inside the tradition while updating it, and the losses of the traditional establishment are the price of correcting an obsolete monopoly. From the madhhab or hadith-literalist seat the same structure is extraction: a competing credentialed class takes interpretive authority by declaring inherited consensus defeasible, and the Quranic-trajectory criterion licenses whatever the reformer's ethics already prefers. From the woman's or queer Muslim's seat it is unreliable subsidy: relief where the reformer's politics reach, withholding where they do not. From the state council's seat it is a resource: a doctrinal language converting human-rights pressure into legitimacy without surrendering control of courts. The engine computes these seats from the structural data; nothing here adjudicates them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are progressive congregants, women under classical family-law codes, queer Muslims, and religious minorities: the rulings reduce their burdens where applied, so they should derive toward the beneficiary end, modulated by constrained or identity-locked exits that prevent relief from becoming real mobility. Queer Muslims, identity-locked, should sit nearer the target end than the other beneficiaries precisely because exit from community is the one thing the reading cannot give them. Declared victims are the classical madhhab ulema (institutional, mobile exit - they can adapt and keep posts) and the hadith-literalist establishment (organized, constrained exit - their authority has no alternative market), so the former should be damped as targets and the latter should derive nearer the target end. State religious authorities are agenda setters with arbitrage-grade exit: they switch lines with politics and collect legitimacy, so they derive near the beneficiary end even while administering the constraint. No directionality overrides are authored: the declarations plus exit options already distinguish these seats, and an override keyed to a shared power atom would contaminate every other seat at the same atom.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading the arrangement as pure coordination (rope) would make the authority transfer to a credentialed class and the dependence on state institutions invisible, presenting as consensus something that is contested. Reading it as pure extraction (snare) would make the genuine function invisible: it does keep a global community from breaking on its own text, and its beneficiaries are largely not the people who administer it. Tangled rope records both. The founding-problem interview supports live rather than dead: outside parties (human-rights bodies, historians, and even the traditionalist establishment) attest the persistence of the tension while disputing the reformist remedy. A dead-status plus world-rearranges verdict would have flagged capture; here the mismatch does not arise, because what is at stake is a live problem with a contested remedy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement with the sibling readings of quran_hadith_substrate actually sit?',
    'Compare this reading against quran_hadith_substrate__traditionalist_taqlid and quran_hadith_substrate__state_hybrid on the authority-conferring element: this reading grounds binding authority in the Quran''s ethical trajectory plus contextual maslaha, taqlid in madhhab consensus, state_hybrid in political sovereignty selecting among doctrines.',
    'If the difference were merely rhetorical (all three honoring the same rulings), the readings would collapse into one constraint with one epsilon; if the difference is at the level of what makes a ruling binding, as authored, they are three constraints with different beneficiary sets and different epsilons.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame note: this constraint is one reading of the quran_hadith_substrate kernel; siblings are separate constraints, not perspectives inside this one.').

omega_variable(
    quranic_ethical_trajectory_determinacy,
    'Is the Quran''s ethical trajectory determinable independently of the interpreter''s prior moral commitments, or does it mirror them?',
    'Compare reformist derivations across communities: convergence on some questions (usury, orphan protection, inheritance fairness) and sharp divergence on others (same-sex relations, apostasy) that tracks the interpreters'' secular commitments rather than textual signals would indicate partial projection.',
    'If projection, the reading''s authority reduces to contemporary ethical preference dressed in exegesis, raising its extractiveness from traditional seats and weakening the claim that it interprets rather than replaces. If a genuine constraint, the reading has a discovery procedure independent of the jurist''s politics.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(quranic_ethical_trajectory_determinacy, conceptual, 'Whether the ethical-trajectory criterion constrains interpretation or merely rationalizes it.').

omega_variable(
    suppression_asymmetry,
    'Is the reformist reading a net suppressor or a net suppressed party? The measured suppression (0.28) is its own coercive footprint, but it is also the target of counter-mobilization (apostasy prosecutions, blasphemy cases, publication bans, revoked licenses).',
    'Count enforcement actions in each direction across jurisdictions over the interval: state prosecutions of reformists versus state adoptions of reformist doctrine.',
    'If overwhelmingly suppressed rather than suppressing, its global classification should read as a target-oriented constraint even where it operates as a low-suppression coordination mechanism with institutional backing; the direction of extraction inverts between jurisdictions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_asymmetry, empirical, 'The suppression metric measures the constraint''s own coercion, but this reading is also coercively opposed.').

omega_variable(
    state_instrumentalization,
    'When state religious authorities adopt reformist reasoning, is that ijtihad or legitimacy management?',
    'Track cases where the same authority adopts reformist reasoning in one domain (family law, finance) and classical rulings in an adjacent domain under the same ethical question (criminal law, apostasy). Cross-domain consistency indicates principled application; selectivity indicates capture.',
    'If captured, part of the attributed coordination benefit belongs to state authority rather than to the reformist method, and the state seat reads as collecting legitimacy from the arrangement rather than as administering a method. It is currently authored as a beneficiary with arbitrage-grade exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_instrumentalization, empirical, 'Whether state-backed application is principled ijtihad or selective legitimacy management.').

omega_variable(
    receipt_capture_ambiguity,
    'Who receives the gains of this reading: the congregants relieved, the jurists gaining interpretive authority, the states gaining legitimacy, or the wider public gaining a more coherent legal ethics?',
    'Trace who gains what over the interval per seat: appointments, funding, legal effect, public legitimacy. If no single seat dominates, the receipt is diffuse.',
    'If jurists or states capture most of the gain, the constraint reads as a professional-authority transfer dressed as ethical reform, which pushes the receipt toward a named seat rather than diffuse; if gains are spread, the diffuse receipt supports the tangled-rope reading authored here.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(receipt_capture_ambiguity, conceptual, 'Receipt-surface ambiguity: gain_flow is authored as diffuse, but capture by jurists or by the state cannot be excluded.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_hadith_substrate__reformist_ijtihad, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quran_hadith_substrate__reformist_ijtihad, theater_ratio, 0, 0.2).
narrative_ontology:measurement(qura_tr_t6, quran_hadith_substrate__reformist_ijtihad, theater_ratio, 6, 0.23).
narrative_ontology:measurement(qura_tr_t12, quran_hadith_substrate__reformist_ijtihad, theater_ratio, 12, 0.26).
narrative_ontology:measurement(qura_tr_t18, quran_hadith_substrate__reformist_ijtihad, theater_ratio, 18, 0.29).
narrative_ontology:measurement(qura_tr_t24, quran_hadith_substrate__reformist_ijtihad, theater_ratio, 24, 0.31).
narrative_ontology:measurement(qura_tr_t30, quran_hadith_substrate__reformist_ijtihad, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quran_hadith_substrate__reformist_ijtihad, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(qura_be_t6, quran_hadith_substrate__reformist_ijtihad, base_extractiveness, 6, 0.37).
narrative_ontology:measurement(qura_be_t12, quran_hadith_substrate__reformist_ijtihad, base_extractiveness, 12, 0.39).
narrative_ontology:measurement(qura_be_t18, quran_hadith_substrate__reformist_ijtihad, base_extractiveness, 18, 0.4).
narrative_ontology:measurement(qura_be_t24, quran_hadith_substrate__reformist_ijtihad, base_extractiveness, 24, 0.41).
narrative_ontology:measurement(qura_be_t30, quran_hadith_substrate__reformist_ijtihad, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t0, quran_hadith_substrate__reformist_ijtihad, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(qura_su_t6, quran_hadith_substrate__reformist_ijtihad, suppression_requirement, 6, 0.34).
narrative_ontology:measurement(qura_su_t12, quran_hadith_substrate__reformist_ijtihad, suppression_requirement, 12, 0.32).
narrative_ontology:measurement(qura_su_t18, quran_hadith_substrate__reformist_ijtihad, suppression_requirement, 18, 0.31).
narrative_ontology:measurement(qura_su_t24, quran_hadith_substrate__reformist_ijtihad, suppression_requirement, 24, 0.29).
narrative_ontology:measurement(qura_su_t30, quran_hadith_substrate__reformist_ijtihad, suppression_requirement, 30, 0.28).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_hadith_substrate__reformist_ijtihad, identity_coordination).
narrative_ontology:affects_constraint(quran_hadith_substrate__reformist_ijtihad, quran_hadith_substrate__traditionalist_taqlid).
narrative_ontology:affects_constraint(quran_hadith_substrate__reformist_ijtihad, quran_hadith_substrate__state_hybrid).

% DUAL FORMULATION NOTE:
% quran_hadith_substrate is decomposed into one constraint per reading because the readings have different epsilons, different beneficiary sets, and different institutional carriers: reformist_ijtihad (this story; moderate epsilon; beneficiaries are marginalized congregants; carriers are reformist scholars and state councils), traditionalist_taqlid (beneficiaries are madhhab establishments; carriers are courts and awqaf), state_hybrid (beneficiaries are state authorities; carrier is sovereignty). They share the texts, not the constraint. The edges carry the dependency: the Quran-trajectory argument cites the same corpus as taqlid, and the state hybrid borrows from both.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
