% ============================================================================
% CONSTRAINT STORY: gdpr_article_3_scope__effects_jurisdiction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gdpr_article_3_scope__effects_jurisdiction_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: gdpr_article_3_scope__effects_jurisdiction_reading
 *   human_readable: GDPR Article 3(2) Effects-Based Extraterritorial Scope
 *   domain: technology_governance/international_law/privacy_regulation
 *
 * SUMMARY:
 *   This constraint is the effects-jurisdiction reading of GDPR Article 3: it
 *   holds that EU data-protection law attaches wherever processing produces
 *   effects on people in the EU, and that Article 3(2)'s targeting and
 *   monitoring test is the operational expression of that principle
 *   regardless of where the controller or processor is established. The
 *   reading treats extraterritorial scope as the protective extension of a
 *   fundamental right, not as a market condition and not as a sovereignty
 *   violation. Epsilon is authored over the standing arrangement of
 *   extraterritorial application as it actually operates: substantial
 *   compliance transfer from non-EU controllers and processors toward the EU
 *   protection regime, real but unevenly distributed coercion, and a genuine
 *   coordination core in the form of one interoperable protection baseline
 *   for cross-border data. The sibling readings author epsilon over the same
 *   arrangement from different premises: the market-access reading treats the
 *   same rule as a conditional entry requirement and would locate the
 *   extraction in market exclusion rather than in regulatory obligation; the
 *   territorial-sovereignty reading treats the same rule as an illegitimate
 *   assertion whose costs fall on third-country actors without a
 *   corresponding legitimate coordination function. The three are linked
 *   rather than averaged into one.
 *
 * KEY AGENTS:
 *   - eu_supervisory_authorities: Agenda setter (institutional/constrained) - interpret and enforce the scope rule, receive the authority it generates
 *   - european_commission: Agenda setter (institutional/constrained) - makes adequacy decisions and negotiates the external face of the rule
 *   - eu_data_subjects: Primary beneficiary (organized/constrained) - the stated object of protection
 *   - eu_established_controllers: Beneficiary and secondary payer (organized/constrained) - gains a level playing field, pays compliance costs
 *   - non_eu_controllers: Primary target (powerful/constrained) - bears the compliance transfer
 *   - global_cloud_processors: Primary target (powerful/constrained) - the structural chokepoint for enforcement pressure
 *   - third_country_governments: Excluded voice (institutional/constrained) - contest the reach but hold no seat in enforcement
 *   - non_eu_data_subjects: Excluded voice (powerless/trapped) - outside the effects test and without standing
 *   - civil_society_privacy_advocates: Analytical observer (organized/analytical) - produces the external evidence about how the rule is applied
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gdpr_article_3_scope__effects_jurisdiction_reading, 0.62).
domain_priors:suppression_score(gdpr_article_3_scope__effects_jurisdiction_reading, 0.55).
domain_priors:theater_ratio(gdpr_article_3_scope__effects_jurisdiction_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gdpr_article_3_scope__effects_jurisdiction_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(gdpr_article_3_scope__effects_jurisdiction_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(gdpr_article_3_scope__effects_jurisdiction_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gdpr_article_3_scope__effects_jurisdiction_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(gdpr_article_3_scope__effects_jurisdiction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gdpr_article_3_scope__effects_jurisdiction_reading, tangled_rope).
narrative_ontology:human_readable(gdpr_article_3_scope__effects_jurisdiction_reading, "GDPR Article 3(2) Effects-Based Extraterritorial Scope").
narrative_ontology:topic_domain(gdpr_article_3_scope__effects_jurisdiction_reading, "technology_governance/international_law/privacy_regulation").

domain_priors:requires_active_enforcement(gdpr_article_3_scope__effects_jurisdiction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gdpr_article_3_scope__effects_jurisdiction_reading, '97d57c19-a8f9-4c0b-8551-7c6c55700c78').
narrative_ontology:cs_kernel_codification('97d57c19-a8f9-4c0b-8551-7c6c55700c78', fixed_text).
narrative_ontology:cs_authority_grounding('97d57c19-a8f9-4c0b-8551-7c6c55700c78', lineage).
narrative_ontology:cs_interpretation_layer_present('97d57c19-a8f9-4c0b-8551-7c6c55700c78').
narrative_ontology:cs_reading_relation('97d57c19-a8f9-4c0b-8551-7c6c55700c78', gdpr_article_3_scope__territorial_sovereignty_reading, coexists_with).
narrative_ontology:cs_reading_relation('97d57c19-a8f9-4c0b-8551-7c6c55700c78', gdpr_article_3_scope__market_access_reading, influences).
narrative_ontology:cs_axiom('97d57c19-a8f9-4c0b-8551-7c6c55700c78', foundational, protection_follows_the_data_subject).
narrative_ontology:cs_axiom_status(protection_follows_the_data_subject, holdable).
narrative_ontology:cs_axiom_grounding('97d57c19-a8f9-4c0b-8551-7c6c55700c78', protection_follows_the_data_subject, deontological).
narrative_ontology:cs_axiom('97d57c19-a8f9-4c0b-8551-7c6c55700c78', secondary, targeting_and_monitoring_establish_scope).
narrative_ontology:cs_axiom_status(targeting_and_monitoring_establish_scope, holdable).
narrative_ontology:cs_axiom_grounding('97d57c19-a8f9-4c0b-8551-7c6c55700c78', targeting_and_monitoring_establish_scope, conventional).
narrative_ontology:cs_reference_frame('97d57c19-a8f9-4c0b-8551-7c6c55700c78', protection_follows_the_data_subject).
narrative_ontology:cs_drift_state('97d57c19-a8f9-4c0b-8551-7c6c55700c78', contemporary_adequacy_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('97d57c19-a8f9-4c0b-8551-7c6c55700c78', '').
narrative_ontology:cs_kernel_id(gdpr_article_3_scope__effects_jurisdiction_reading, gdpr_article_3_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__effects_jurisdiction_reading, eu_data_subjects).
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__effects_jurisdiction_reading, eu_supervisory_authorities).
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__effects_jurisdiction_reading, eu_established_controllers).
narrative_ontology:constraint_victim(gdpr_article_3_scope__effects_jurisdiction_reading, non_eu_controllers).
narrative_ontology:constraint_victim(gdpr_article_3_scope__effects_jurisdiction_reading, global_cloud_processors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gdpr_article_3_scope__effects_jurisdiction_reading, eu_established_controllers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% National data protection authorities, coordinated through the board of supervisors, interpret Article 3(2), receive complaints and breach notifications, decide which controllers are in scope, and issue fines. Their budget, staff, and legal authority come from the regime they administer and they cannot opt out of it; their discretion over enforcement priorities, lead-authority allocation, and fine sizing is where the practical meaning of the scope rule is settled.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, eu_supervisory_authorities, agenda_setter,
    institutional, generational, constrained, regional).

% Negotiates and adopts adequacy decisions, represents the Union in data-transfer disputes with third countries, and proposes amendments to the Regulation. It can widen or narrow the practical reach of the effects test through adequacy findings and international agreements, but it is bound by the Court's interpretation and by member-state politics.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, european_commission, agenda_setter,
    institutional, generational, constrained, continental).

% Hold rights of access, erasure, objection, and complaint against controllers wherever those controllers are established, and are represented by authorities and collective action bodies. They cannot opt out of data processing generally and depend on regulators to convert their rights into remedies.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, eu_data_subjects, beneficiary,
    organized, biographical, constrained, regional).

% Operate under the same obligations but with the certainty of being in scope, and gain when foreign competitors must meet the same standard to serve the Union market. They also pay compliance costs, and often argue that the extraterritorial rule is applied unevenly or that it burdens them with transfer-mechanism uncertainty they did not create.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, eu_established_controllers, beneficiary,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(gdpr_article_3_scope__effects_jurisdiction_reading, eu_established_controllers, payer).

% Fall in scope whenever they offer goods or services to people in the Union or monitor their behavior, even with no establishment there. They must appoint a representative, adopt transfer mechanisms, run impact assessments, designate data protection officers, and restructure product and advertising practices. Their options are to comply, geo-block or degrade service for Union users, restructure data flows, litigate, or withdraw from the market.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, non_eu_controllers, payer,
    powerful, biographical, constrained, global).

% Process Union personal data on behalf of controllers worldwide and are pulled into scope through the controller's obligations. They absorb the cost of transfer-mechanism instability, third-country government access demands, and contractual indemnities, and they are the structural chokepoint through which enforcement pressure on many downstream controllers is transmitted.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, global_cloud_processors, payer,
    powerful, biographical, constrained, global).

% Object to the extraterritorial reach through diplomatic channels, trade negotiations, blocking statutes, and challenges to adequacy decisions. They hold no seat in Union enforcement proceedings and cannot alter the scope rule directly, though their cooperation determines whether adequacy and transfer mechanisms exist at all.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, third_country_governments, excluded,
    institutional, generational, constrained, global).

% Whose data is processed by the same controllers that the effects test reaches only because Union residents are also affected. They get no protection from Article 3(2) and have no standing to complain to Union authorities; no one represents their interests at the table where the scope rule is decided.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, non_eu_data_subjects, excluded,
    powerless, biographical, trapped, global).

% Litigate and lobby on the scope question, file complaints on behalf of data subjects, and publish analyses of how enforcement is distributed. They hold no enforcement power and bear neither the fines nor the compliance costs, but they are the main external source of evidence about whether the effects test is applied as protection or as market condition.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__effects_jurisdiction_reading, civil_society_privacy_advocates, observer,
    organized, biographical, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gdpr_article_3_scope__effects_jurisdiction_reading, eu_supervisory_authorities).
narrative_ontology:fixing_cost_class(gdpr_article_3_scope__effects_jurisdiction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one interoperable baseline of data-protection obligations so that personal data can move across borders with predictable protections, and gives people in the Union a single expectation of protection regardless of where the entity processing their data is established.
% TRANSFER_FUNCTION: Moves compliance cost (legal, technical, organizational), fines, and market-entry friction from globally operating controllers and processors toward the Union protection regime and its supervisory apparatus, while moving data-protection guarantees toward Union data subjects.
% ABSENT_VOICES: Non-EU data subjects, whose data is processed by the same controllers but who get no protection and no standing, and third-country governments, whose firms are reached by the rule but who hold only diplomatic channels and no seat in enforcement. Both would argue that the effects test protects only people the Union represents while imposing obligations negotiated by no one at the table.
% DISAPPEARANCE_RATIONALE: If effects-based scope vanished overnight, non-EU controllers would fall outside the Regulation for Union-facing processing, representative requirements and transfer mechanisms would lose their jurisdictional anchor, adequacy decisions would matter mainly for transfers to established controllers, and the protection regime would shrink to the Union's territorial footprint. Compliance programs, officer appointments, adequacy diplomacy, and a substantial enforcement apparatus would reorganize around the narrower scope.
% FOUNDING_PROBLEM: Once personal data flowed across borders at scale, processing by entities with no Union establishment could evade Union data-protection law while affecting people living in the Union, leaving a protection gap that an establishment-only rule could not close.
% FOUNDING_PROBLEM_CORROBORATION: Union supervisory authorities, the Court's teleological reading of Article 3, and privacy advocates attest that the gap is real and still open, citing targeted advertising and offshore processing. Non-EU controllers, third-country governments, and trade lawyers attest that the gap is now addressed through adequacy and contractual mechanisms and that extraterritorial assertion duplicates other states' laws. No independent party attests that extraterritorial effects jurisdiction is the only available answer to the founding problem; the market-access reading attests that the same rule is now doing a different job.
narrative_ontology:disappearance_verdict(gdpr_article_3_scope__effects_jurisdiction_reading, world_rearranges).
narrative_ontology:founding_problem_status(gdpr_article_3_scope__effects_jurisdiction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gdpr_article_3_scope__effects_jurisdiction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gdpr_article_3_scope__effects_jurisdiction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gdpr_article_3_scope__effects_jurisdiction_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gdpr_article_3_scope__effects_jurisdiction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gdpr_article_3_scope__effects_jurisdiction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gdpr_article_3_scope__effects_jurisdiction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62: the compliance transfer is real, recurring, and largely decoupled from any EU-side service the non-EU controller receives, though it is not total - the protection standard it funds is a genuine public good. Suppression is 0.55 rather than higher because enforcement capacity is patchy and the one-stop-shop concentrates cases in a few lead authorities, while the formal sanctions (up to a percentage of global turnover, transfer suspension, market exclusion) are severe. Theater sits at 0.35: consent banners, paper standard contractual clauses, and representative appointments are partly performative, but the transfer-mechanism litigation and the largest fines are functional. Accessibility collapse is 0.48 because geo-blocking, data localization, contractual mechanisms, and market withdrawal remain available, at cost. Resistance is 0.55: non-EU controllers litigate and lobby, third-country governments legislate blocking statutes, and some member states resist strict interpretation. The measurement series runs on one shared time grid with the last two points marked as projections, reflecting the trajectory of enforcement maturity rather than re-measurement.
 *
 * PERSPECTIVAL GAP:
 *   The seat divergence is stark and structural. From the supervisory seat the rule is a mandate: it defines the population of controllers they must regulate and justifies their budget. From the non-EU controller seat the same rule is an obligation imposed by a legislature the agent did not elect, enforced through a market it cannot easily leave. From the EU data-subject seat it is a guarantee that rarely converts into a remedy. From the third-country government seat it is a jurisdiction grab dressed as consumer protection. The engine computes these per-seat divergences from power, exit, and directionality; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   EU data subjects are declared beneficiaries: the rule exists to extend protection to them and they bear none of the compliance transfer, so their directionality sits near the beneficiary end, modulated by their constrained exit from data processing generally. Supervisory authorities are declared beneficiaries because enforcement authority, case flow, and fine revenue accrue to them. EU-established controllers are beneficiaries with a payer secondary role: they face the same obligations but gain competitive parity when foreign rivals must meet the same standard to serve the market. Non-EU controllers and global cloud processors are the targets: they pay the compliance transfer with constrained exit (leave the EU market, geo-block, restructure, or litigate) and no share in the rule-making. Third-country governments and non-EU data subjects are excluded rather than coordinated - their exclusion is a structural feature of the scope rule, not an accident.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - cross-border processing creating a protection gap that an establishment-only rule cannot close - is contested rather than dead, so this is not a mandatrophy case in the strict sense. But the enforcement record shows a partial drift toward the market-access function: transfer mechanisms and adequacy diplomacy, rather than data-subject remedies, carry most of the practical weight, and the costs fall most heavily on controllers that have no vote in the regime. Classifying this as pure extraction would misdescribe the genuine protection delivered; classifying it as pure coordination would misdescribe who bears the cost and who administers the benefit. The tangled classification keeps both facts visible and leaves the drift question to the temporal and omega machinery.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    committer_reading_location,
    'Where exactly is the disagreement between the effects reading and its sibling readings located structurally?',
    'Compare where each reading places the jurisdictional hook: on the location of the person affected (effects), on the establishment of the controller (territorial sovereignty), or on the conditions of market entry (market access).',
    'If the readings differ only in characterization and not in the operative hook, they are observer-axis variants of one constraint rather than distinct constraints; if the hook itself differs, they are genuinely separate constraints with separate epsilon values.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(committer_reading_location, conceptual, 'Location of the kernel disagreement across the three readings.').

omega_variable(
    targeting_monitoring_determinacy,
    'What conduct actually satisfies the Article 3(2) targeting or monitoring test - a website merely accessible in the EU, non-consensual cookies, or any processing of EU residents'' data?',
    'Court of Justice rulings on the effects test and EDPB guidance on targeting, checked against decisions issued against non-EU controllers.',
    'A broad reading pulls nearly all globally operating services into scope and raises effective extraction; a narrow reading confines scope to explicitly EU-directed services and lowers it substantially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(targeting_monitoring_determinacy, empirical, 'Determinacy of the targeting and monitoring test.').

omega_variable(
    protection_versus_apparatus_beneficiary,
    'Does the extraterritorial scope primarily deliver protection to EU data subjects, or administrative authority and revenue to the EU supervisory apparatus?',
    'Compare data-subject remedy rates and complaint outcomes against enforcement budgets, fine revenue destinations, and lead-authority case allocation.',
    'If the apparatus is the primary receiver, the constraint sits nearer pure extraction; if data subjects measurably gain remedies, the coordination component dominates the account.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(protection_versus_apparatus_beneficiary, empirical, 'Whether the benefit lands on data subjects or on the administering institutions.').

omega_variable(
    suppression_structural_or_normative,
    'Is non-EU controller compliance driven by coercion (fines, transfer suspensions, adequacy leverage) or by legitimacy and norm internalization?',
    'Compare compliance investment across jurisdictions with differing enforcement risk, and observe behavior shifts after adequacy shocks and transfer-mechanism invalidations.',
    'If compliance is largely normative, suppression is lower than the measured value and the constraint sits closer to pure coordination; if largely coercive, closer to pure extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_normative, empirical, 'Coercive versus normative mechanism of compliance.').

omega_variable(
    one_stop_shop_enforcement_unevenness,
    'Does the one-stop-shop mechanism concentrate cases with a few lead authorities and produce systematic under-enforcement against non-EU controllers?',
    'Cross-national comparison of complaint throughput, fine sizes, and the record of lead authorities hearing the largest cross-border cases.',
    'If enforcement is systematically uneven, effective suppression is lower than the nominal value while the practical function of the rule shifts toward market access - pulling this reading toward its market-access sibling.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(one_stop_shop_enforcement_unevenness, empirical, 'Enforcement distribution under the one-stop-shop.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gdpr_article_3_scope__effects_jurisdiction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gdpr_tr_t0, gdpr_article_3_scope__effects_jurisdiction_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(gdpr_tr_t0, observed).
narrative_ontology:measurement(gdpr_tr_t6, gdpr_article_3_scope__effects_jurisdiction_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement_basis(gdpr_tr_t6, observed).
narrative_ontology:measurement(gdpr_tr_t12, gdpr_article_3_scope__effects_jurisdiction_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement_basis(gdpr_tr_t12, observed).
narrative_ontology:measurement(gdpr_tr_t18, gdpr_article_3_scope__effects_jurisdiction_reading, theater_ratio, 18, 0.31).
narrative_ontology:measurement_basis(gdpr_tr_t18, observed).
narrative_ontology:measurement(gdpr_tr_t24, gdpr_article_3_scope__effects_jurisdiction_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement_basis(gdpr_tr_t24, projected).
narrative_ontology:measurement(gdpr_tr_t30, gdpr_article_3_scope__effects_jurisdiction_reading, theater_ratio, 30, 0.35).
narrative_ontology:measurement_basis(gdpr_tr_t30, projected).

% Extraction over time
narrative_ontology:measurement(gdpr_be_t0, gdpr_article_3_scope__effects_jurisdiction_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement_basis(gdpr_be_t0, observed).
narrative_ontology:measurement(gdpr_be_t6, gdpr_article_3_scope__effects_jurisdiction_reading, base_extractiveness, 6, 0.47).
narrative_ontology:measurement_basis(gdpr_be_t6, observed).
narrative_ontology:measurement(gdpr_be_t12, gdpr_article_3_scope__effects_jurisdiction_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement_basis(gdpr_be_t12, observed).
narrative_ontology:measurement(gdpr_be_t18, gdpr_article_3_scope__effects_jurisdiction_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement_basis(gdpr_be_t18, observed).
narrative_ontology:measurement(gdpr_be_t24, gdpr_article_3_scope__effects_jurisdiction_reading, base_extractiveness, 24, 0.59).
narrative_ontology:measurement_basis(gdpr_be_t24, projected).
narrative_ontology:measurement(gdpr_be_t30, gdpr_article_3_scope__effects_jurisdiction_reading, base_extractiveness, 30, 0.62).
narrative_ontology:measurement_basis(gdpr_be_t30, projected).

% Suppression requirement over time
narrative_ontology:measurement(gdpr_su_t0, gdpr_article_3_scope__effects_jurisdiction_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement_basis(gdpr_su_t0, observed).
narrative_ontology:measurement(gdpr_su_t6, gdpr_article_3_scope__effects_jurisdiction_reading, suppression_requirement, 6, 0.41).
narrative_ontology:measurement_basis(gdpr_su_t6, observed).
narrative_ontology:measurement(gdpr_su_t12, gdpr_article_3_scope__effects_jurisdiction_reading, suppression_requirement, 12, 0.46).
narrative_ontology:measurement_basis(gdpr_su_t12, observed).
narrative_ontology:measurement(gdpr_su_t18, gdpr_article_3_scope__effects_jurisdiction_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement_basis(gdpr_su_t18, observed).
narrative_ontology:measurement(gdpr_su_t24, gdpr_article_3_scope__effects_jurisdiction_reading, suppression_requirement, 24, 0.53).
narrative_ontology:measurement_basis(gdpr_su_t24, projected).
narrative_ontology:measurement(gdpr_su_t30, gdpr_article_3_scope__effects_jurisdiction_reading, suppression_requirement, 30, 0.55).
narrative_ontology:measurement_basis(gdpr_su_t30, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gdpr_article_3_scope__effects_jurisdiction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(gdpr_article_3_scope__effects_jurisdiction_reading, gdpr_article_3_scope__territorial_sovereignty_reading).
narrative_ontology:affects_constraint(gdpr_article_3_scope__effects_jurisdiction_reading, gdpr_article_3_scope__market_access_reading).

% DUAL FORMULATION NOTE:
% The three readings of the Article 3 scope kernel are separate constraints with separate epsilon values over the same standing arrangement, linked so that contamination analysis can propagate between them. The effects reading supplies the jurisdictional hook that the market-access reading re-describes operationally, and that the territorial-sovereignty reading contests normatively.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
