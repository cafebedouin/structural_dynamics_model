% ============================================================================
% CONSTRAINT STORY: gdpr_article_3_scope__territorial_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gdpr_article_3_scope__territorial_sovereignty_reading, []).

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
 *   constraint_id: gdpr_article_3_scope__territorial_sovereignty_reading
 *   human_readable: GDPR Article 3 Territorial Scope (Territorial Sovereignty Reading)
 *   domain: legal/technological/international
 *
 * SUMMARY:
 *   Article 3 of the GDPR fixes the territorial scope of EU data-protection
 *   law: establishment-based jurisdiction under 3(1), and jurisdiction over
 *   controllers or processors not established in the Union where they offer
 *   goods or services to, or monitor, people in the Union under 3(2). This
 *   story is ONE reading of the Article 3 kernel - the
 *   territorial-sovereignty reading, which holds that jurisdiction is bounded
 *   by territorial sovereignty and that applying 3(2) to conduct abroad
 *   exceeds legitimate regulatory authority. It is one reading only: the
 *   sibling readings (effects jurisdiction, market access) are separate
 *   constraints with separate epsilon values, and the contest is not
 *   described inside this constraint's standard fields. The reading
 *   re-describes the SAME standing arrangement, so epsilon's referent is the
 *   extraterritorial application of the GDPR as it currently operates,
 *   assessed as this reading sees it - not the territorially bounded regime
 *   the reading would prefer. A note on the decomposition manifest's expected
 *   structural delta, which names non-EU state regulatory independence as the
 *   beneficiary: that is true of the reading's ENDORSED ALTERNATIVE, not of
 *   the standing arrangement. Under the epsilon-referent rule this story
 *   authors the standing arrangement, where EU data subjects and EU
 *   supervisory authorities benefit and non-EU firms and governments bear the
 *   costs. The alternative's beneficiary structure is recorded in the omega
 *   beneficiary_structure_under_endorsed_alternative rather than folded into
 *   base_properties.
 *
 * KEY AGENTS:
 *   - eu_supervisory_authorities: Primary agenda-setter (institutional/constrained) - interprets and enforces Article 3, collects authority from its reach
 *   - eu_data_subjects: Primary beneficiary (moderate/constrained) - rights holders inside the jurisdictional trigger
 *   - non_eu_multinational_platforms: Primary target (powerful/constrained) - bears the compliance cost, cannot exit the market
 *   - non_eu_governments: Secondary actor (institutional/constrained) - loses regulatory authority over domiciled firms, counter-regulates
 *   - non_eu_individuals_outside_scope: Excluded voice (powerless/trapped) - no rights under the trigger, no channel
 *   - court_of_justice_of_the_eu: Analytical observer (institutional/analytical) - adjudicates scope, neither collects nor pays
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gdpr_article_3_scope__territorial_sovereignty_reading, 0.55).
domain_priors:suppression_score(gdpr_article_3_scope__territorial_sovereignty_reading, 0.48).
domain_priors:theater_ratio(gdpr_article_3_scope__territorial_sovereignty_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gdpr_article_3_scope__territorial_sovereignty_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(gdpr_article_3_scope__territorial_sovereignty_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(gdpr_article_3_scope__territorial_sovereignty_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gdpr_article_3_scope__territorial_sovereignty_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(gdpr_article_3_scope__territorial_sovereignty_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gdpr_article_3_scope__territorial_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(gdpr_article_3_scope__territorial_sovereignty_reading, "GDPR Article 3 Territorial Scope (Territorial Sovereignty Reading)").
narrative_ontology:topic_domain(gdpr_article_3_scope__territorial_sovereignty_reading, "legal/technological/international").

domain_priors:requires_active_enforcement(gdpr_article_3_scope__territorial_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gdpr_article_3_scope__territorial_sovereignty_reading, '82d09994-152f-4c6a-a9c3-3b79235e04ed').
narrative_ontology:cs_kernel_codification('82d09994-152f-4c6a-a9c3-3b79235e04ed', fixed_text).
narrative_ontology:cs_authority_grounding('82d09994-152f-4c6a-a9c3-3b79235e04ed', lineage).
narrative_ontology:cs_interpretation_layer_present('82d09994-152f-4c6a-a9c3-3b79235e04ed').
narrative_ontology:cs_reading_relation('82d09994-152f-4c6a-a9c3-3b79235e04ed', gdpr_article_3_scope__effects_jurisdiction_reading, coexists_with).
narrative_ontology:cs_reading_relation('82d09994-152f-4c6a-a9c3-3b79235e04ed', gdpr_article_3_scope__market_access_reading, influences).
narrative_ontology:cs_axiom('82d09994-152f-4c6a-a9c3-3b79235e04ed', foundational, jurisdiction_requires_territorial_nexus).
narrative_ontology:cs_axiom_status(jurisdiction_requires_territorial_nexus, holdable).
narrative_ontology:cs_axiom_grounding('82d09994-152f-4c6a-a9c3-3b79235e04ed', jurisdiction_requires_territorial_nexus, conventional).
narrative_ontology:cs_axiom('82d09994-152f-4c6a-a9c3-3b79235e04ed', foundational, extraterritorial_application_exceeds_legitimate_authority).
narrative_ontology:cs_axiom_status(extraterritorial_application_exceeds_legitimate_authority, holdable).
narrative_ontology:cs_axiom_grounding('82d09994-152f-4c6a-a9c3-3b79235e04ed', extraterritorial_application_exceeds_legitimate_authority, deontological).
narrative_ontology:cs_reference_frame('82d09994-152f-4c6a-a9c3-3b79235e04ed', territorial_competence_primacy).
narrative_ontology:cs_drift_state('82d09994-152f-4c6a-a9c3-3b79235e04ed', post_gdpr_enforcement_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('82d09994-152f-4c6a-a9c3-3b79235e04ed', '').
narrative_ontology:cs_kernel_id(gdpr_article_3_scope__territorial_sovereignty_reading, gdpr_article_3_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__territorial_sovereignty_reading, eu_data_subjects).
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__territorial_sovereignty_reading, eu_supervisory_authorities).
narrative_ontology:constraint_victim(gdpr_article_3_scope__territorial_sovereignty_reading, non_eu_multinational_platforms).
narrative_ontology:constraint_victim(gdpr_article_3_scope__territorial_sovereignty_reading, non_eu_governments).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% National data-protection authorities plus the EDPB interpret Article 3, issue guidance on targeting and monitoring, and enforce against controllers with no EU establishment. Complaints from residents are what establish jurisdiction in practice; administrative fines and market-access pressure are what make it stick. Their authority over foreign controllers is a direct function of how far they read Article 3 to reach, and they cannot step outside the regime they administer.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__territorial_sovereignty_reading, eu_supervisory_authorities, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(gdpr_article_3_scope__territorial_sovereignty_reading, eu_supervisory_authorities, beneficiary).

% People in the Union whose data is processed by controllers anywhere in the world. They hold enforceable rights (access, erasure, objection, complaint) whose availability depends on Article 3's reach: the same platform that must answer them when it targets them owes them nothing when it does not. They also carry the friction of the compliance apparatus (consent notices, verification loops) and the residual risk of slow enforcement. Individually they can change little about the scope rule; collectively their complaints are what triggers enforcement.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__territorial_sovereignty_reading, eu_data_subjects, beneficiary,
    moderate, biographical, constrained, regional).

% Controllers and processors established outside the Union that offer services to, or monitor, people in the Union. They must appoint a representative, keep records, answer data-subject requests, justify transfers under adequacy or standard clauses, and absorb fines scaled to global turnover. They cannot abandon the EU market, so their realistic moves are restructuring, contractual paper, local storage, or litigation over scope. They bear the largest single share of the compliance cost and are the most active litigants against the scope rule.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__territorial_sovereignty_reading, non_eu_multinational_platforms, payer,
    powerful, biographical, constrained, global).

% Governments whose firms are regulated by a legislature they do not vote in, and whose own access to data held by those firms is obstructed by EU transfer rules. They assert competing claims (the US CLOUD Act, blocking statutes, security-clearance requirements), negotiate adequacy and executive agreements, and charter data-localization or data-sovereignty policies in response. They lose effective regulatory authority over companies domiciled in their own territory, and their exits are counter-regulation or negotiation rather than withdrawal.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__territorial_sovereignty_reading, non_eu_governments, payer,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(gdpr_article_3_scope__territorial_sovereignty_reading, non_eu_governments, agenda_setter).

% People outside the Union whose data is processed by controllers that do not target the Union. They receive no rights under the regime even when the processing is identical to what EU residents are protected against, because the jurisdictional trigger is residence and targeting rather than the processing itself. They have no voice in EU rulemaking, no remedy, and no exit from the global platforms whose EU-facing conduct also shapes their services. They would argue that protection should follow personhood rather than territory.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__territorial_sovereignty_reading, non_eu_individuals_outside_scope, excluded,
    powerless, biographical, trapped, global).

% Adjudicates what Article 3 means: establishment, targeting, monitoring, and the relationship of the scope rule to public international law. It has both widened reach (Google Spain, Weltimmo) and noted territorial limits. It neither collects the fines nor pays them; its judgments set the terms on which every other seat operates, and it has no operational stake to exit.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__territorial_sovereignty_reading, court_of_justice_of_the_eu, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gdpr_article_3_scope__territorial_sovereignty_reading, eu_supervisory_authorities).
narrative_ontology:fixing_cost_class(gdpr_article_3_scope__territorial_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one portable data-protection baseline so personal data can move across borders with safeguards: a single set of duties replaces twenty-seven-plus national regimes, gives individuals a complaint route, and supplies the legal machinery for transfers through adequacy, standard contractual clauses, and binding corporate rules.
% TRANSFER_FUNCTION: Moves compliance obligations, legal risk, and enforcement authority from non-EU controllers and processors (and their home states) toward EU supervisory institutions and EU data subjects; it also transfers negotiating leverage over third-country legal systems and surveillance practices.
% ABSENT_VOICES: Non-EU individuals outside the scope, who get no rights while their EU counterparts get them for identical processing, and non-EU legislatures whose firms are regulated without representation. Both would argue that rights or legislative consent should not turn on residence. Localization regimes are the loud version of this absence; individuals outside the scope have no channel at all.
% DISAPPEARANCE_RATIONALE: If Article 3(2) and its enforcement vanished overnight, the adequacy architecture, the transfer-tool industry, the representative-and-records apparatus, and the EU's leverage in surveillance negotiations would all reorganize within months: non-EU platforms would route EU-facing processing through EU establishments or drop EU-facing services, supervisory authorities would lose their jurisdictional hook over foreign controllers, and EU residents' practical remedies against foreign processors would collapse to whatever member-state establishments remained.
% FOUNDING_PROBLEM: Cross-border data flows in the 1990s made national data-protection laws unenforceable: a controller could relocate processing to escape any given regime, and individuals had no effective remedy against foreign processors handling their data.
% FOUNDING_PROBLEM_CORROBORATION: The European Commission and the EDPB attest that the problem is live and global. The Council of Europe Convention 108 and the OECD privacy guidelines corroborate that cross-border coordination was the original problem, but they point toward treaty-based mutual recognition rather than unilateral scope extension. Non-EU governments contest that Article 3(2) is the needed remedy, and independent academic analysis (the Brussels Effect literature on one side, territoriality critiques of EU privacy scope on the other) corroborates the problem's existence while disputing the remedy.
narrative_ontology:disappearance_verdict(gdpr_article_3_scope__territorial_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(gdpr_article_3_scope__territorial_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gdpr_article_3_scope__territorial_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gdpr_article_3_scope__territorial_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gdpr_article_3_scope__territorial_sovereignty_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gdpr_article_3_scope__territorial_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gdpr_article_3_scope__territorial_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gdpr_article_3_scope__territorial_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.55: a substantial, durable compliance burden plus fines scaled to global turnover, but well below the pure-extraction range because a genuine protection baseline is actually delivered to residents. Suppression 0.48: enforcement is real (market access, administrative fines, transfer suspensions) yet bounded by the same sovereignty resistance this story records - it is not coercive in the way a surveillance regime is. Theater 0.30: consent notices, cookie banners, and representative appointments are largely performative, while the rights and transfer machinery are functional. Accessibility collapse 0.40: exits genuinely exist (adequate jurisdictions, localization, restructuring, litigation), which is what keeps this a contested regulatory arrangement rather than a trap. Resistance 0.60: blocking statutes, localization mandates, surveillance litigation, and competing extraterritorial claims. Claimed type tangled_rope: a real coordination function (one portability standard, one complaint mechanism, mutual recognition) carried by an asymmetric transfer of compliance cost onto non-EU actors and an assertion of jurisdiction over conduct abroad. The measurement series are authored on ONE shared grid of time points, where t is years since Directive 95/46 (t=0 is 1995, t=23 is 2018, t=30 is 2025); the three series rise together as the enforcement apparatus matured, and no metric is sampled on a grid its neighbors do not share.
 *
 * PERSPECTIVAL GAP:
 *   From the supervisory authorities' seat the same machinery is a protection regime: they see themselves vindicating rights owed to residents and coordinating with foreign regulators through adequacy and multilateral channels. From non-EU governments' seat the identical machinery is a unilateral extension of legislative jurisdiction over conduct in another state, with the enforcement apparatus doubling as a foreign-policy instrument. From the platforms' seat it is a global compliance tax denominated in turnover and payable to a regulator that is also the beneficiary of the standard it writes. From the excluded non-EU individual's seat it is a protection regime that stops exactly at the border of the protected class. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   EU supervisory authorities and EU data subjects are declared beneficiaries: enforcement capacity and enforceable rights are the proceeds of the scope rule. Non-EU platforms and non-EU governments are declared victims and carry the payer role: they bear the compliance cost and lose regulatory authority over domiciled firms. Exit options modulate the derived d. Platforms are constrained rather than trapped - restructuring and local storage remain open - which damps d slightly below the full-target end. Non-EU governments are constrained and hold counter-regulatory levers, likewise damping d, but their generational horizon makes the loss structural rather than biographical. Non-EU individuals outside the scope are trapped with no rights and no remedy, so they sit nearest the full-target end with no compensating benefit at all. The CJEU sits near the symmetric midpoint (observer, analytical exit): it neither collects nor pays, though its interpretive choices redistribute everything. No explicit overrides are authored because the beneficiary/victim declarations plus exit options already express each seat's relationship to this constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether Article 3(2) is a coordination standard that happens to have foreign payers, or a jurisdictional assertion dressed as coordination. The structural data are authored so the engine can decide rather than have me assert it: the coordination function is real and would survive territorial narrowing (adequacy, standard clauses, mutual legal assistance, Convention 108+), which argues against pure extraction; but the reach of 3(2) is calibrated to the size of the EU market rather than to reciprocity or treaty basis, which argues against pure coordination. The claim/metric gap is deliberate: I claim tangled_rope while the suppression and resistance values are compatible with a snare reading from the non-EU seat. That divergence is the measurement the corpus exists to take, and I have not tuned it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    scope_rule_vs_jurisdictional_assertion,
    'Is Article 3(2) a scope-of-application rule internal to EU law, or an assertion of prescriptive jurisdiction governed by public international law?',
    'Read the CJEU''s scope reasoning alongside EDPB guidance and comparative practice (US, Brazil''s LGPD Article 3, Japan''s APPI), and check whether the EU treats foreign-state objections as comity questions or as jurisdictional limits.',
    'If 3(2) is merely an internal scope rule, the territoriality critique shifts from jurisdiction to comity and enforcement effectiveness; if it is prescriptive jurisdiction, it is measured against territoriality and effects doctrines directly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scope_rule_vs_jurisdictional_assertion, conceptual, 'Where the kernel disagreement is actually located: scope rule versus jurisdictional assertion.').

omega_variable(
    objective_territoriality_reconciliation,
    'Is effects-based jurisdiction itself an exercise of territoriality (objective territoriality), making the effects reading and this reading two descriptions of one doctrine rather than rivals?',
    'International-law analysis of objective territoriality plus a close comparison of Article 3(2)''s targeting/monitoring test against a genuine effects test.',
    'If yes, this reading''s declared relation to the effects reading softens from coexistence toward overlap; if no, the readings remain incompatible frameworks for the same conduct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(objective_territoriality_reconciliation, conceptual, 'Whether effects jurisdiction is a form of territoriality, and so whether the sibling readings are rivals or descriptions.').

omega_variable(
    localization_restores_autonomy,
    'Does data localization actually restore regulatory independence, or does it fragment services while leaving foreign providers dominant?',
    'Comparative evidence from localization regimes (payment-data mandates, mirroring requirements, transfer-approval screening) measuring whether domestic regulatory capacity rises or only the cost of service delivery.',
    'If localization fails to restore autonomy, this reading''s practical remedy is weaker than its normative argument and the measured resistance is cost without benefit; if it succeeds, the resistance is a genuine exit and accessibility_collapse is lower than authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(localization_restores_autonomy, empirical, 'Whether localization is a real exit or a costly gesture.').

omega_variable(
    beneficiary_structure_under_endorsed_alternative,
    'Under the reading''s endorsed alternative (territorially bounded jurisdiction), non-EU state regulatory independence becomes the beneficiary - but does that independence serve anyone beyond state administrators?',
    'Trace who actually gains from bounded jurisdiction: foreign governments'' autonomy, foreign firms'' compliance savings, or foreign individuals'' protection, which most plausibly falls.',
    'If the alternative mainly benefits governments and firms at the expense of non-EU individuals, the reading''s normative appeal is partly redistributive rather than liberatory, and its beneficiary declaration should be read accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_structure_under_endorsed_alternative, preference, 'Who benefits under the reading''s endorsed alternative, recording the manifest''s beneficiary delta without folding it into the standing arrangement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gdpr_article_3_scope__territorial_sovereignty_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gdpr_tr_t0, gdpr_article_3_scope__territorial_sovereignty_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(gdpr_tr_t8, gdpr_article_3_scope__territorial_sovereignty_reading, theater_ratio, 8, 0.14).
narrative_ontology:measurement(gdpr_tr_t15, gdpr_article_3_scope__territorial_sovereignty_reading, theater_ratio, 15, 0.18).
narrative_ontology:measurement(gdpr_tr_t20, gdpr_article_3_scope__territorial_sovereignty_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(gdpr_tr_t23, gdpr_article_3_scope__territorial_sovereignty_reading, theater_ratio, 23, 0.27).
narrative_ontology:measurement(gdpr_tr_t30, gdpr_article_3_scope__territorial_sovereignty_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(gdpr_be_t0, gdpr_article_3_scope__territorial_sovereignty_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(gdpr_be_t8, gdpr_article_3_scope__territorial_sovereignty_reading, base_extractiveness, 8, 0.28).
narrative_ontology:measurement(gdpr_be_t15, gdpr_article_3_scope__territorial_sovereignty_reading, base_extractiveness, 15, 0.34).
narrative_ontology:measurement(gdpr_be_t20, gdpr_article_3_scope__territorial_sovereignty_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(gdpr_be_t23, gdpr_article_3_scope__territorial_sovereignty_reading, base_extractiveness, 23, 0.5).
narrative_ontology:measurement(gdpr_be_t30, gdpr_article_3_scope__territorial_sovereignty_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(gdpr_su_t0, gdpr_article_3_scope__territorial_sovereignty_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(gdpr_su_t8, gdpr_article_3_scope__territorial_sovereignty_reading, suppression_requirement, 8, 0.22).
narrative_ontology:measurement(gdpr_su_t15, gdpr_article_3_scope__territorial_sovereignty_reading, suppression_requirement, 15, 0.28).
narrative_ontology:measurement(gdpr_su_t20, gdpr_article_3_scope__territorial_sovereignty_reading, suppression_requirement, 20, 0.36).
narrative_ontology:measurement(gdpr_su_t23, gdpr_article_3_scope__territorial_sovereignty_reading, suppression_requirement, 23, 0.43).
narrative_ontology:measurement(gdpr_su_t30, gdpr_article_3_scope__territorial_sovereignty_reading, suppression_requirement, 30, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gdpr_article_3_scope__territorial_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(gdpr_article_3_scope__territorial_sovereignty_reading, gdpr_article_3_scope__effects_jurisdiction_reading).
narrative_ontology:affects_constraint(gdpr_article_3_scope__territorial_sovereignty_reading, gdpr_article_3_scope__market_access_reading).

% DUAL FORMULATION NOTE:
% One constraint family, three readings of the same kernel (GDPR Article 3). This member is the territorial-sovereignty reading: epsilon is assessed on the standing extraterritorial arrangement as this reading sees it (substantial compliance transfer, real protection delivered). The effects-jurisdiction reading re-describes the same arrangement as a legitimate targeting test and will author a lower epsilon; the market-access reading re-describes it as a condition of market entry and will author a different beneficiary structure. The readings are linked because arguments from one are routinely cited as evidence for another: this reading's resistance evidence (localization, blocking statutes) feeds the market-access framing, and the effects reading's case law is cited against this reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
