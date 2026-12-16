% ============================================================================
% CONSTRAINT STORY: nsl_legal_text__jurisdictional_capture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nsl_legal_text__jurisdictional_capture_reading, []).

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
 *   constraint_id: nsl_legal_text__jurisdictional_capture_reading
 *   human_readable: National Security Law as Mainland Legal Transplant into Hong Kong's Common Law Order
 *   domain: constitutional_law/political_sociology/international_relations
 *
 * SUMMARY:
 *   This story reads the Hong Kong National Security Law (enacted 30 June
 *   2020 by the NPC Standing Committee and inserted into Annex III of the
 *   Basic Law) as a vehicle for mainland legal-system transplantation into a
 *   common law jurisdiction. The structural core is jurisdictional: final
 *   interpretation sits with the NPCSC, the Office for Safeguarding National
 *   Security operates outside local court jurisdiction, Article 55 permits
 *   removal of cases to mainland procedure, and the Chief Executive
 *   designates national security judges and certifies foreign counsel. The
 *   local judiciary and legal profession are the primary institutional
 *   targets, since they must apply a law they cannot review, through judges
 *   selected by the executive, with counsel restricted. The mainland security
 *   apparatus and the central legal authority are the structural
 *   beneficiaries. The metrics describe moderately high extractiveness with
 *   genuine security coordination, which is why the story claims tangled rope
 *   rather than pure extraction.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nsl_legal_text__jurisdictional_capture_reading, 0.71).
domain_priors:suppression_score(nsl_legal_text__jurisdictional_capture_reading, 0.78).
domain_priors:theater_ratio(nsl_legal_text__jurisdictional_capture_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nsl_legal_text__jurisdictional_capture_reading, extractiveness, 0.71).
narrative_ontology:constraint_metric(nsl_legal_text__jurisdictional_capture_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(nsl_legal_text__jurisdictional_capture_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nsl_legal_text__jurisdictional_capture_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(nsl_legal_text__jurisdictional_capture_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nsl_legal_text__jurisdictional_capture_reading, tangled_rope).
narrative_ontology:human_readable(nsl_legal_text__jurisdictional_capture_reading, "National Security Law as Mainland Legal Transplant into Hong Kong's Common Law Order").
narrative_ontology:topic_domain(nsl_legal_text__jurisdictional_capture_reading, "constitutional_law/political_sociology/international_relations").

domain_priors:requires_active_enforcement(nsl_legal_text__jurisdictional_capture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nsl_legal_text__jurisdictional_capture_reading, 'a2f63279-8258-468c-a9dd-c514d4dbaaf5').
narrative_ontology:cs_kernel_codification('a2f63279-8258-468c-a9dd-c514d4dbaaf5', fixed_text).
narrative_ontology:cs_authority_grounding('a2f63279-8258-468c-a9dd-c514d4dbaaf5', extraction).
narrative_ontology:cs_interpretation_layer_present('a2f63279-8258-468c-a9dd-c514d4dbaaf5').
narrative_ontology:cs_reading_relation('a2f63279-8258-468c-a9dd-c514d4dbaaf5', nsl_legal_text__sovereignty_restoration_reading, coexists_with).
narrative_ontology:cs_reading_relation('a2f63279-8258-468c-a9dd-c514d4dbaaf5', nsl_legal_text__democratic_enclosure_reading, influences).
narrative_ontology:cs_axiom('a2f63279-8258-468c-a9dd-c514d4dbaaf5', foundational, common_law_judicial_finality_is_constitutive).
narrative_ontology:cs_axiom_status(common_law_judicial_finality_is_constitutive, holdable).
narrative_ontology:cs_axiom_grounding('a2f63279-8258-468c-a9dd-c514d4dbaaf5', common_law_judicial_finality_is_constitutive, conventional).
narrative_ontology:cs_axiom('a2f63279-8258-468c-a9dd-c514d4dbaaf5', secondary, national_security_interpretation_remains_with_local_courts).
narrative_ontology:cs_axiom_status(national_security_interpretation_remains_with_local_courts, overridden).
narrative_ontology:cs_axiom_grounding('a2f63279-8258-468c-a9dd-c514d4dbaaf5', national_security_interpretation_remains_with_local_courts, conventional).
narrative_ontology:cs_reference_frame('a2f63279-8258-468c-a9dd-c514d4dbaaf5', common_law_adjudicative_autonomy).
narrative_ontology:cs_drift_state('a2f63279-8258-468c-a9dd-c514d4dbaaf5', post_article_23_legislation, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('a2f63279-8258-468c-a9dd-c514d4dbaaf5', '').
narrative_ontology:cs_kernel_id(nsl_legal_text__jurisdictional_capture_reading, nsl_legal_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nsl_legal_text__jurisdictional_capture_reading, npc_standing_committee).
narrative_ontology:constraint_beneficiary(nsl_legal_text__jurisdictional_capture_reading, mainland_security_apparatus).
narrative_ontology:constraint_beneficiary(nsl_legal_text__jurisdictional_capture_reading, hong_kong_residents).
narrative_ontology:constraint_victim(nsl_legal_text__jurisdictional_capture_reading, hong_kong_judiciary).
narrative_ontology:constraint_victim(nsl_legal_text__jurisdictional_capture_reading, hong_kong_legal_profession).
narrative_ontology:constraint_victim(nsl_legal_text__jurisdictional_capture_reading, national_security_defendants).
narrative_ontology:constraint_victim(nsl_legal_text__jurisdictional_capture_reading, foreign_non_permanent_judges).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(nsl_legal_text__jurisdictional_capture_reading, hong_kong_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacted the National Security Law and placed it in Annex III of the Basic Law, so it took effect without passing through Hong Kong's legislature. Holds final power to interpret its provisions, and no Hong Kong court can review them. Its interpretations bind every court in the territory, and the arrangement leaves it above the constraints it sets for others.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, npc_standing_committee, agenda_setter,
    institutional, generational, arbitrage, national).

% Operates the Office for Safeguarding National Security and related central security organs in Hong Kong. Its officers act outside the jurisdiction of local courts and direct intelligence and case handling. It can request removal of a case from the Hong Kong courts for trial under mainland procedure, and it gains operational control that no local body can review.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, mainland_security_apparatus, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(nsl_legal_text__jurisdictional_capture_reading, mainland_security_apparatus, agenda_setter).

% Administers the law inside Hong Kong: the Chief Executive appoints designated judges from a list after consulting the Committee for Safeguarding National Security, issues certificates for foreign counsel, and answers to the central government for implementation. It gains room to prosecute but has little room to decline, and its authority depends on the central government's.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, hksar_government, agenda_setter,
    institutional, biographical, constrained, local).

% Hears most national security cases through designated judges and applies the NSL, but its jurisdiction is bounded: it cannot question the law's consistency with the Basic Law or the Bill of Rights, the NPCSC can displace its reading of the text, and a case can be moved to the mainland. Judges who stay must apply a law they cannot fully review; leaving means giving up the bench.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, hong_kong_judiciary, payer,
    institutional, generational, identity_locked, local).

% Barristers, solicitors, and their professional bodies practice under a transplanted security framework. Defence work in national security cases carries professional risk and restriction, since foreign counsel needs an executive certificate, and some lawyers have faced pressure. Practice is tied to the local jurisdiction, so moving means rebuilding a career; many have stayed and some have left.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, hong_kong_legal_profession, payer,
    organized, biographical, constrained, local).

% Face prosecution for the four NSL offences. Bail is denied unless the court is satisfied there is no risk of continuing the offence, juries are not used, judges are designated by the Chief Executive, and some have been held for years before trial. They cannot change the forum or the law, and leaving the territory may mean abandoning family, case, and home.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, national_security_defendants, payer,
    powerless, biographical, trapped, local).

% Serve part-time on the Court of Final Appeal from common law jurisdictions. The new framework asks them to uphold a law their home legal systems treat as displacing judicial review, and they can decline renewal or resign and return to secure positions elsewhere; several have done so. Their exit is easy compared with local judges, and their departure removes common law experience from the top court.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, foreign_non_permanent_judges, payer,
    powerful, biographical, mobile, global).

% Senior overseas barristers who want to represent defendants in national security cases. They need a certificate from the Chief Executive, which has been refused, and their participation has been contested and ended by interpretation. They can work elsewhere, but they cannot be heard in the cases they are qualified for.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, foreign_counsel_in_ns_cases, excluded,
    powerful, biographical, mobile, global).

% Live under a security law that was promised to restore order after 2019. They get visible policing of protests and reduced public disorder, and they also lose protections: speech, assembly, and press freedoms have narrowed, and civic organizations have disbanded. Emigration has risen, and those who stay cannot opt out of the legal order.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, hong_kong_residents, beneficiary,
    organized, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(nsl_legal_text__jurisdictional_capture_reading, hong_kong_residents, payer).

% Reviews Hong Kong's compliance with the ICCPR and has found that the NSL's provisions on speech, association, and fair trial fall short of treaty standards. It can issue findings and questions but cannot alter the law or hear individual cases from Hong Kong.
narrative_ontology:constraint_stakeholder(nsl_legal_text__jurisdictional_capture_reading, united_nations_human_rights_committee, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nsl_legal_text__jurisdictional_capture_reading, npc_standing_committee).
narrative_ontology:fixing_cost_class(nsl_legal_text__jurisdictional_capture_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one legal basis for national security enforcement in Hong Kong, where the local legislature had not enacted Article 23 legislation: it defines four offences, creates enforcement organs, and allocates cases between local courts and central authorities. It also gives the central government a route to act when it judges local handling inadequate, coordinating security policy across a border between two legal orders.
% TRANSFER_FUNCTION: Moves adjudicative authority from Hong Kong courts and the local legal profession toward the NPC Standing Committee, the Office for Safeguarding National Security, and the Chief Executive, who designates national security judges and certifies foreign counsel. It moves risk onto defendants through bail denial and long pre-trial detention, and onto judges and lawyers who must apply a law they cannot fully review.
% ABSENT_VOICES: Defendants in OSNS custody, foreign counsel refused certification, common law judges who have resigned from the Court of Final Appeal, and residents who cannot challenge the law's constitutionality in court. The UN Human Rights Committee comments from outside the jurisdiction without binding effect. These parties would contest the jurisdiction allocation but are excluded by the architecture itself.
% DISAPPEARANCE_RATIONALE: If the NSL and its machinery vanished overnight, pending prosecutions and detentions under it would have no legal basis, the OSNS would lose standing in Hong Kong, designated judges would return to ordinary jurisdiction, and the Chief Executive's certification powers would lapse. Courts, defendants, and lawyers would revert to ordinary criminal procedure. The central government could legislate again, but the present allocation of authority depends on this law.
% FOUNDING_PROBLEM: After the 2019 unrest, the central government concluded that Hong Kong could not safeguard national security: the local legislature would not pass Article 23 legislation, and local courts were seen as unable or unwilling to handle security cases. The NSL was built to supply an enforceable legal basis that would not depend on local political consent or local judicial control.
% FOUNDING_PROBLEM_CORROBORATION: The central and HKSAR governments attest that security risk is live, citing 2019 and later cases. Outside the beneficiary set, the Hong Kong Bar Association, the UN Human Rights Committee, foreign governments, and former CFA judges attest that the security justification now carries a jurisdictional transfer, and legal scholars document the mainland procedural imports. The courts' own holding that they cannot review the NSL corroborates the structural account independently of anyone's intent.
narrative_ontology:disappearance_verdict(nsl_legal_text__jurisdictional_capture_reading, world_rearranges).
narrative_ontology:founding_problem_status(nsl_legal_text__jurisdictional_capture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nsl_legal_text__jurisdictional_capture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nsl_legal_text__jurisdictional_capture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nsl_legal_text__jurisdictional_capture_reading, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nsl_legal_text__jurisdictional_capture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nsl_legal_text__jurisdictional_capture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(nsl_legal_text__jurisdictional_capture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.71 (moderate high): the arrangement transfers final adjudicative authority and disciplines the local profession, but ordinary civil and commercial adjudication still runs on common law lines, so the capture is institutional rather than total. Suppression is 0.78: bail is denied unless the court is satisfied there is no risk of continued offending, juries are not used in NS cases, prosecutions and press closures have been real, and the law cannot be reviewed. Theater is 0.42: common law forms are maintained publicly (reasoned judgments, adversarial hearings, a functioning bar) while the decisive questions are settled outside them by executive designation and NPCSC interpretation. Accessibility collapse is 0.72: a defendant cannot change forum or challenge the law, and a lawyer cannot practice common law advocacy in NS cases without an executive certificate. Resistance is 0.45: the Bar Association, the UN committee, resigning judges, and some court rulings have pushed back, but at real professional cost. The claimed type and these metrics are authored independently: the security coordination is treated as genuine, and the metrics are what they are; the engine computes the seat types.
 *
 * PERSPECTIVAL GAP:
 *   From the NPCSC seat this is completion of a sovereign legal order for a special administrative region; from the OSNS seat it is operational control that local courts cannot second-guess; from the judiciary seat it is a statutory duty that conflicts with its constitutional role under Basic Law articles 19 and 85; from the legal profession it is a narrowing of practice with career risk attached; from the defendant seat it is a system with no exit and no forum change; from the foreign judge seat it is a voluntary role that can be declined. The engine derives these different directions from the beneficiary and victim declarations and the exit options rather than from any single narrative.
 *
 * DIRECTIONALITY LOGIC:
 *   The NPC Standing Committee and the mainland security apparatus are beneficiaries with arbitrage-grade positions: neither is subject to the jurisdiction it administers, and both gain adjudicative or operational authority. Residents sit near symmetric: they receive public order benefits and bear narrowed liberties, so they are declared as both beneficiary and payer. The judiciary, legal profession, defendants, and foreign judges are targets: they bear the costs, and their exit options (identity_locked, constrained, trapped, mobile) modulate how close to the full-target end each sits. Foreign judges and the UN committee sit nearer the mobile or analytical end because of their observational positions. No directionality override is declared: an override keyed to a power atom would blur the institutional seats that the beneficiary and victim declarations already distinguish.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding security problem (2019 unrest and the absence of Article 23 legislation) is contested rather than dead: violence and secessionist activity existed, while the arrangement's ongoing jurisdictional expansion is hard to derive from that problem alone. Because the story claims tangled rope and the R5 status is contested, the mismatch consumer does not read this as a zombie mandate. The classification keeps the story from being read as pure extraction (there is real security coordination and a public order benefit) and from being read as simple coordination (the adjudicative transfer is asymmetric, unreviewable, and enforced). If the security function were shown to be purely performative while the jurisdiction transfer continued, the theater ratio and the R5 mismatch would move the seat classification toward the piton or snare side.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading of the nsl_legal_text kernel; what would the sibling readings change structurally?',
    'Compare the three readings'' authored beneficiary and victim sets, extractiveness values, and claimed types. The disagreement is located in the allocation of adjudicative authority: whether the NSL is read as an exercise of sovereign security power, as a closure of political space, or as a transplant of mainland legal categories.',
    'Under the sovereignty reading the judiciary stays nearer the coordinating side and residents move into the beneficiary set; under the enclosure reading the victim set centers on dissidents and civil society and extractiveness runs higher. This reading keeps the judiciary and legal profession in the victim set and places extractiveness at moderate high.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure for the nsl_legal_text kernel reading.').

omega_variable(
    common_law_form_versus_substance,
    'Is the surviving common law form (published reasoning, adversarial hearings, ordinary civil adjudication) evidence of retained autonomy or a shell around a transplanted security jurisdiction?',
    'Track how often NS cases use designated judges without juries, how often NPCSC interpretation displaces local rulings, and whether non-NS adjudication remains independent. Compare with the rate at which local NS rulings are reversed.',
    'If the form is a shell, extractiveness is understated and accessibility collapse nearer full; if autonomy is genuine within the form, the current values stand.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(common_law_form_versus_substance, empirical, 'Whether common law form marks autonomy or its simulation.').

omega_variable(
    judicial_compliance_source,
    'Is the judiciary''s application of the NSL compelled by the architecture or sustained by internalized institutional identity?',
    'Observe resignations, recusals, and limit-testing judgments, and the post-exit trajectories of judges who leave, then compare with the legal profession.',
    'If identity locked, effective extraction from the judiciary is higher than the structural measure suggests and persists after formal exit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(judicial_compliance_source, empirical, 'Structural versus internalized constraint on the judiciary.').

omega_variable(
    gain_receipt_ambiguity,
    'Do the jurisdictional gains accrue to the central legal authority (NPCSC) or to the security apparatus (OSNS)?',
    'Trace who exercises the final decision in each pathway: Article 55 removals, OSNS operational control, and NPCSC interpretations of the NSL.',
    'If the apparatus captures, gain_flow names mainland_security_apparatus; if the legal authority captures, gain_flow names npc_standing_committee. The beneficiary set is unchanged either way.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_receipt_ambiguity, empirical, 'Which seat receives the transferred jurisdiction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nsl_legal_text__jurisdictional_capture_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nsl__tr_t0, nsl_legal_text__jurisdictional_capture_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(nsl__tr_t0, observed).
narrative_ontology:measurement(nsl__tr_t12, nsl_legal_text__jurisdictional_capture_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement_basis(nsl__tr_t12, observed).
narrative_ontology:measurement(nsl__tr_t24, nsl_legal_text__jurisdictional_capture_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement_basis(nsl__tr_t24, observed).
narrative_ontology:measurement(nsl__tr_t36, nsl_legal_text__jurisdictional_capture_reading, theater_ratio, 36, 0.36).
narrative_ontology:measurement_basis(nsl__tr_t36, observed).
narrative_ontology:measurement(nsl__tr_t48, nsl_legal_text__jurisdictional_capture_reading, theater_ratio, 48, 0.4).
narrative_ontology:measurement_basis(nsl__tr_t48, observed).
narrative_ontology:measurement(nsl__tr_t60, nsl_legal_text__jurisdictional_capture_reading, theater_ratio, 60, 0.42).
narrative_ontology:measurement_basis(nsl__tr_t60, observed).

% Extraction over time
narrative_ontology:measurement(nsl__be_t0, nsl_legal_text__jurisdictional_capture_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement_basis(nsl__be_t0, observed).
narrative_ontology:measurement(nsl__be_t12, nsl_legal_text__jurisdictional_capture_reading, base_extractiveness, 12, 0.64).
narrative_ontology:measurement_basis(nsl__be_t12, observed).
narrative_ontology:measurement(nsl__be_t24, nsl_legal_text__jurisdictional_capture_reading, base_extractiveness, 24, 0.67).
narrative_ontology:measurement_basis(nsl__be_t24, observed).
narrative_ontology:measurement(nsl__be_t36, nsl_legal_text__jurisdictional_capture_reading, base_extractiveness, 36, 0.69).
narrative_ontology:measurement_basis(nsl__be_t36, observed).
narrative_ontology:measurement(nsl__be_t48, nsl_legal_text__jurisdictional_capture_reading, base_extractiveness, 48, 0.7).
narrative_ontology:measurement_basis(nsl__be_t48, observed).
narrative_ontology:measurement(nsl__be_t60, nsl_legal_text__jurisdictional_capture_reading, base_extractiveness, 60, 0.71).
narrative_ontology:measurement_basis(nsl__be_t60, observed).

% Suppression requirement over time
narrative_ontology:measurement(nsl__su_t0, nsl_legal_text__jurisdictional_capture_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement_basis(nsl__su_t0, observed).
narrative_ontology:measurement(nsl__su_t12, nsl_legal_text__jurisdictional_capture_reading, suppression_requirement, 12, 0.65).
narrative_ontology:measurement_basis(nsl__su_t12, observed).
narrative_ontology:measurement(nsl__su_t24, nsl_legal_text__jurisdictional_capture_reading, suppression_requirement, 24, 0.72).
narrative_ontology:measurement_basis(nsl__su_t24, observed).
narrative_ontology:measurement(nsl__su_t36, nsl_legal_text__jurisdictional_capture_reading, suppression_requirement, 36, 0.75).
narrative_ontology:measurement_basis(nsl__su_t36, observed).
narrative_ontology:measurement(nsl__su_t48, nsl_legal_text__jurisdictional_capture_reading, suppression_requirement, 48, 0.77).
narrative_ontology:measurement_basis(nsl__su_t48, observed).
narrative_ontology:measurement(nsl__su_t60, nsl_legal_text__jurisdictional_capture_reading, suppression_requirement, 60, 0.78).
narrative_ontology:measurement_basis(nsl__su_t60, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nsl_legal_text__jurisdictional_capture_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(nsl_legal_text__jurisdictional_capture_reading, nsl_legal_text__sovereignty_restoration_reading).
narrative_ontology:affects_constraint(nsl_legal_text__jurisdictional_capture_reading, nsl_legal_text__democratic_enclosure_reading).

% DUAL FORMULATION NOTE:
% The nsl_legal_text kernel is decomposed into three readings of one text. This reading (jurisdictional capture) is linked to the sovereignty restoration and democratic enclosure readings as a constraint family: each instantiates a different constraint with its own extractiveness and beneficiary/victim structure, and they are compared as separate stories rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
