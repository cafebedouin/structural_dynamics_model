% ============================================================================
% CONSTRAINT STORY: vedic_corpus_social_prescription__colonial_orientalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vedic_corpus_social_prescription__colonial_orientalist_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: vedic_corpus_social_prescription__colonial_orientalist_reading
 *   human_readable: Codified Hindu Law as Colonial Governance (Orientalist Reading)
 *   domain: religious/legal/colonial
 *
 * SUMMARY:
 *   The colonial orientalist reading of the Vedic and Dharmashastra corpus:
 *   the texts are taken to constitute a unified, timeless Hindu law that
 *   administration can codify and apply. From 1772 the East India Company
 *   reorganized Indian justice around that premise: pandits digested the
 *   texts, Manu and the digests were translated, and the resulting rules were
 *   enforced in royal courts as positive law. The arrangement is claimed as a
 *   scaffold (a transitional administration of native law, declared to be
 *   replaced by uniform codification) and the authored metrics describe
 *   moderate extraction with substantial suppression. The claim and the
 *   metrics are authored independently: the reading's own framing is
 *   coordination for the governed, while the structural record shows a code
 *   that made subjects legible and fixed caste categories in law.
 *
 * KEY AGENTS:
 *   - colonial_administration: agenda setter (institutional/arbitrage) â sets, digests, and enforces the code; collects revenue and jurisdiction
 *   - brahmin_pandit_interpreters: beneficiary (organized/constrained) â supplies authoritative readings under licence
 *   - colonized_legal_subjects: payer (powerless/trapped) â bears court costs, revenue assessments, and fixed categories
 *   - low_status_caste_members: payer (powerless/trapped) â adjudicated under fixed caste classifications
 *   - women_legal_subjects: payer (powerless/identity_locked) â relational legal identity inside personal law
 *   - local_custom_authorities: excluded (moderate/trapped) â customary jurisdiction displaced and knowledge left out of the digest
 *   - legal_historians: analytical observer (analytical/analytical) â assesses whether the code translated or manufactured the order
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vedic_corpus_social_prescription__colonial_orientalist_reading, 0.55).
domain_priors:suppression_score(vedic_corpus_social_prescription__colonial_orientalist_reading, 0.66).
domain_priors:theater_ratio(vedic_corpus_social_prescription__colonial_orientalist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__colonial_orientalist_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__colonial_orientalist_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__colonial_orientalist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__colonial_orientalist_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__colonial_orientalist_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vedic_corpus_social_prescription__colonial_orientalist_reading, scaffold).
narrative_ontology:human_readable(vedic_corpus_social_prescription__colonial_orientalist_reading, "Codified Hindu Law as Colonial Governance (Orientalist Reading)").
narrative_ontology:topic_domain(vedic_corpus_social_prescription__colonial_orientalist_reading, "religious/legal/colonial").

domain_priors:requires_active_enforcement(vedic_corpus_social_prescription__colonial_orientalist_reading).
narrative_ontology:has_sunset_clause(vedic_corpus_social_prescription__colonial_orientalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vedic_corpus_social_prescription__colonial_orientalist_reading, '689fe69e-e794-461b-8236-4dade32d0960').
narrative_ontology:cs_kernel_codification('689fe69e-e794-461b-8236-4dade32d0960', fixed_text).
narrative_ontology:cs_authority_grounding('689fe69e-e794-461b-8236-4dade32d0960', extraction).
narrative_ontology:cs_interpretation_layer_present('689fe69e-e794-461b-8236-4dade32d0960').
narrative_ontology:cs_reading_relation('689fe69e-e794-461b-8236-4dade32d0960', vedic_corpus_social_prescription__orthodox_varna_reading, influences).
narrative_ontology:cs_reading_relation('689fe69e-e794-461b-8236-4dade32d0960', vedic_corpus_social_prescription__reformist_spiritual_reading, coexists_with).
narrative_ontology:cs_axiom('689fe69e-e794-461b-8236-4dade32d0960', foundational, dharmashastra_is_unified_prescriptive_legal_code).
narrative_ontology:cs_axiom_status(dharmashastra_is_unified_prescriptive_legal_code, holdable).
narrative_ontology:cs_axiom_grounding('689fe69e-e794-461b-8236-4dade32d0960', dharmashastra_is_unified_prescriptive_legal_code, conventional).
narrative_ontology:cs_axiom('689fe69e-e794-461b-8236-4dade32d0960', secondary, administrative_codification_legitimately_governs_hindu_subjects).
narrative_ontology:cs_axiom_status(administrative_codification_legitimately_governs_hindu_subjects, holdable).
narrative_ontology:cs_axiom_grounding('689fe69e-e794-461b-8236-4dade32d0960', administrative_codification_legitimately_governs_hindu_subjects, instrumental).
narrative_ontology:cs_created_at('689fe69e-e794-461b-8236-4dade32d0960', '').
narrative_ontology:cs_kernel_id(vedic_corpus_social_prescription__colonial_orientalist_reading, vedic_corpus_social_prescription).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vedic_corpus_social_prescription__colonial_orientalist_reading, colonial_administration).
narrative_ontology:constraint_beneficiary(vedic_corpus_social_prescription__colonial_orientalist_reading, brahmin_pandit_interpreters).
narrative_ontology:constraint_victim(vedic_corpus_social_prescription__colonial_orientalist_reading, colonized_legal_subjects).
narrative_ontology:constraint_victim(vedic_corpus_social_prescription__colonial_orientalist_reading, low_status_caste_members).
narrative_ontology:constraint_victim(vedic_corpus_social_prescription__colonial_orientalist_reading, women_legal_subjects).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authorizes, digests, and enforces the code: commissions translations, employs the pandits, staffs the courts, and adjusts the rules when they become administratively inconvenient. Its authority rests on presenting the digested corpus as the timeless law of the governed rather than a construction of the governing. It can change the arrangement at will, and its revenue and jurisdiction grow with the code's reach.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__colonial_orientalist_reading, colonial_administration, agenda_setter,
    institutional, generational, arbitrage, continental).

% Supply the authoritative reading of the corpus, shape which texts become canonical, and sit with the courts as consultants. They gain income, status, and legal influence from the codification, but only as subordinates whose authority is licensed by the administration; leaving the court system would mean abandoning the role that gives them standing.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__colonial_orientalist_reading, brahmin_pandit_interpreters, beneficiary,
    organized, biographical, constrained, regional).

% Must bring disputes to courts that apply a digested law they did not author, in a language and procedure they do not control. The local custom that once governed their transactions loses jurisdiction, and they bear court costs, revenue assessments, and status classifications. Exit would mean leaving the administered territory or the legal order entirely.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__colonial_orientalist_reading, colonized_legal_subjects, payer,
    powerless, biographical, trapped, national).

% Are classified and adjudicated under codified caste categories that fix their status in law and in the census. The code turns a negotiable social order into administrable classifications they cannot appeal outside; conversion or migration exists as a costly exit that abandons community and standing.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__colonial_orientalist_reading, low_status_caste_members, payer,
    powerless, biographical, trapped, national).

% Are governed in family matters by text-derived personal law: marriage, inheritance, adoption, and widowhood are adjudicated by male interpreters. Their legal identity is relational (daughter, wife, widow), so exit means leaving the family form through which they hold any standing at all. Reformers advocate on their behalf; they are absent from the codification.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__colonial_orientalist_reading, women_legal_subjects, payer,
    powerless, biographical, identity_locked, national).

% Administer disputes by local custom and know the actual practice of their communities. Their jurisdiction is displaced by the royal courts, and their knowledge is excluded from the digest because it does not appear in the texts. They would object that the codified law is not the law anyone lives by; they hold no seat in the codification.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__colonial_orientalist_reading, local_custom_authorities, excluded,
    moderate, biographical, trapped, local).

% Reconstruct the codification from court records, orientalist scholarship, and postcolonial critique. They neither collect from nor pay into the arrangement; they assess whether it translated or manufactured the legal order it administered.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__colonial_orientalist_reading, legal_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vedic_corpus_social_prescription__colonial_orientalist_reading, colonial_administration).
narrative_ontology:fixing_cost_class(vedic_corpus_social_prescription__colonial_orientalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single administrable legal order for a plural society: authoritative texts, trained interpreters, and predictable procedure that can settle disputes, register property, and adjudicate status across a vast territory governed by a small foreign staff.
% TRANSFER_FUNCTION: Moves interpretive authority and jurisdiction from local assemblies and customary practitioners to the colonial courts and their pandit consultants; moves revenue and status through codified categories the administration can assess, register, and adjudicate.
% ABSENT_VOICES: Local custom authorities, village assemblies, and the subjects whose practice differed from the digested texts were not part of the codification conversation, and women are absent from the legal record entirely. They would argue that the unified law does not describe their actual arrangements and that fixed caste categories hardened what had been negotiable.
% DISAPPEARANCE_RATIONALE: If the codified order vanished overnight, the courts, revenue assessments, status records, and the pandit class built around them would reorganize, and local customary ordering would reassert itself in family and property matters.
% FOUNDING_PROBLEM: The East India Company had to administer justice and collect revenue across a plural society without a unified legal code, relying on interpreters whose authority it could not fully control.
% FOUNDING_PROBLEM_CORROBORATION: The colonial administration and its orientalist scholars attest the problem as live (a society requiring a code). Postcolonial legal historians and Dalit and feminist critics, speaking from outside the benefiting set, attest a different problem: administrative legibility, not faithful administration, and a code that entrenched categories it claimed merely to record. No party inside the beneficiary set attests that its own authority was what the arrangement secured.
narrative_ontology:disappearance_verdict(vedic_corpus_social_prescription__colonial_orientalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(vedic_corpus_social_prescription__colonial_orientalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vedic_corpus_social_prescription__colonial_orientalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vedic_corpus_social_prescription__colonial_orientalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vedic_corpus_social_prescription__colonial_orientalist_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vedic_corpus_social_prescription__colonial_orientalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vedic_corpus_social_prescription__colonial_orientalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vedic_corpus_social_prescription__colonial_orientalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.55) because the arrangement genuinely resolves disputes and stabilizes expectations while converting status into administrable categories that feed revenue and jurisdiction. Suppression (0.66) is higher because the courts are backed by state power and because customary jurisdiction is displaced rather than negotiated. Theater (0.42) measures the gap between the timeless-unity the scholarship performs and the administrative work the code does. Accessibility collapse (0.62) is substantial but not total: local custom persisted in practice and conversion or migration remained real if costly exits. Resistance (0.45) reflects evasion, strategic litigation, and reform agitation. Coordination type is declared as enforcement_mechanism because the primary function is adjudication backed by state authority, not identity boundary maintenance, although the code does both. The measurement series share one time grid across all three tracked metrics, and the trajectory shows extraction and enforcement rising as codification matures. Fixing cost is classed prohibitive: by 1864 the code is embedded in courts, revenue, and status records, so removal costs more than any actor bears.
 *
 * PERSPECTIVAL GAP:
 *   From the administration's seat the constraint is coordination: a plural society receives a predictable, uniform adjudication. From the payer seats the same arrangement is extraction: categories that harden a negotiable order into legal status, applied by interpreters who do not share the subject's practice. The pandit seat sits between, collecting status from the code while being subordinate to it. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The colonial administration is the structural beneficiary: it sets the code, enforces it, and can change it at will (arbitrage exit), so its directionality sits near the beneficiary end. The pandit interpreters are beneficiaries too, but their exit is constrained because their standing depends on the court system that licenses them, so their directionality sits nearer the middle. Colonized legal subjects, low-status caste members, and women are the targets: they pay in court costs, revenue, and fixed status, with trapped or identity-locked exits pushing directionality toward the full-target end. Local custom authorities are excluded rather than coordinated: they are not in the codification conversation, and the royal courts' jurisdiction is built on that exclusion.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification separates scaffold from tangled rope and snare. The coordination function is real (dispute resolution, a common adjudicative surface), so a pure snare reading would miss what subjects actually received. But the sunset clause is rhetorical: the declared transition to a uniform code arrived only for general law, while personal law and caste categories persisted. The mandate of timeless Hindu law outlived the function it was declared to serve, which is the drift recorded in the scaffold_versus_entrenchment omega.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_frame_colonial,
    'This constraint is one reading of the kernel vedic_corpus_social_prescription: does the corpus constitute a unified legal system to be codified, a divinely mandated varna order, or a spiritual text without prescriptive social content?',
    'Side-by-side reading of the sibling constraints plus philological evidence on the corpus''s internal plurality and on its prescriptive passages.',
    'If the reformist reading is right, this constraint''s extractiveness collapses toward zero for social prescription and the codified order administers a construction with no referent; if the orthodox reading is right, the corpus is a divine order whose administration by a foreign sovereign is itself a category error.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_frame_colonial, conceptual, 'Committer frame: the readings disagree about the corpus''s unity and about its prescriptive status.').

omega_variable(
    construction_vs_translation_of_custom,
    'Does the codified Hindu law translate pre-existing indigenous legal practice, or does it construct a unified system out of a fluid and plural tradition?',
    'Comparison of pre-colonial local records, caste-assembly decisions, and customary practice with the digested texts and the court decisions that replaced them.',
    'If construction dominates, the coordination function is thinner and extraction higher because the code manufactures the categories it administers; if translation dominates, the arrangement is closer to genuine coordination with administrative overhead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(construction_vs_translation_of_custom, empirical, 'Whether the unified code records or manufactures the legal order it administers.').

omega_variable(
    scaffold_versus_entrenchment,
    'Was the arrangement genuinely transitional, to be superseded by uniform codification, or did the declared sunset never arrive, entrenching caste-based personal law permanently?',
    'Trajectory of Anglo-Hindu law after 1864: codification of general law, retention of personal law, and post-independence retention of Hindu personal law and caste categories.',
    'If the sunset never arrives and the arrangement persists by inertia and capture, the scaffold claim fails and the constraint computes as tangled rope or snare; if a genuine transition occurred, the scaffold claim stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scaffold_versus_entrenchment, empirical, 'Whether the sunset clause was real or rhetorical.').

omega_variable(
    beneficiary_incidence,
    'Did the extraction accrue to the colonial administration, to Brahmin pandit intermediaries, or to upper-caste litigants who used the courts to enforce status claims?',
    'Court records, revenue settlements, and litigation patterns showing which parties gained from codified caste law.',
    'If upper-caste litigants captured most gains, gain_flow shifts from the administration and the constraint reads as extraction for the colonized while remaining coordination for the administrator.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_incidence, empirical, 'Where the gains from codification actually landed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vedic_corpus_social_prescription__colonial_orientalist_reading, 1772, 1864).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vedi_tr_t1772, vedic_corpus_social_prescription__colonial_orientalist_reading, theater_ratio, 1772, 0.28).
narrative_ontology:measurement(vedi_tr_t1794, vedic_corpus_social_prescription__colonial_orientalist_reading, theater_ratio, 1794, 0.35).
narrative_ontology:measurement(vedi_tr_t1810, vedic_corpus_social_prescription__colonial_orientalist_reading, theater_ratio, 1810, 0.38).
narrative_ontology:measurement(vedi_tr_t1832, vedic_corpus_social_prescription__colonial_orientalist_reading, theater_ratio, 1832, 0.4).
narrative_ontology:measurement(vedi_tr_t1850, vedic_corpus_social_prescription__colonial_orientalist_reading, theater_ratio, 1850, 0.41).
narrative_ontology:measurement(vedi_tr_t1864, vedic_corpus_social_prescription__colonial_orientalist_reading, theater_ratio, 1864, 0.42).

% Extraction over time
narrative_ontology:measurement(vedi_be_t1772, vedic_corpus_social_prescription__colonial_orientalist_reading, base_extractiveness, 1772, 0.35).
narrative_ontology:measurement(vedi_be_t1794, vedic_corpus_social_prescription__colonial_orientalist_reading, base_extractiveness, 1794, 0.4).
narrative_ontology:measurement(vedi_be_t1810, vedic_corpus_social_prescription__colonial_orientalist_reading, base_extractiveness, 1810, 0.45).
narrative_ontology:measurement(vedi_be_t1832, vedic_corpus_social_prescription__colonial_orientalist_reading, base_extractiveness, 1832, 0.49).
narrative_ontology:measurement(vedi_be_t1850, vedic_corpus_social_prescription__colonial_orientalist_reading, base_extractiveness, 1850, 0.52).
narrative_ontology:measurement(vedi_be_t1864, vedic_corpus_social_prescription__colonial_orientalist_reading, base_extractiveness, 1864, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(vedi_su_t1772, vedic_corpus_social_prescription__colonial_orientalist_reading, suppression_requirement, 1772, 0.44).
narrative_ontology:measurement(vedi_su_t1794, vedic_corpus_social_prescription__colonial_orientalist_reading, suppression_requirement, 1794, 0.5).
narrative_ontology:measurement(vedi_su_t1810, vedic_corpus_social_prescription__colonial_orientalist_reading, suppression_requirement, 1810, 0.56).
narrative_ontology:measurement(vedi_su_t1832, vedic_corpus_social_prescription__colonial_orientalist_reading, suppression_requirement, 1832, 0.61).
narrative_ontology:measurement(vedi_su_t1850, vedic_corpus_social_prescription__colonial_orientalist_reading, suppression_requirement, 1850, 0.64).
narrative_ontology:measurement(vedi_su_t1864, vedic_corpus_social_prescription__colonial_orientalist_reading, suppression_requirement, 1864, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vedic_corpus_social_prescription__colonial_orientalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(vedic_corpus_social_prescription__colonial_orientalist_reading, vedic_corpus_social_prescription__orthodox_varna_reading).
narrative_ontology:affects_constraint(vedic_corpus_social_prescription__colonial_orientalist_reading, vedic_corpus_social_prescription__reformist_spiritual_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the kernel vedic_corpus_social_prescription: the colonial orientalist reading (unified legal code for governance), the orthodox varna reading (divine hierarchy), and the reformist spiritual reading (no prescriptive social content) share a corpus but differ in referent and extractiveness; each is authored as a separate constraint because the values are not one constraint measured differently.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
