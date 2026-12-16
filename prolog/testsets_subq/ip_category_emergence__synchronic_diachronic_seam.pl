% ============================================================================
% CONSTRAINT STORY: ip_category_emergence__synchronic_diachronic_seam
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ip_category_emergence__synchronic_diachronic_seam, []).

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
 *   constraint_id: ip_category_emergence__synchronic_diachronic_seam
 *   human_readable: Statute of Anne Author-Origin Narrative
 *   domain: legal/intellectual_property/historical_jurisprudence
 *
 * SUMMARY:
 *   The Statute of Anne (1710) is the fixed text through which Anglo-American
 *   copyright legitimizes itself: treatises, opinions and international
 *   instruments all trace authorial copyright to it. This story treats that
 *   origin narrative as the constraint and reads it through the
 *   synchronic/diachronic seam. The narrative asserts one founding event, but
 *   two components are distinguishable in principle - a category becoming
 *   thinkable (ownable expression as a legal object) and an occupancy change
 *   (the author entering the set of legitimate claimants). The seam reading
 *   asks whether these vary independently or whether the distinction is an
 *   artifact of imposing a temporal frame on a single structural
 *   transformation. The record supplies candidates for both: the Stationers'
 *   Company held a registered copy for a century and a half with no authorial
 *   category, and authors conveyed manuscripts as holders before any statute
 *   recognized them. Interval units are approximately decades from enactment
 *   (0) to the contemporary doctrinal and historiographic state (30).
 *
 * KEY AGENTS:
 *   - rights_holding_publishers: Primary beneficiary (institutional/arbitrage) - collects the rights the narrative legitimizes
 *   - authors_as_legal_class: Beneficiary in form, payer in substance (moderate/constrained) - holds title long enough to transfer it
 *   - reading_public: Payer (powerless/constrained) - bears access costs and term extension
 *   - copyright_judiciary_and_doctrinal_writers: Agenda setter (institutional/constrained) - administers the narrative in adjudication
 *   - stationers_company: Historical payer and partial beneficiary (organized/trapped) - lost guild authority, bought statutory rights
 *   - ip_historians: Analytical observer (analytical/analytical) - reconstructs the record that dissociates the narrative's components
 *   - unlicensed_provincial_printers: Excluded (powerless/trapped) - no claimant standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ip_category_emergence__synchronic_diachronic_seam, 0.62).
domain_priors:suppression_score(ip_category_emergence__synchronic_diachronic_seam, 0.5).
domain_priors:theater_ratio(ip_category_emergence__synchronic_diachronic_seam, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ip_category_emergence__synchronic_diachronic_seam, extractiveness, 0.62).
narrative_ontology:constraint_metric(ip_category_emergence__synchronic_diachronic_seam, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(ip_category_emergence__synchronic_diachronic_seam, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ip_category_emergence__synchronic_diachronic_seam, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(ip_category_emergence__synchronic_diachronic_seam, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ip_category_emergence__synchronic_diachronic_seam, tangled_rope).
narrative_ontology:human_readable(ip_category_emergence__synchronic_diachronic_seam, "Statute of Anne Author-Origin Narrative").
narrative_ontology:topic_domain(ip_category_emergence__synchronic_diachronic_seam, "legal/intellectual_property/historical_jurisprudence").

domain_priors:requires_active_enforcement(ip_category_emergence__synchronic_diachronic_seam).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ip_category_emergence__synchronic_diachronic_seam, '05bae7dc-cb66-4a2c-8c05-b836f86a5762').
narrative_ontology:cs_kernel_codification('05bae7dc-cb66-4a2c-8c05-b836f86a5762', fixed_text).
narrative_ontology:cs_authority_grounding('05bae7dc-cb66-4a2c-8c05-b836f86a5762', lineage).
narrative_ontology:cs_interpretation_layer_present('05bae7dc-cb66-4a2c-8c05-b836f86a5762').
narrative_ontology:cs_reading_relation('05bae7dc-cb66-4a2c-8c05-b836f86a5762', ip_category_emergence__thinkability_reading, influences).
narrative_ontology:cs_reading_relation('05bae7dc-cb66-4a2c-8c05-b836f86a5762', ip_category_emergence__first_holding_reading, coexists_with).
narrative_ontology:cs_axiom('05bae7dc-cb66-4a2c-8c05-b836f86a5762', foundational, category_and_occupancy_are_distinct_variables).
narrative_ontology:cs_axiom_status(category_and_occupancy_are_distinct_variables, holdable).
narrative_ontology:cs_axiom_grounding('05bae7dc-cb66-4a2c-8c05-b836f86a5762', category_and_occupancy_are_distinct_variables, empirically_contingent).
narrative_ontology:cs_axiom('05bae7dc-cb66-4a2c-8c05-b836f86a5762', secondary, statutory_date_is_the_periodization_unit).
narrative_ontology:cs_axiom_status(statutory_date_is_the_periodization_unit, overridden).
narrative_ontology:cs_axiom_grounding('05bae7dc-cb66-4a2c-8c05-b836f86a5762', statutory_date_is_the_periodization_unit, conventional).
narrative_ontology:cs_reference_frame('05bae7dc-cb66-4a2c-8c05-b836f86a5762', separable_category_occupancy).
narrative_ontology:cs_drift_state('05bae7dc-cb66-4a2c-8c05-b836f86a5762', contemporary_historicist_historiography, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('05bae7dc-cb66-4a2c-8c05-b836f86a5762', '').
narrative_ontology:cs_kernel_id(ip_category_emergence__synchronic_diachronic_seam, ip_category_emergence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ip_category_emergence__synchronic_diachronic_seam, rights_holding_publishers).
narrative_ontology:constraint_beneficiary(ip_category_emergence__synchronic_diachronic_seam, authors_as_legal_class).
narrative_ontology:constraint_victim(ip_category_emergence__synchronic_diachronic_seam, reading_public).
narrative_ontology:constraint_victim(ip_category_emergence__synchronic_diachronic_seam, stationers_company).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ip_category_emergence__synchronic_diachronic_seam, stationers_company).
narrative_ontology:constraint_victim(ip_category_emergence__synchronic_diachronic_seam, authors_as_legal_class).
narrative_ontology:constraint_vindicates(ip_category_emergence__synchronic_diachronic_seam, authorial_origin_of_copyright).
narrative_ontology:constraint_vindicates(ip_category_emergence__synchronic_diachronic_seam, copyright_as_incorporeal_property).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own and license the exclusive rights the origin narrative legitimizes. The narrative presents their titles as derivative of an authorial claim, which secures public deference and judicial protection; they fund the treatises, casebooks and litigation that keep it operative, and they collect the licence revenue it sustains. Exit is arbitrage: production and licensing can shift between jurisdictions with stronger or weaker rights regimes.
narrative_ontology:constraint_stakeholder(ip_category_emergence__synchronic_diachronic_seam, rights_holding_publishers, beneficiary,
    institutional, generational, arbitrage, global).

% Constituted as rights holders by the narrative, which gives them a legal persona courts recognize. The position is transitory in practice: publishing contracts vest the exclusive rights in intermediaries before royalties are realized, so authors hold title long enough to transfer it. They benefit from the recognition and bear the market risk; leaving the arrangement means leaving the professional author role.
narrative_ontology:constraint_stakeholder(ip_category_emergence__synchronic_diachronic_seam, authors_as_legal_class, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(ip_category_emergence__synchronic_diachronic_seam, authors_as_legal_class, payer).

% Bear the access costs of the exclusive rights the narrative legitimizes: higher prices, restricted uses, and terms that have grown from fourteen years to life plus seventy. They have no seat in the doctrinal conversation that fixes the narrative's terms, and their interest in a robust public domain has no litigating champion of comparable resources - though in 1774 a coalition of rival booksellers, Scottish printers and readers defeated perpetual copyright.
narrative_ontology:constraint_stakeholder(ip_category_emergence__synchronic_diachronic_seam, reading_public, payer,
    powerless, generational, constrained, global).

% Administer the origin narrative in adjudication and treatise writing: 1710 is cited as the founding moment in opinions and hornbooks, and that citation is how the narrative stays authoritative. They are not free to abandon it, since their legitimacy rests on continuity with the statutory text and the case law built on it, but they can re-weight its emphasis. Exit is constrained: recusal or scholarly departure is possible, repudiating the text is not.
narrative_ontology:constraint_stakeholder(ip_category_emergence__synchronic_diachronic_seam, copyright_judiciary_and_doctrinal_writers, agenda_setter,
    institutional, generational, constrained, national).

% Held the pre-1710 monopoly over registered copies. The statute's vesting of the initial right in authors reorganized the registry it administered; it responded by purchasing authors' rights, losing the guild's formal authority while regaining much of the economic substance. Its position is the historical proof case for category-without-author-occupancy, and its exit was trapped at the moment of reorganization.
narrative_ontology:constraint_stakeholder(ip_category_emergence__synchronic_diachronic_seam, stationers_company, payer,
    organized, generational, trapped, national).
narrative_ontology:stakeholder_secondary_role(ip_category_emergence__synchronic_diachronic_seam, stationers_company, beneficiary).

% Reconstruct the 1710 record from Stationers' registers, chancery bills and the statute's drafting history. Their accounts dissociate the origin narrative's components: a guild copy right with no authorial category, and authorial contracts with no statutory category. Their findings circulate in the academy and only rarely reach the doctrinal surface. Exit is analytical: they can leave the field, but they cannot make the doctrinal seat hear them.
narrative_ontology:constraint_stakeholder(ip_category_emergence__synchronic_diachronic_seam, ip_historians, observer,
    analytical, generational, analytical, continental).

% Printed outside the London register and had no standing to claim a copy. Their exclusion is what the registered right consists in; they would argue the right is a licensing privilege rather than a property in expression, but no court heard them as claimants. Exit is trapped: they cannot obtain standing without becoming what they are excluded from.
narrative_ontology:constraint_stakeholder(ip_category_emergence__synchronic_diachronic_seam, unlicensed_provincial_printers, excluded,
    powerless, biographical, trapped, regional).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Gives courts, owners and creators a shared account of what a copyright is and where it comes from, so title can be established, transferred and enforced without re-litigating the nature of the right in every case.
% TRANSFER_FUNCTION: Moves exclusive rights, and the rents they produce, from the author (the nominal holder) through contracts to publishers and other intermediaries, while the justification for the right is sourced back to the author's originating act.
% ABSENT_VOICES: Provincial printers outside the London register and the reading public have no claimant seat. Non-European print economies - Song woodblock publishing, Ottoman and South Asian manuscript trades - had copying norms without an authorial property category and never enter the comparative frame that would test the seam. They would object that the authorial category is a local invention presented as a general one.
% DISAPPEARANCE_RATIONALE: Statutory copyright would persist for a time as bare positive law, but the justification structure for title chains, moral-rights claims and international harmonization (Berne's author-centered basis) would reorganize; the author figure that anchors the transfer chain would have to be replaced by whatever the statute actually protects, and the intermediary rents it supports would be renegotiated.
% FOUNDING_PROBLEM: Reorganize the post-guild print economy: secure a transferable, enforceable right in intangible works after the Stationers' monopoly could no longer be the basis of order, while satisfying the demand that learning be encouraged.
% FOUNDING_PROBLEM_CORROBORATION: The benefiting parties attest the problem as authorial protection. Outside that set, Stationers' Company records and the statute's bookseller-driven drafting history attest a trade-regulation problem, and legal historians (Patterson, Feather, Rose, Deazley) attest that the authorial framing was constructed after the fact. No claimant outside the rights-holding set attests the authorial account as the founding problem.
narrative_ontology:disappearance_verdict(ip_category_emergence__synchronic_diachronic_seam, world_rearranges).
narrative_ontology:founding_problem_status(ip_category_emergence__synchronic_diachronic_seam, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ip_category_emergence__synchronic_diachronic_seam, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ip_category_emergence__synchronic_diachronic_seam, 'none', 1).
narrative_ontology:epsilon_provenance(ip_category_emergence__synchronic_diachronic_seam, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ip_category_emergence__synchronic_diachronic_seam_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ip_category_emergence__synchronic_diachronic_seam, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ip_category_emergence__synchronic_diachronic_seam_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The origin narrative is claimed as tangled rope and the metrics are authored independently of that claim. Extractiveness is 0.62: the narrative takes nothing by itself, but it is the justification on which term extension, transfer and enforcement rest, and those have moved steadily toward rights holders since 1710 - the post-1774 statutory term grew from fourteen years to life plus seventy. Suppression is 0.5: the constraint is maintained less by force than by doctrinal authority and by the cost of arguing outside the standard account, though the printers actually excluded felt a much harder edge. Theater ratio is 0.5: the narrative is recited as origin in opinions and casebooks while the professional historiography has largely abandoned it as description, so at the interval's end the performative share is at parity with the operative share. Accessibility collapse is 0.4: alternative accounts are readily available to scholars and occasionally reach courts, so understanding the constraint does not close off alternatives. Resistance is 0.45: historicist scholarship, the public-domain movement and comparative work on non-authorial print economies contest it actively, but no contestant has institutional standing comparable to the rights-holding seat. All three tracked metrics sit on one shared grid so no time point carries a substituted scalar.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. The rights-holding seat experiences the narrative as justification: title derives from authorship, so its holdings are legitimate and its enforcement is protective. The doctrinal seat experiences it as a constraint on interpretation: it must decide within a text whose authority it cannot repudiate while reconciling an origin story with a record that does not support it. The authorial seat experiences it ambivalently: the narrative confers a legal persona and simultaneously structures the transfer that empties it. The public seat experiences only downstream effects, because the narrative's terms are settled in a conversation it does not join. The historians see the full structure and are the only seat with analytical exit.
 *
 * DIRECTIONALITY LOGIC:
 *   Publishers are the structural beneficiary: they hold the rights the narrative legitimizes, can move between jurisdictions (arbitrage), and plan on generational horizons. The reading public is a target: powerless, constrained, bearing access costs across generations. The Stationers' Company is a target at the 1710 moment - organized but trapped by the statutory reorganization - though it recaptured economic substance by purchasing authorial rights, which is why its secondary role is beneficiary. The doctrinal writers sit near symmetric: they administer the narrative but their authority depends on continuing it. Historians have analytical exit and stand outside the claimant structure. One override is declared: the moderate-power seat (authors) is set to d = 0.45 rather than the beneficiary-end value the role declaration alone would derive, because authors are beneficiaries in form and payers in substance - the transfer structure takes the rights they hold. Coalition note: the powerless seats have historically coalitioned with rival booksellers, and in Donaldson v. Becket (1774) that coalition defeated perpetual copyright, so powerless is not inert.
 *
 * MANDATROPHY ANALYSIS:
 *   The origin narrative's mandate may have outlived its function: the problem it was built for - reorganizing a post-guild print economy - is long solved, and the narrative now justifies an extended rights regime. Classifying it as mandatrophic would over-read the record, because it still performs real coordination (attribution, title chains, international harmonization) and concentrated beneficiaries actively maintain it; that combination is tangled rope, not a degraded shell. The seam test guards the opposite error: treating the narrative's two components as separate constraints when they may be one event described twice would inflate the corpus with spurious distinctions, while treating them as necessarily fused would erase the dissociation the Stationers' record documents. The classification therefore neither collapses the kernel prematurely nor certifies it on the strength of a label.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of kernel ip_category_emergence - what would the sibling readings change structurally, and where is the disagreement located?',
    'Compare this reading''s structural data (beneficiary and victim sets, extractiveness, exit options) against the thinkability_reading and first_holding_reading constraints; the disagreement should appear in the structural data, not only in the narrative.',
    'If the siblings differ only in emphasis and not in structural data, the kernel is spurious and the readings should be merged into one constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-provenance omega for the seam reading of ip_category_emergence.').

omega_variable(
    m4_m5_independence,
    'Can category emergence and occupancy change be observed independently, or do they always co-occur?',
    'Comparative legal history across jurisdictions (Venetian privilegi, French privilege, German reprinting debates, English Stationers'' registers), coding each date for the presence of the category and the presence of the author in the claimant set.',
    'If they always co-occur, the seam reading collapses the kernel to a single constraint and the sibling readings are two descriptions of one event; if they dissociate, the kernel''s two-reading structure is authentic.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(m4_m5_independence, empirical, 'Whether the M4/M5 distinction has discriminating historical evidence.').

omega_variable(
    category_retrojection,
    'Is authorial copyright a category actually present in 1710, or a nineteenth-century retrojection onto the statute?',
    'Trace the concept through eighteenth- and nineteenth-century treatises; compare the statute''s operative language (copy, books, authors) with later formulations (literary property, intellectual property).',
    'If retrojected, the thinkability reading dates a category that did not exist and the seam is an artifact of periodization rather than of the record.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(category_retrojection, conceptual, 'Whether the category whose emergence is dated is the category that existed.').

omega_variable(
    stationers_copy_identity,
    'Is the Stationers'' registered copy the same legal object as statutory copyright, or a different institution that cannot evidence category-without-occupancy?',
    'Compare the incidents of the copy (registration, transfer, perpetual duration, guild enforcement) with the incidents of statutory copyright (fixed term, authorial origin, statutory remedy).',
    'If they are different categories, the strongest evidence for independence dissolves and the seam reading trends toward the collapse verdict.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(stationers_copy_identity, conceptual, 'Whether the pre-1710 copy is the same legal object as post-1710 copyright.').

omega_variable(
    theater_ratio_measurement,
    'What share of the origin narrative''s doctrinal activity is performative citation rather than operative reasoning?',
    'Code appellate copyright opinions for whether 1710 is cited as operative authority or as origin ritual, and compare with the historiography''s assessment.',
    'A theater ratio above 0.5 would move the constraint toward the degraded-inertia profile in temporal analysis, which would change the mandatrophy reading even though concentrated beneficiaries argue against it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(theater_ratio_measurement, empirical, 'Whether the narrative''s maintenance is mostly ritual.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ip_category_emergence__synchronic_diachronic_seam, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ip_c_tr_t0, ip_category_emergence__synchronic_diachronic_seam, theater_ratio, 0, 0.08).
narrative_ontology:measurement(ip_c_tr_t6, ip_category_emergence__synchronic_diachronic_seam, theater_ratio, 6, 0.16).
narrative_ontology:measurement(ip_c_tr_t12, ip_category_emergence__synchronic_diachronic_seam, theater_ratio, 12, 0.24).
narrative_ontology:measurement(ip_c_tr_t18, ip_category_emergence__synchronic_diachronic_seam, theater_ratio, 18, 0.32).
narrative_ontology:measurement(ip_c_tr_t24, ip_category_emergence__synchronic_diachronic_seam, theater_ratio, 24, 0.42).
narrative_ontology:measurement(ip_c_tr_t30, ip_category_emergence__synchronic_diachronic_seam, theater_ratio, 30, 0.5).

% Extraction over time
narrative_ontology:measurement(ip_c_be_t0, ip_category_emergence__synchronic_diachronic_seam, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(ip_c_be_t6, ip_category_emergence__synchronic_diachronic_seam, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(ip_c_be_t12, ip_category_emergence__synchronic_diachronic_seam, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(ip_c_be_t18, ip_category_emergence__synchronic_diachronic_seam, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(ip_c_be_t24, ip_category_emergence__synchronic_diachronic_seam, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(ip_c_be_t30, ip_category_emergence__synchronic_diachronic_seam, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(ip_c_su_t0, ip_category_emergence__synchronic_diachronic_seam, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(ip_c_su_t6, ip_category_emergence__synchronic_diachronic_seam, suppression_requirement, 6, 0.26).
narrative_ontology:measurement(ip_c_su_t12, ip_category_emergence__synchronic_diachronic_seam, suppression_requirement, 12, 0.32).
narrative_ontology:measurement(ip_c_su_t18, ip_category_emergence__synchronic_diachronic_seam, suppression_requirement, 18, 0.4).
narrative_ontology:measurement(ip_c_su_t24, ip_category_emergence__synchronic_diachronic_seam, suppression_requirement, 24, 0.46).
narrative_ontology:measurement(ip_c_su_t30, ip_category_emergence__synchronic_diachronic_seam, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ip_category_emergence__synchronic_diachronic_seam, identity_coordination).
narrative_ontology:affects_constraint(ip_category_emergence__synchronic_diachronic_seam, ip_category_emergence__thinkability_reading).
narrative_ontology:affects_constraint(ip_category_emergence__synchronic_diachronic_seam, ip_category_emergence__first_holding_reading).

% DUAL FORMULATION NOTE:
% The ip_category_emergence kernel decomposes into three linked readings of one 1710 anchor: thinkability_reading (category emergence), first_holding_reading (occupancy change), and this seam reading, which tests whether the first two are independent constraints or one event under two descriptions. If the seam test finds co-occurrence the family should collapse to a single constraint; if it finds dissociation all three stand.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(ip_category_emergence__synchronic_diachronic_seam, moderate, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
