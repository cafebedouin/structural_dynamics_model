% ============================================================================
% CONSTRAINT STORY: shinbutsu_ontological_commitment__partition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_ontological_commitment__partition_reading, []).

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
 *   constraint_id: shinbutsu_ontological_commitment__partition_reading
 *   human_readable: Shinbutsu Domain Partition: Life-Cycle and Mortuary Jurisdictions
 *   domain: religious/institutional
 *
 * SUMMARY:
 *   This story is one reading of the shinbutsu ontological-commitment kernel:
 *   the partition reading. In Japanese practice from the Tokugawa
 *   registration regime through the Meiji separation to the postwar
 *   settlement, households have obtained life-cycle rites from shrines and
 *   mortuary-ancestral rites from temples, moving between the two without
 *   reconciling their cosmologies. Under this reading the two establishments
 *   did not need an integrated ontology: they divided the ritual field, each
 *   with its own authority, texts, and personnel, and lay practitioners
 *   preserved autonomy across the boundary. The arrangement is not pure
 *   coordination. It is entangled with a mortuary economy, parish dues, and
 *   state administration, and it is one of three live readings of the same
 *   material - the others hold that kami and buddhas were aspects of one
 *   order, or that the mixture was tolerated incoherence.
 *
 * KEY AGENTS:
 *   - buddhist_temple_clergy: mortuary-domain holder and principal collector of danka dues and funeral fees (institutional, constrained exit)
 *   - shinto_shrine_priesthood: life-cycle-domain holder collecting parish dues and offerings (organized, constrained exit)
 *   - secular_funeral_industry: beneficiary of the mortuary market bearing no ritual authority (organized, mobile)
 *   - danka_households: temple-registered households bearing dues, funeral costs, and grave upkeep (moderate, constrained exit)
 *   - ujiko_parishioners: shrine-attached households with weaker, more voluntary obligation (moderate, mobile)
 *   - state_ritual_administration: Tokugawa registries, Meiji separation, postwar disestablishment (institutional, arbitrage exit)
 *   - urban_secular_households: unaffiliated households outside the establishments' councils (moderate, mobile, excluded)
 *   - christian_and_minority_households: households the registration system certified and excluded (powerless, trapped historically)
 *   - religious_studies_observers: historians of religion disputing the kernel (analytical, analytical exit)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_ontological_commitment__partition_reading, 0.44).
domain_priors:suppression_score(shinbutsu_ontological_commitment__partition_reading, 0.22).
domain_priors:theater_ratio(shinbutsu_ontological_commitment__partition_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__partition_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__partition_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__partition_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__partition_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__partition_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_ontological_commitment__partition_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_ontological_commitment__partition_reading, "Shinbutsu Domain Partition: Life-Cycle and Mortuary Jurisdictions").
narrative_ontology:topic_domain(shinbutsu_ontological_commitment__partition_reading, "religious/institutional").

domain_priors:requires_active_enforcement(shinbutsu_ontological_commitment__partition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_ontological_commitment__partition_reading, '9b74228a-4d35-468f-aaec-72bd2c06e45d').
narrative_ontology:cs_kernel_codification('9b74228a-4d35-468f-aaec-72bd2c06e45d', implicit).
narrative_ontology:cs_authority_grounding('9b74228a-4d35-468f-aaec-72bd2c06e45d', practice).
narrative_ontology:cs_interpretation_layer_present('9b74228a-4d35-468f-aaec-72bd2c06e45d').
narrative_ontology:cs_reading_relation('9b74228a-4d35-468f-aaec-72bd2c06e45d', shinbutsu_ontological_commitment__syncretic_reading, coexists_with).
narrative_ontology:cs_reading_relation('9b74228a-4d35-468f-aaec-72bd2c06e45d', shinbutsu_ontological_commitment__incoherence_reading, influences).
narrative_ontology:cs_axiom('9b74228a-4d35-468f-aaec-72bd2c06e45d', foundational, ritual_domain_partition_without_ontological_synthesis).
narrative_ontology:cs_axiom_status(ritual_domain_partition_without_ontological_synthesis, holdable).
narrative_ontology:cs_axiom_grounding('9b74228a-4d35-468f-aaec-72bd2c06e45d', ritual_domain_partition_without_ontological_synthesis, empirically_contingent).
narrative_ontology:cs_axiom('9b74228a-4d35-468f-aaec-72bd2c06e45d', secondary, lay_practice_navigates_both_domains_without_reconciliation).
narrative_ontology:cs_axiom_status(lay_practice_navigates_both_domains_without_reconciliation, holdable).
narrative_ontology:cs_axiom_grounding('9b74228a-4d35-468f-aaec-72bd2c06e45d', lay_practice_navigates_both_domains_without_reconciliation, empirically_contingent).
narrative_ontology:cs_reference_frame('9b74228a-4d35-468f-aaec-72bd2c06e45d', ritual_domain_partition).
narrative_ontology:cs_drift_state('9b74228a-4d35-468f-aaec-72bd2c06e45d', post_secularization_contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9b74228a-4d35-468f-aaec-72bd2c06e45d', '').
narrative_ontology:cs_kernel_id(shinbutsu_ontological_commitment__partition_reading, shinbutsu_ontological_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__partition_reading, buddhist_temple_clergy).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__partition_reading, shinto_shrine_priesthood).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__partition_reading, secular_funeral_industry).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__partition_reading, danka_households).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__partition_reading, ujiko_parishioners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers mortuary and memorial rites - funerals, graves, obon, periodic memorial services - and issues posthumous names. Collects danka dues, funeral fees, and grave upkeep; historically held the household registration monopoly under the tera-uke system. Its domain is death and ancestral continuity, and it does not contest the shrine's life-cycle rites. Leaving the domain would mean giving up the mortuary income that sustains most temples.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, buddhist_temple_clergy, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_commitment__partition_reading, buddhist_temple_clergy, agenda_setter).

% Conducts life-cycle and seasonal rites - New Year visits, child presentation, weddings, harvest and local festivals - and maintains shrine grounds. Collects parish dues, offerings, and amulet sales; the shrine association coordinates many small shrines whose priests are aging and whose income is thin. It leaves funerals and memorials to the temples and does not claim authority over the dead.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, shinto_shrine_priesthood, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_commitment__partition_reading, shinto_shrine_priesthood, agenda_setter).

% Arranges cremation, ceremony halls, catering, transport, and body handling, often hiring the temple only for the chant and the posthumous name. It earns from the same mortuary domain the temple claims while bearing none of the temple's ritual authority. It is indifferent to the ontological question: it sells a service households need whatever they believe.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, secular_funeral_industry, beneficiary,
    organized, generational, mobile, national).

% Registered at a family temple, paying dues and funeral fees, maintaining the grave, and receiving memorial services for ancestors. They also visit shrines for life-cycle rites without experiencing any conflict between the two. Exit means abandoning the grave, rupturing neighborhood standing, or paying a secular operator; a few households do leave, at real cost.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, danka_households, payer,
    moderate, biographical, constrained, local).

% Neighborhood households attached to a shrine, paying modest dues and attending festivals. Attachment is weaker and more voluntary than the temple's danka bond: they can attend another shrine or none without administrative consequence. The shrine's life-cycle services are a convenience rather than an obligation.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, ujiko_parishioners, payer,
    moderate, biographical, mobile, local).

% Tokugawa registries used temples to certify households as non-Christian; the Meiji state then mandated kami-buddha separation and promoted Shinto as a state cult; the postwar state disestablished both. It gains legible, jurisdictional religious administration and the absence of a unified ritual rival, without collecting ritual fees. It can redefine the arrangement by edict, which is why its exit is cheap.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, state_ritual_administration, agenda_setter,
    institutional, generational, arbitrage, national).

% Households with no temple affiliation, choosing secular funerals, non-religious or Christian weddings, and New Year shrine visits as entertainment. They would say the partition is irrelevant to their lives, but they sit outside the establishments' councils; the temple fee schedule still assumes them as customers, and their absence is represented nowhere.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, urban_secular_households, excluded,
    moderate, biographical, mobile, national).

% Historically registered at temples to certify non-Christianity, with concealed believers sometimes keeping both a temple registry and a hidden altar. They had no standing to object to the arrangement that certified them. Their successors are voluntary members of minority religions who remain outside the danka system's councils.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, christian_and_minority_households, excluded,
    powerless, biographical, trapped, local).

% Historians and phenomenologists of religion who dispute whether the two traditions had integrated ontologies or separate domains. They read ritual manuals, parish registers, doctrinal texts, and household surveys; they neither collect nor pay, and their dispute is the kernel this story is one reading of.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__partition_reading, religious_studies_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_ontological_commitment__partition_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates ritual labor between two establishments so that a household can obtain both worldly blessing (birth, marriage, harvest, New Year) and mortuary-ancestral services (funeral, memorial, grave) without jurisdictional competition, and so that the state can register households through one of them.
% TRANSFER_FUNCTION: Moves money and ritual obligation from households to the two clergies and the secular funeral industry - temple dues, funeral fees, posthumous names, grave upkeep; shrine dues, offerings, amulet sales - and moves legitimation upward to the ritual administration. In exchange, households receive ritual services, social standing, and a maintained relationship with the dead.
% ABSENT_VOICES: Households with no affiliation, converts, and the unchurched urban population are absent from the establishments' councils; so are the ancestors whose ritual status is administered on their behalf, and the Christian households the registration system was built to exclude rather than hear.
% DISAPPEARANCE_RATIONALE: Both establishments' economies depend on the division: temple finances on mortuary rites, shrine finances on life-cycle rites, and the funeral industry on the mortuary market. Ending the partition would force direct competition for both kinds of rite, reallocate graves and parish rolls, and reorganize the funeral market. Households would still need rites, but from different providers.
% FOUNDING_PROBLEM: How to secure both worldly flourishing and the safe passage of the dead in a society where two ritual establishments with different cosmological vocabularies coexist, without requiring a single unified ontology.
% FOUNDING_PROBLEM_CORROBORATION: The clergies attest that the ritual problem is live. Independent survey research (NHK and ISSP religion modules), folklore studies, and household expenditure data attest continued dual practice while documenting declining belief; historians of Japanese religion, outside both clergies, document that the Meiji state enforced the separation. No single outside source settles whether the problem is live or has become a fee-collecting routine.
narrative_ontology:disappearance_verdict(shinbutsu_ontological_commitment__partition_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_ontological_commitment__partition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_ontological_commitment__partition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_ontological_commitment__partition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_ontological_commitment__partition_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_ontological_commitment__partition_reading_tests).
:- end_tests(shinbutsu_ontological_commitment__partition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement this story is about, assessed from the partition reading's own position, and are independent of the claimed type. Extractiveness 0.44 (2020): households still pay temple dues, funeral fees, posthumous names, and grave upkeep, plus shrine dues and offerings; no legal compulsion remains, so the extraction is carried by economic and social structure rather than coercion. Suppression 0.22: after the 1945 Shinto Directive and disestablishment there is no state enforcement; what remains is neighborhood pressure and the cost of abandoning a grave. Theater 0.52: an increasing share of ritual activity is fee-for-service maintenance of forms whose doctrinal content is no longer held by either party. Accessibility collapse 0.45: secular funerals, non-religious weddings, and unaffiliated life are available but socially costly. Resistance 0.35: temple divorce (danka oidasu), secularization, and reform movements inside both establishments. The claimed type is tangled rope because the arrangement does genuine coordination work - a household can obtain both life-cycle and mortuary rites with no jurisdictional conflict and no need to reconcile cosmologies - while carrying asymmetric extraction that depends on institutional enforcement. The coordination type is identity coordination: the partition allocates household membership (danka/ujiko), ancestral status, and community standing. Measurements share one six-point grid - 1603, 1700, 1868, 1889, 1945, 2020 - so no series is sampled at a point another series lacks. Extraction peaks at the Tokugawa registration regime and at the Meiji reallocation; suppression peaks in 1868 when the state enforced separation and persecuted Buddhism; both fall sharply after 1945 while theater rises.
 *
 * PERSPECTIVAL GAP:
 *   From the temple seat the arrangement is a stable division of labor with a sacred duty to the dead; from the shrine seat it is a thinner but older authority over life and the living. From the danka household's seat it is a dual obligation with real fees and a grave that cannot easily be abandoned; from the ujiko seat it is a light, voluntary attachment. From the state seat it is legible administration; from the secular urban household it is irrelevant; from the analytical seat it is a contested ontology. The engine computes per-seat classifications from these positions: the same structure that is coordination from the beneficiary seats is extraction from the constrained payer seats, and the authored claim does not adjudicate which seat's view is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   The clergies and the funeral industry are beneficiaries of the arrangement - they collect dues and fees and are not themselves governed by the obligations they administer - so they sit toward the beneficiary end (low d). Danka households are the most fully targeted seat: they pay, they are locally bound by grave and neighborhood ties, and their exit is constrained, so their d sits nearest the full-target end. Ujiko parishioners also pay but are mobile, so their d sits nearer the symmetric middle. The urban unaffiliated are excluded from the establishments' decisions but can exit without cost, which keeps their effective coupling low even though their nominal d is high. The state administration sets and enforces the boundary while exiting cheaply, so it sits toward the beneficiary end of the enforcement relation. Observers are analytical (d near 0.5). No directionality override is authored because beneficiary/victim declarations plus exit options already express these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The obvious misreadings are rope and snare. Rope: the partition looks like pure coordination because the two domains do not compete and laypeople move between them freely - if that were all, the arrangement would be a net benefit and the fee structures incidental. Snare: the mortuary monopoly looks like pure extraction with a religious cover story - if that were all, the arrangement would be rent-seeking without a coordination function. Tangled rope holds that both are true through the same structure, which the beneficiary and victim declarations record. The mandatrophy question is whether the founding problem has outlived the arrangement: the ritual need for both kinds of rite persists, the ontological need the kernel is about has become academic, and the fee economy persists. The R5 status is contested rather than dead, because the clergies attest a live ritual problem while secular households and historians attest a routine that persists without one. If the clergies stopped profiting, the arrangement would drift toward piton; if the payers were hurt enough to exit en masse, it would drift toward snare or dissolve. The measurements - theater rising, suppression falling - are the drift signature that lets the engine date any transition rather than assume it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity_and_disagreement_location,
    'This story is the partition reading of the shinbutsu ontological-commitment kernel; at what level is the disagreement with the syncretic and incoherence readings located?',
    'Side-by-side comparison of the three readings on the same evidence: clerical doctrinal texts, ritual manuals, parish registers, and household practice surveys. The comparison identifies whether the readings differ about doctrine, about practice, or about the institutional relation.',
    'If the disagreement is doctrinal only, the partition reading survives as a description of practice. If it is about practice, this reading competes directly with the syncretic reading over the same evidence and its epsilon is revised.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity_and_disagreement_location, conceptual, 'Committer structure: which reading this is, and where the kernel disagreement is located.').

omega_variable(
    doctrinal_integration_scope,
    'Did honji-suijaku metaphysics govern lay ritual practice, or was it confined to clerical elites while household practice remained partitioned?',
    'Comparative study of medieval sermon texts and ritual manuals against parish records, grave registries, and household practice evidence.',
    'If doctrine governed practice, the partition reading weakens toward the syncretic reading and the authored extractiveness should be re-measured on a more integrated arrangement; if confined to elites, the partition reading is confirmed at the practical level.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(doctrinal_integration_scope, empirical, 'Whether ontological integration was doctrinal-elite or practice-wide.').

omega_variable(
    meiji_separation_as_cause_or_codification,
    'Is the partition a premodern functional reality that the Meiji state merely codified, or a modern state construction projected backward?',
    'Archival comparison of pre-1868 shrine-temple administration records with post-1868 separation edicts and local enforcement records.',
    'If the partition is a Meiji artifact, the reference frame should be recentered on 1868, the premodern drift is misdated, and the reading''s claim about premodern practice should be withdrawn.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(meiji_separation_as_cause_or_codification, empirical, 'Whether the partition predates its 1868 codification.').

omega_variable(
    receipt_concentration,
    'Do the mortuary receipts concentrate in the temple clergy, or disperse across the secular funeral industry and other providers?',
    'Household expenditure surveys and funeral-cost accounting broken out by provider (temple fee, ceremony hall, cremation, catering, grave upkeep).',
    'If one provider captures most of the extraction, gain_flow should name that seat and the tangled-rope versus piton discrimination changes; if receipts are split, the authored diffuse receipt stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(receipt_concentration, empirical, 'Whether any single seat captures the mortuary extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_ontological_commitment__partition_reading, 1603, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shin_tr_t1603, shinbutsu_ontological_commitment__partition_reading, theater_ratio, 1603, 0.22).
narrative_ontology:measurement(shin_tr_t1700, shinbutsu_ontological_commitment__partition_reading, theater_ratio, 1700, 0.3).
narrative_ontology:measurement(shin_tr_t1868, shinbutsu_ontological_commitment__partition_reading, theater_ratio, 1868, 0.45).
narrative_ontology:measurement(shin_tr_t1889, shinbutsu_ontological_commitment__partition_reading, theater_ratio, 1889, 0.48).
narrative_ontology:measurement(shin_tr_t1945, shinbutsu_ontological_commitment__partition_reading, theater_ratio, 1945, 0.4).
narrative_ontology:measurement(shin_tr_t2020, shinbutsu_ontological_commitment__partition_reading, theater_ratio, 2020, 0.52).

% Extraction over time
narrative_ontology:measurement(shin_be_t1603, shinbutsu_ontological_commitment__partition_reading, base_extractiveness, 1603, 0.5).
narrative_ontology:measurement(shin_be_t1700, shinbutsu_ontological_commitment__partition_reading, base_extractiveness, 1700, 0.62).
narrative_ontology:measurement(shin_be_t1868, shinbutsu_ontological_commitment__partition_reading, base_extractiveness, 1868, 0.66).
narrative_ontology:measurement(shin_be_t1889, shinbutsu_ontological_commitment__partition_reading, base_extractiveness, 1889, 0.58).
narrative_ontology:measurement(shin_be_t1945, shinbutsu_ontological_commitment__partition_reading, base_extractiveness, 1945, 0.4).
narrative_ontology:measurement(shin_be_t2020, shinbutsu_ontological_commitment__partition_reading, base_extractiveness, 2020, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(shin_su_t1603, shinbutsu_ontological_commitment__partition_reading, suppression_requirement, 1603, 0.55).
narrative_ontology:measurement(shin_su_t1700, shinbutsu_ontological_commitment__partition_reading, suppression_requirement, 1700, 0.62).
narrative_ontology:measurement(shin_su_t1868, shinbutsu_ontological_commitment__partition_reading, suppression_requirement, 1868, 0.78).
narrative_ontology:measurement(shin_su_t1889, shinbutsu_ontological_commitment__partition_reading, suppression_requirement, 1889, 0.66).
narrative_ontology:measurement(shin_su_t1945, shinbutsu_ontological_commitment__partition_reading, suppression_requirement, 1945, 0.24).
narrative_ontology:measurement(shin_su_t2020, shinbutsu_ontological_commitment__partition_reading, suppression_requirement, 2020, 0.22).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_ontological_commitment__partition_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_ontological_commitment__partition_reading, shinbutsu_ontological_commitment__syncretic_reading).
narrative_ontology:affects_constraint(shinbutsu_ontological_commitment__partition_reading, shinbutsu_ontological_commitment__incoherence_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel shinbutsu_ontological_commitment. The three readings share a referent (the standing shinbutsu arrangement) but not an epsilon: the syncretic reading describes an interpretive cosmology, the partition reading a jurisdictional division with a fee economy, and the incoherence reading an ad hoc institutional tolerance. Each has its own beneficiary structure and persistence mechanism, so each is a separate constraint linked here for contamination propagation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
