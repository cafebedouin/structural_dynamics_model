% ============================================================================
% CONSTRAINT STORY: vedic_dharmic_corpus__reformist_egalitarian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vedic_dharmic_corpus__reformist_egalitarian_reading, []).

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
 *   constraint_id: vedic_dharmic_corpus__reformist_egalitarian_reading
 *   human_readable: Constitutional-Egalitarian Interpretive Authority over the Vedic Dharmic Corpus
 *   domain: religious authority / social stratification / interpretive legitimacy
 *
 * SUMMARY:
 *   The Vedic Dharmic corpus is a contested kernel: one transmitted canon,
 *   read differently by parties who instantiate different constraints from
 *   it. This story is only the reformist egalitarian reading: caste hierarchy
 *   is historical accretion, rational critique supersedes traditional
 *   authority, and textual meaning must answer to constitutional equality.
 *   The reading operates through constitutional courts, statutory endowment
 *   administration, reformist scholarship, and Dalit egalitarian movements,
 *   and against hereditary Brahminical institutions and temple priesthoods.
 *   Its epsilon referent is the standing arrangement under contest as this
 *   reading sees it: caste-grounded interpretive authority over the corpus,
 *   now partly displaced by a constitutional-legal apparatus. Assessed by the
 *   reading's own lights that arrangement combines genuine coordination with
 *   real extraction, which is why it is claimed as tangled_rope rather than
 *   as pure reform or pure capture. The metrics are authored from what the
 *   structure descriptively does, not from the claim: moderate extraction,
 *   moderate suppression, substantial resistance, low accessibility collapse.
 *
 * KEY AGENTS:
 *   - constitutional_courts: agenda setter (institutional/arbitrage) â adjudicates equality claims against tradition and can shift doctrine without leaving
 *   - state_temple_administration: agenda setter with beneficiary position (institutional/constrained) â administers endowments, appointments, and revenue
 *   - reformist_hindu_scholars: beneficiary (organized/mobile) â produces the reading's interpretive legitimacy
 *   - dalit_egalitarian_movements: beneficiary (organized/constrained) â presses equality claims and receives recognition
 *   - caste_oppressed_households: payer (powerless/trapped) â bears the social order that reinterpretation leaves standing
 *   - orthodox_brahminical_institutions: payer (institutional/identity_locked) â loses interpretive authority, endowments, and appointment rights
 *   - hereditary_temple_priests: payer (moderate/constrained) â ritual office and income depend on the new administration and on court rulings
 *   - dalit_navayana_critics: excluded (organized/constrained) â repudiates the corpus's authority rather than reinterpreting it
 *   - women_devotees_seeking_ritual_office: excluded (moderate/constrained) â seeks entry and office, rarely seated where meaning is settled
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vedic_dharmic_corpus__reformist_egalitarian_reading, 0.45).
domain_priors:suppression_score(vedic_dharmic_corpus__reformist_egalitarian_reading, 0.55).
domain_priors:theater_ratio(vedic_dharmic_corpus__reformist_egalitarian_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vedic_dharmic_corpus__reformist_egalitarian_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__reformist_egalitarian_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__reformist_egalitarian_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vedic_dharmic_corpus__reformist_egalitarian_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__reformist_egalitarian_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vedic_dharmic_corpus__reformist_egalitarian_reading, tangled_rope).
narrative_ontology:human_readable(vedic_dharmic_corpus__reformist_egalitarian_reading, "Constitutional-Egalitarian Interpretive Authority over the Vedic Dharmic Corpus").
narrative_ontology:topic_domain(vedic_dharmic_corpus__reformist_egalitarian_reading, "religious authority / social stratification / interpretive legitimacy").

domain_priors:requires_active_enforcement(vedic_dharmic_corpus__reformist_egalitarian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vedic_dharmic_corpus__reformist_egalitarian_reading, '29047040-1287-44af-9d12-0d6f97d943d6').
narrative_ontology:cs_kernel_codification('29047040-1287-44af-9d12-0d6f97d943d6', fixed_text).
narrative_ontology:cs_authority_grounding('29047040-1287-44af-9d12-0d6f97d943d6', distributed).
narrative_ontology:cs_reading_relation('29047040-1287-44af-9d12-0d6f97d943d6', vedic_dharmic_corpus__hereditary_monopoly_reading, forecloses).
narrative_ontology:cs_reading_relation('29047040-1287-44af-9d12-0d6f97d943d6', vedic_dharmic_corpus__bhakti_devotional_reading, coexists_with).
narrative_ontology:cs_axiom('29047040-1287-44af-9d12-0d6f97d943d6', foundational, caste_hierarchy_is_historical_accretion).
narrative_ontology:cs_axiom_status(caste_hierarchy_is_historical_accretion, holdable).
narrative_ontology:cs_axiom_grounding('29047040-1287-44af-9d12-0d6f97d943d6', caste_hierarchy_is_historical_accretion, empirically_contingent).
narrative_ontology:cs_axiom('29047040-1287-44af-9d12-0d6f97d943d6', foundational, rational_critique_overrides_lineage_transmission).
narrative_ontology:cs_axiom_status(rational_critique_overrides_lineage_transmission, holdable).
narrative_ontology:cs_axiom_grounding('29047040-1287-44af-9d12-0d6f97d943d6', rational_critique_overrides_lineage_transmission, deontological).
narrative_ontology:cs_axiom('29047040-1287-44af-9d12-0d6f97d943d6', secondary, constitutional_equality_governs_textual_meaning).
narrative_ontology:cs_axiom_status(constitutional_equality_governs_textual_meaning, holdable).
narrative_ontology:cs_axiom_grounding('29047040-1287-44af-9d12-0d6f97d943d6', constitutional_equality_governs_textual_meaning, conventional).
narrative_ontology:cs_reference_frame('29047040-1287-44af-9d12-0d6f97d943d6', constitutional_equality_as_interpretive_norm).
narrative_ontology:cs_drift_state('29047040-1287-44af-9d12-0d6f97d943d6', contemporary_indian_polity, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('29047040-1287-44af-9d12-0d6f97d943d6', '').
narrative_ontology:cs_kernel_id(vedic_dharmic_corpus__reformist_egalitarian_reading, vedic_dharmic_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__reformist_egalitarian_reading, dalit_egalitarian_movements).
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__reformist_egalitarian_reading, reformist_hindu_scholars).
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__reformist_egalitarian_reading, state_temple_administration).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__reformist_egalitarian_reading, orthodox_brahminical_institutions).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__reformist_egalitarian_reading, hereditary_temple_priests).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__reformist_egalitarian_reading, caste_oppressed_households).
narrative_ontology:constraint_vindicates(vedic_dharmic_corpus__reformist_egalitarian_reading, constitutional_equality_doctrine).
narrative_ontology:constraint_vindicates(vedic_dharmic_corpus__reformist_egalitarian_reading, accretion_thesis_of_caste_formation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decides what the corpus means when equality claims collide with ritual practice: temple entry, eligibility for priesthood, state management of endowments, and the scope of religious-freedom protection. Its rulings expand or contract the reformist reading's reach, and it can shift doctrine case by case without ever leaving the arrangement. It bears none of the daily costs of the rulings it issues.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, constitutional_courts, agenda_setter,
    institutional, generational, arbitrage, national).

% Statutory endowment departments administer temple finances, staff appointments, and ritual schedules across thousands of institutions. They gain staffing authority, revenue control, and political relevance from the reformist settlement, and they cannot step outside the statutes that create them: their existence depends on continuing state authority over religious endowments.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, state_temple_administration, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(vedic_dharmic_corpus__reformist_egalitarian_reading, state_temple_administration, beneficiary).

% Do the interpretive work that makes the reformist reading authoritative: historical-critical argument that caste hierarchy is a later accretion, comparative ethics, and public advocacy for constitutional equality as an interpretive norm. They collect academic positions, media standing, and interpretive authority, and they can move between universities, courts, and civic organizations, so their stake in any single institution is limited.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, reformist_hindu_scholars, beneficiary,
    organized, generational, mobile, national).

% Press constitutional equality claims against religious institutions: temple entry, endowments for Dalit communities, appointment to ritual office, and legal remedies for caste discrimination. They gain recognition and some material access, but the reading preserves the corpus's authority, which many within these movements reject. Leaving the constitutional framework would mean giving up the only enforceable remedy available.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, dalit_egalitarian_movements, beneficiary,
    organized, generational, constrained, national).

% Live inside the social order that reinterpretation leaves standing: endogamy, hereditary occupation, residential separation, and locally enforced rules about which shrine, well, or street is open to whom. They receive the reading's recognition at a distance, through courts and statutes, while the everyday structure that allocates harm to them is largely unchanged. Exit is not available to them as households.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, caste_oppressed_households, payer,
    powerless, biographical, trapped, local).

% Mathas, assemblies, and hereditary authority bodies whose interpretive authority, endowments, and appointment rights are overridden by constitutional review and state administration. Their authority rests on lineage continuity, so leaving the corpus is not an option: their identity is its transmission. They litigate, organize, and contest each expansion of the reformist reading.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, orthodox_brahminical_institutions, payer,
    institutional, generational, identity_locked, national).

% Hold ritual office by hereditary right at particular temples. Their appointment, income, and standing now depend on endowment administration and on court rulings about eligibility for priesthood. They can litigate, accept alternative employment, or leave the profession their training fits; most have no comparable exit.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, hereditary_temple_priests, payer,
    moderate, biographical, constrained, local).

% Hold that the corpus's authority should be repudiated rather than reinterpreted, following Ambedkar's rejection of scriptural authority. They are not part of the conversation that decides what the corpus means: courts solicit their testimony rarely, and endowment bodies do not include them. Their objection is to the question's premise, and it registers as an absence.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, dalit_navayana_critics, excluded,
    organized, generational, constrained, national).

% Seek entrance and ritual office in temples whose rules exclude them on purity grounds. They gain when equality reasoning extends beyond caste, but their claims are traded against religious-freedom arguments in the same courts, and they are rarely seated where the corpus's meaning is settled.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__reformist_egalitarian_reading, women_devotees_seeking_ritual_office, excluded,
    moderate, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vedic_dharmic_corpus__reformist_egalitarian_reading, state_temple_administration).
narrative_ontology:fixing_cost_class(vedic_dharmic_corpus__reformist_egalitarian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the relation between a stratified religious tradition and a constitutional order committed to equality: it supplies courts with a legitimate way to adjudicate sacred claims, gives religious institutions a predictable interface with state administration, and gives aggrieved communities an enforceable language for claims about entry, office, and endowments.
% TRANSFER_FUNCTION: Moves interpretive authority, and the material perquisites attached to it (endowment revenue, appointment rights, ritual precedence, institutional standing), from hereditary lineages to a constitutional-legal, administrative, and reformist scholarly apparatus; a portion of the resulting legitimacy is transferred to Dalit movements as legal recognition, while the corpus's own authority is retained intact.
% ABSENT_VOICES: Dalit Navayana critics who reject the corpus's authority altogether, women devotees excluded from ritual office, and the great majority of caste-oppressed households who never reach the courts. They would object that the question being adjudicated (what does the corpus really mean?) already concedes the corpus's standing.
% DISAPPEARANCE_RATIONALE: If the reformist reading and its enforcement vanished overnight, statutory endowment administration, the constitutional case law on temple entry and priesthood, the reformist scholarly apparatus, and the legal remedies available to caste-oppressed claimants would all reorganize: endowment control would revert to hereditary institutions or devotee trusts, the case law would lose its interpretive basis, and Dalit claimants would lose their enforceable language overnight. The underlying caste structure would persist, which is why the parties dispute the extent of what would change.
% FOUNDING_PROBLEM: How can a constitutional republic that guarantees religious freedom also enforce equality against a religious tradition whose institutions carry a scripturally-saturated social hierarchy and enormous endowments?
% FOUNDING_PROBLEM_CORROBORATION: Constitutional courts and reformist scholars attest it as live, citing continuing discrimination in temple practice and appointments. Orthodox institutions contest the framing, arguing that the problem is a colonial and post-colonial legal intrusion into religious autonomy. Dalit Navayana critics attest from outside the benefiting set that the problem was mis-specified: the arrangement was never built to end caste, only to administer it differently, and it persists because its own solution keeps the corpus in authority.
narrative_ontology:disappearance_verdict(vedic_dharmic_corpus__reformist_egalitarian_reading, world_rearranges).
narrative_ontology:founding_problem_status(vedic_dharmic_corpus__reformist_egalitarian_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vedic_dharmic_corpus__reformist_egalitarian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vedic_dharmic_corpus__reformist_egalitarian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vedic_dharmic_corpus__reformist_egalitarian_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vedic_dharmic_corpus__reformist_egalitarian_reading_tests).
:- end_tests(vedic_dharmic_corpus__reformist_egalitarian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is tangled_rope because the structure satisfies both gates: there is a genuine coordination function (courts do resolve real collisions between equality claims and religious practice, and the remedies are enforceable) and there is asymmetric extraction through the same structure (endowment control, appointment authority, and interpretive legitimacy move to a new apparatus while orthodox institutions and caste-oppressed households pay). Base extractiveness is moderate (0.45) rather than high because much of what the constraint does is adjudication rather than rent collection, and because the reading's own normative content constrains the apparatus that enforces it. Suppression is 0.55: the reading is held in place by legal enforcement against religious institutions and by the background coercion of caste society, not by total control of alternatives. Accessibility collapse is low (0.35) because the sibling readings remain live and exit from the corpus is possible. Resistance is high (0.65), from orthodox institutions and from Dalit repudiators who object for opposite reasons. Theater is 0.45: constitutional rhetoric and scholarly production run ahead of delivered change, but the apparatus is not merely performative. Measurement time points are integers on one shared grid: 0 corresponds to 1950 (constitutional order in force), 75 to 2025. The series show extraction and theater rising as the apparatus institutionalized, and suppression requirement declining as enforcement shifted from statutory mandate to litigant-driven adjudication.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. From the constitutional court's seat the arrangement is a hard-won coordination framework that lets a plural society adjudicate sacred claims without either abolishing religion or endorsing hierarchy. From caste-oppressed households' seat the same structure is mostly cost: it converts their grievance into legitimacy for the corpus and changes what is said about caste rather than what caste does. From orthodox institutions' seat it is an expropriation of inherited authority and property. From the state administration's seat it is both a public duty and a source of institutional power. The engine computes these divergences from power, exit, and role; the claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the beneficiary end: Dalit egalitarian movements (organized, constrained) receive recognition and some access; reformist scholars (organized, mobile) receive interpretive standing; the state administration (institutional, constrained) receives material control. Victims sit toward the target end: orthodox institutions (institutional, identity-locked) lose authority and endowments; hereditary priests (moderate, constrained) lose office and income; caste-oppressed households (powerless, trapped) bear the unchanged social order. The last seat is the important asymmetry: the agent with the least power and the fewest exits sits nearest the full-target end even though the reading names them as its intended beneficiary, because the reading's operation preserves the structure that allocates harm to them. Excluded seats (Navayana critics, women devotees) are not in the conversation that determines the corpus's meaning, so their objection does not enter the derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live, so the mandate is not globally atrophied: discrimination in temple practice, appointment, and endowment allocation remains an ongoing problem the apparatus still addresses. A piton reading would be tempting if the apparatus had become pure performance, but two facts cut against it: an identifiable set of beneficiaries actively maintains it (the administration and the reformist scholarly apparatus), and an identifiable set of payers actively contests it (orthodox institutions litigate every expansion). Mandatrophy here is local rather than global: the endowment-administration component may have outlived its reform function while the adjudicative component remains live. The omega on state administration is where that question is parked.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_vedic_dharmic_corpus,
    'This constraint is the reformist_egalitarian_reading of the vedic_dharmic_corpus kernel: textual meaning must answer to constitutional equality, caste hierarchy is historical accretion, rational critique supersedes traditional authority. Where is the disagreement with the sibling readings located structurally?',
    'Compare against hereditary_monopoly_reading (authority located in birth-lineage transmission of the corpus; varna divinely ordained and textually prescribed) and bhakti_devotional_reading (authority located in sincere devotion that bypasses caste requirements). The readings share a canon and differ on the authority-bearer: lineage, devotional sincerity, or rational-egalitarian critique.',
    'If the reformist reading is a faithful reading of the kernel, the extraction is institutional (a caste-grounded interpretive monopoly) and the beneficiary structure inverts toward Dalit movements. If the hereditary reading is correct, this reading''s measured extraction falls on orthodox communities without a compensating coordination gain, and the constraint''s classification moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_vedic_dharmic_corpus, conceptual, 'One reading of the vedic_dharmic_corpus kernel; siblings locate interpretive authority in birth-lineage or devotion rather than rational-egalitarian critique.').

omega_variable(
    accretion_versus_prescription,
    'Is caste hierarchy in the corpus a historical accretion (as this reading holds) or a textual prescription (as the hereditary reading holds)?',
    'Philological stratification of the corpus, study of varna and jati terminology across layers, and comparison with the Dharmashastra tradition that codified hereditary rules.',
    'If accretion, the reformist reading is a faithful reading and the extraction belongs to the institutions that froze the accretion. If prescription, the reformist reading legitimates the corpus by misreading it, and its extraction from caste-oppressed households rises sharply.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(accretion_versus_prescription, empirical, 'Whether caste hierarchy is a later accretion onto an egalitarian core or a textual prescription.').

omega_variable(
    recognition_without_redistribution,
    'What has this reading delivered materially to caste-oppressed households, as distinct from the legal recognition it has delivered to their movements?',
    'Endowment allocation data, counts of non-Brahmin ritual appointments, temple entry compliance records, and household-level measures of caste-segregated residence and occupation.',
    'If delivery is minimal, the beneficiary structure is largely nominal and the dominant fact is the cost borne by powerless, trapped households, which would raise effective extraction at that seat toward the maximum.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recognition_without_redistribution, empirical, 'Whether the reading''s gains to Dalit movements are matched by material gains to households.').

omega_variable(
    state_administration_reform_or_rent,
    'Is statutory endowment administration an instrument of reform or a separate extraction from devotees generally?',
    'Comparison of temple services, finances, and staffing under state administration versus community or trust administration.',
    'If the administration is mainly a rent-collecting apparatus, the state seat is a second extractor rather than a beneficiary, and gain_flow should be read as capture rather than as reform''s operating cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(state_administration_reform_or_rent, preference, 'Whether state control of temple endowments serves the reformist reading or extracts on its own account.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vedic_dharmic_corpus__reformist_egalitarian_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vedi_tr_t0, vedic_dharmic_corpus__reformist_egalitarian_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(vedi_tr_t15, vedic_dharmic_corpus__reformist_egalitarian_reading, theater_ratio, 15, 0.31).
narrative_ontology:measurement(vedi_tr_t30, vedic_dharmic_corpus__reformist_egalitarian_reading, theater_ratio, 30, 0.35).
narrative_ontology:measurement(vedi_tr_t45, vedic_dharmic_corpus__reformist_egalitarian_reading, theater_ratio, 45, 0.39).
narrative_ontology:measurement(vedi_tr_t60, vedic_dharmic_corpus__reformist_egalitarian_reading, theater_ratio, 60, 0.42).
narrative_ontology:measurement(vedi_tr_t75, vedic_dharmic_corpus__reformist_egalitarian_reading, theater_ratio, 75, 0.45).

% Extraction over time
narrative_ontology:measurement(vedi_be_t0, vedic_dharmic_corpus__reformist_egalitarian_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(vedi_be_t15, vedic_dharmic_corpus__reformist_egalitarian_reading, base_extractiveness, 15, 0.35).
narrative_ontology:measurement(vedi_be_t30, vedic_dharmic_corpus__reformist_egalitarian_reading, base_extractiveness, 30, 0.38).
narrative_ontology:measurement(vedi_be_t45, vedic_dharmic_corpus__reformist_egalitarian_reading, base_extractiveness, 45, 0.41).
narrative_ontology:measurement(vedi_be_t60, vedic_dharmic_corpus__reformist_egalitarian_reading, base_extractiveness, 60, 0.43).
narrative_ontology:measurement(vedi_be_t75, vedic_dharmic_corpus__reformist_egalitarian_reading, base_extractiveness, 75, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(vedi_su_t0, vedic_dharmic_corpus__reformist_egalitarian_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(vedi_su_t15, vedic_dharmic_corpus__reformist_egalitarian_reading, suppression_requirement, 15, 0.62).
narrative_ontology:measurement(vedi_su_t30, vedic_dharmic_corpus__reformist_egalitarian_reading, suppression_requirement, 30, 0.63).
narrative_ontology:measurement(vedi_su_t45, vedic_dharmic_corpus__reformist_egalitarian_reading, suppression_requirement, 45, 0.61).
narrative_ontology:measurement(vedi_su_t60, vedic_dharmic_corpus__reformist_egalitarian_reading, suppression_requirement, 60, 0.58).
narrative_ontology:measurement(vedi_su_t75, vedic_dharmic_corpus__reformist_egalitarian_reading, suppression_requirement, 75, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vedic_dharmic_corpus__reformist_egalitarian_reading, identity_coordination).
narrative_ontology:affects_constraint(vedic_dharmic_corpus__reformist_egalitarian_reading, vedic_dharmic_corpus__hereditary_monopoly_reading).
narrative_ontology:affects_constraint(vedic_dharmic_corpus__reformist_egalitarian_reading, vedic_dharmic_corpus__bhakti_devotional_reading).

% DUAL FORMULATION NOTE:
% The vedic_dharmic_corpus kernel decomposes into three readings that share a textual canon but locate interpretive authority differently: hereditary_monopoly (birth-lineage), bhakti_devotional (sincere devotion), reformist_egalitarian (rational critique answerable to constitutional equality). They are separate constraints because their epsilon values, beneficiary structures, and enforcement mechanisms differ by a wide margin: the hereditary and bhakti readings are sustained by communities of practitioners, while the reformist reading is sustained by courts and statutory administration. This reading affects its siblings by changing the legitimacy conditions under which they operate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
