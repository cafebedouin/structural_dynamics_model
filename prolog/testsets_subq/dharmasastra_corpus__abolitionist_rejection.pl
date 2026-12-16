% ============================================================================
% CONSTRAINT STORY: dharmasastra_corpus__abolitionist_rejection
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dharmasastra_corpus__abolitionist_rejection, []).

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
 *   constraint_id: dharmasastra_corpus__abolitionist_rejection
 *   human_readable: Dharmasastra Normative Authority over Hindu Social Life
 *   domain: religious/legal/social
 *
 * SUMMARY:
 *   This is the abolitionist reading of the Dharmasastra kernel: the corpus's
 *   authority over Hindu life is examined as a standing arrangement rather
 *   than as a legitimate normative tradition. The arrangement was never one
 *   lawgiver's code. It is a transregional commentarial tradition --
 *   dharmasutras, smrtis, nibandhas -- that colonial courts converted into
 *   enforceable Hindu law, that hereditary specialists continued to
 *   administer, and that survives today in religious personal law, temple and
 *   life-cycle ritual, and caste custom. The reading's claim is that the
 *   corpus's coordination work (valid marriage, succession, ritual calendar,
 *   dispute settlement) was inseparable from a hierarchy assigning hereditary
 *   pollution and servitude; on that claim no legitimate authority remains
 *   and the remedy is abandonment rather than reinterpretation. The epsilon
 *   referent is the standing arrangement under contest, assessed by this
 *   reading's own lights, not the arrangement the reading would put in its
 *   place. This constraint is one of three declared readings of the same
 *   kernel (with orthodox_literalist and reformist_contextual); they are
 *   separate stories linked by network.affects_constraints, never
 *   perspectives folded into one another.
 *
 * KEY AGENTS:
 *   - dharmasastra_interpretive_elite: primary administrator (institutional/arbitrage) -- holds interpretive authority and the gate on any change
 *   - caste_privileged_households: primary beneficiary (powerful/mobile) -- collects the material and status returns without administering
 *   - dalit_communities: primary target (powerless/constrained) -- bears the heaviest costs, partial exits only
 *   - shudra_servile_laborers: target (powerless/trapped) -- bound by hereditary service obligations
 *   - women_subject_to_dharmasastra: target (powerless/constrained) -- governed by household and personal-law codes
 *   - hindu_personal_law_courts: secondary administrator (institutional/constrained) -- applies the surviving legal framework
 *   - constitutional_equality_regime: counter-authority and co-administrator (institutional/constrained) -- bans caste discrimination while protecting religious personal law
 *   - anti_caste_abolitionists: excluded voice (organized/constrained) -- argues for wholesale abandonment, bears costs for it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dharmasastra_corpus__abolitionist_rejection, 0.74).
domain_priors:suppression_score(dharmasastra_corpus__abolitionist_rejection, 0.68).
domain_priors:theater_ratio(dharmasastra_corpus__abolitionist_rejection, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dharmasastra_corpus__abolitionist_rejection, extractiveness, 0.74).
narrative_ontology:constraint_metric(dharmasastra_corpus__abolitionist_rejection, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dharmasastra_corpus__abolitionist_rejection, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dharmasastra_corpus__abolitionist_rejection, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(dharmasastra_corpus__abolitionist_rejection, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dharmasastra_corpus__abolitionist_rejection, snare).
narrative_ontology:human_readable(dharmasastra_corpus__abolitionist_rejection, "Dharmasastra Normative Authority over Hindu Social Life").
narrative_ontology:topic_domain(dharmasastra_corpus__abolitionist_rejection, "religious/legal/social").

domain_priors:requires_active_enforcement(dharmasastra_corpus__abolitionist_rejection).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dharmasastra_corpus__abolitionist_rejection, '2d4081f4-0a7c-4371-b7fc-9ac69503a27d').
narrative_ontology:cs_kernel_codification('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', fixed_text).
narrative_ontology:cs_authority_grounding('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', lineage).
narrative_ontology:cs_interpretation_layer_present('2d4081f4-0a7c-4371-b7fc-9ac69503a27d').
narrative_ontology:cs_reading_relation('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', dharmasastra_corpus__orthodox_literalist, forecloses).
narrative_ontology:cs_reading_relation('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', dharmasastra_corpus__reformist_contextual, coexists_with).
narrative_ontology:cs_axiom('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', foundational, caste_hierarchy_categorically_illegitimate).
narrative_ontology:cs_axiom_status(caste_hierarchy_categorically_illegitimate, holdable).
narrative_ontology:cs_axiom_grounding('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', caste_hierarchy_categorically_illegitimate, deontological).
narrative_ontology:cs_axiom('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', secondary, reinterpretation_preserves_extractive_structure).
narrative_ontology:cs_axiom_status(reinterpretation_preserves_extractive_structure, holdable).
narrative_ontology:cs_axiom_grounding('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', reinterpretation_preserves_extractive_structure, empirically_contingent).
narrative_ontology:cs_reference_frame('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', varnashrama_authority_claim).
narrative_ontology:cs_drift_state('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', contemporary_constitutional_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('2d4081f4-0a7c-4371-b7fc-9ac69503a27d', '').
narrative_ontology:cs_kernel_id(dharmasastra_corpus__abolitionist_rejection, dharmasastra_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dharmasastra_corpus__abolitionist_rejection, dharmasastra_interpretive_elite).
narrative_ontology:constraint_beneficiary(dharmasastra_corpus__abolitionist_rejection, caste_privileged_households).
narrative_ontology:constraint_victim(dharmasastra_corpus__abolitionist_rejection, dalit_communities).
narrative_ontology:constraint_victim(dharmasastra_corpus__abolitionist_rejection, shudra_servile_laborers).
narrative_ontology:constraint_victim(dharmasastra_corpus__abolitionist_rejection, women_subject_to_dharmasastra).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(dharmasastra_corpus__abolitionist_rejection, anti_caste_abolitionists).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Scholar-priest lineages and their institutional successors in mathas, temple bodies, and personal-law advocacy hold the authority to say what the corpus means and to adjudicate disputes by it. They can shift interpretation when pressed, so they can absorb reform demands without giving up the authority to interpret. Their standing depends on the corpus remaining authoritative, and they are the gate any change to it must pass through.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, dharmasastra_interpretive_elite, agenda_setter,
    institutional, generational, arbitrage, continental).

% Upper-caste landholding, merchant, and professional households collect the returns of the order: inherited land and labor access, marriage-market advantage, and the presumption of ritual purity. They do not administer the system; they receive from it. Their position is portable across occupations, regions, and modern institutions, so nothing they do requires them to defend the order explicitly, though many do.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, caste_privileged_households, beneficiary,
    powerful, generational, mobile, national).

% Ascribed as polluting at birth, they bear segregated housing, barred wells and temples, hereditary sanitation and leather work, and violence for breaching caste expectations. Conversion, migration, education, and constitutional remedy are real but partial exits: changing religion or city does not change the ascription recorded in marriage, housing, and hiring. They carry the heaviest share of the order's costs.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, dalit_communities, payer,
    powerless, generational, constrained, regional).

% Artisan and agricultural service castes are tied to hereditary occupations and to patron households by obligations framed as dharma, receiving grain and protection in exchange for labor priced by status rather than need. Exit is limited by landlessness, debt, and the fact that leaving the village means abandoning the network that feeds them.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, shudra_servile_laborers, payer,
    powerless, generational, trapped, regional).

% Women of every caste are governed by household codes on marriage, guardianship, sexual conduct, widowhood, and inheritance, and the burden falls hardest on those whose caste status already deprives them of protection. Their costs are paid in imposed marriage, restricted property rights, and the ritual penalties attached to widowhood. Urban employment and statutory reform provide some exit, but the codes remain embedded in personal law.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, women_subject_to_dharmasastra, payer,
    powerless, generational, constrained, national).

% Statutory and customary personal-law courts apply marriage, succession, and adoption rules descending from the corpus for Hindu communities, while also enforcing a constitutional ban on caste discrimination. They are constrained by statute, precedent, and religious-freedom doctrine: they cannot simply abolish the framework they administer. Their dockets are where dharmic norm and constitutional norm meet in daily practice.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, hindu_personal_law_courts, agenda_setter,
    institutional, generational, constrained, national).

% The constitutional order of courts, legislature, and commissions bans caste discrimination, abolishes untouchability, and mandates affirmative action, while also protecting religious denominations' control of their own affairs. It is the seat that could formally abolish the remaining dharmic personal-law authority, and it has not: dependence on observant majorities and the religious-freedom settlement make that abolition costly.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, constitutional_equality_regime, agenda_setter,
    institutional, generational, constrained, national).

% Dalit and anti-caste movements (Ambedkarite organizations, Periyarite and Iyothee Thass traditions, Dalit Panthers, Bahujan federations, feminist critics) hold that the corpus has no legitimate authority and should be abandoned wholesale. They bear costs for saying so -- boycotts, violence, ridicule -- and while they are now voters and litigants, no seat inside the authority structure concedes that abandonment is a valid interpretive position; only reform is admitted.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__abolitionist_rejection, anti_caste_abolitionists, excluded,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dharmasastra_corpus__abolitionist_rejection, anti_caste_abolitionists, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dharmasastra_corpus__abolitionist_rejection, caste_privileged_households).
narrative_ontology:fixing_cost_class(dharmasastra_corpus__abolitionist_rejection, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared normative order for a society without a penetrating state: rules for valid marriage and inheritance, life-cycle ritual, purity and commensality, occupational allocation, and dispute settlement, so that households and villages could transact and adjudicate without solving each problem from scratch.
% TRANSFER_FUNCTION: Moves labor, land and surplus, sexual and reproductive service, ritual status, and interpretive authority from lower-status and female agents to upper-caste households and to the scholar-priest lineages that adjudicate the rules; pollution is assigned downward and precedence upward.
% ABSENT_VOICES: Dalit communities (often barred from learning the text at all), women, and servile labor castes would object if seated in the interpretive conversation; their objections survive in Bhakti, Sikh, Lingayat, and anti-caste traditions and now in constitutional arenas, but they remain outside the seats that interpret the corpus. Orthodox observers are not absent -- they are the custodians of the conversation.
% DISAPPEARANCE_RATIONALE: Hindu personal law, life-cycle ritual, temple administration, and inheritance practice all reference the corpus's authority; if it vanished overnight, courts would have to reconstruct marriage and succession rules, ritual specialists would lose their basis of authority, and caste precedence would lose its most comprehensive legitimating framework. Caste as a lived structure would not vanish with the text -- it persists among communities that abandoned the corpus's ritual authority -- which is why this reading insists on dismantling the hierarchy and not only the text.
% FOUNDING_PROBLEM: How to maintain social and cosmic order in a vast, plural, agrarian society without a penetrating state: authoritative norms for marriage, inheritance, purity, ritual, occupation, and dispute resolution, and a status order assigning everyone a place.
% FOUNDING_PROBLEM_CORROBORATION: The corpus's custodians attest that the problem is live (that dharma remains the ground of order). Historians of South Asian law outside the beneficiary set attest that the corpus was one Brahmanical norm-producing tradition among several, not a consensual society-wide code. Ambedkarite and feminist scholarship attest that the status order was itself the problem. The constitutional order attests that an equality problem has superseded it. No party outside the benefiting set attests that the varna order remains legitimate.
narrative_ontology:disappearance_verdict(dharmasastra_corpus__abolitionist_rejection, world_rearranges).
narrative_ontology:founding_problem_status(dharmasastra_corpus__abolitionist_rejection, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dharmasastra_corpus__abolitionist_rejection, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dharmasastra_corpus__abolitionist_rejection, 'none', 1).
narrative_ontology:epsilon_provenance(dharmasastra_corpus__abolitionist_rejection, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dharmasastra_corpus__abolitionist_rejection_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dharmasastra_corpus__abolitionist_rejection, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dharmasastra_corpus__abolitionist_rejection_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.74 at interval end) because the corpus allocates obligations, occupational roles, and marital and property rights by hereditary status, and the surplus and service it moves from lower-status and female agents are not repaid as a service to those agents. Suppression is high (0.68): the order has been enforced by social boycott, violence, and historically by courts applying the texts, and it is still enforced by caste bodies and vigilante action. Theater is moderately high (0.55): as the state absorbed most legal functions, maintenance of textual authority became proportionally more display -- commentary, ritual, ceremonial defense of personal law -- while substantive coordination migrated to statute. Accessibility collapse (0.6) is moderate because exits existed and exist: Buddhist, Jain, Sikh, Lingayat, and Bhakti movements, conversion, urban migration, and constitutional secular law. Resistance (0.6) is substantial because those exits were fought for continuously. The claimed type comes from this reading's seat: it holds that the coordination story is cover for a status order and that no authority remains. The metrics are authored independently; if the engine computes a hybrid type from the beneficiary and victim structure, that divergence is the measurement the corpus exists to take, not an error to reconcile. Temporal series share one grid (1950-2025, every fifteen years) so no metric is sampled against another's missing rows; suppression_requirement is authored because this story tracks enforcement capacity, which passed from caste bodies to the state, was legally curtailed, and has partially reasserted. The pattern is monotone-with-plateau, not cyclical, so no intermittent-reinforcement reading is claimed.
 *
 * PERSPECTIVAL GAP:
 *   From the interpretive elite's seat the corpus is a sustaining tradition that gives life its form and provides real adjudication; the same rules look like an enforced status order from a Dalit or Shudra seat, where obligations are inherited and the interpretive voice is barred. Women encounter the codes through household and personal-law administration rather than public commentary. The personal-law courts see a legal inheritance they are forbidden to discard wholesale, while the constitutional order sees itself as counter-authority to the corpus and is simultaneously its administrator. The engine computes these seats separately from the declared structural data; this reading does not decide what a seat perceives.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries -- the interpretive elite and caste-privileged households -- are the agents the arrangement subsidizes, so their directionality sits near the beneficiary end; privileged households are mobile and thus nearest to it, while the elite's arbitrage option (reinterpretation) keeps it low as well. Declared victims -- Dalit communities, servile Shudra laborers, and women under the household codes -- are the agents the arrangement costs, so their directionality sits near the target end; Dalits are constrained rather than fully trapped (conversion and migration are partial exits), which keeps them high but not at the ceiling, and servile laborers, with fewer exits, sit closer still. The courts and constitutional order are declared neither beneficiaries nor victims, so the canonical fallback applies to their power atoms. Anti-caste abolitionists bear costs but are not the arrangement's targets as a group. No directionality override is authored: the derivation from declared structure is more faithful here than a hand-set number.
 *
 * MANDATROPHY ANALYSIS:
 *   The corpus's founding legal function has largely migrated to the state: varna-specific adjudication is gone, personal law is statutory, and ritual authority is voluntaristic. An inertial remnant with no one profiting would be a piton. That is not what the structural data show: concentrated beneficiaries defend personal law and ritual precedence, marriage-market rents persist, and enforcement is still supplied. The classification therefore keeps the story on the extraction side rather than letting a 'it is just tradition' framing naturalize it, while the declared coordination type (identity_coordination) records the genuine membership-maintenance function the corpus performed. The rival framings are excluded by the declared data, not by assertion: a natural-law claim is contradicted by the beneficiary structure and the continuous resistance, a pure-coordination claim by the asymmetric victim set, and a mere-inertia claim by the active defense. The reformist alternative would be viable only if the coordination core were separable from the hierarchy -- the separability omega. The fixing-cost judgment is prohibitive: repeated reform attempts (the Hindu Code Bill being the clearest) were defeated or diluted, and the beneficiaries are numerous, organized, and constitutionally protected in religious freedom, so the cost of wholesale abolition exceeds what the seats that could fix it are willing to bear, even though the benefit to the paying side is large.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_decomposition,
    'This constraint is one reading (abolitionist_rejection) of the dharmasastra_corpus kernel; how would the sibling readings (orthodox_literalist, reformist_contextual) change the structural profile?',
    'Cross-reading comparison across the constraint family: the same texts, but different authority claims, victim sets, and beneficiary structures. The orthodox reading retains the corpus''s authority; the reformist reading separates an ethical core from time-bound prescriptions and lowers effective extraction without abandoning the kernel.',
    'If the reformist separation is structurally possible, this reading''s extraction estimate over the whole corpus is too high and a hybrid classification is warranted; if the corpus''s authority cannot be separated from the hierarchy, the abolitionist estimate holds and the sibling readings are variations on retaining an extractive structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_decomposition, conceptual, 'Committer-axis under-determination across the three declared readings of the dharmasastra_corpus kernel.').

omega_variable(
    coordination_extraction_separability,
    'Is there a coordination core in the Dharmasastra tradition (marriage validity, succession, dispute settlement, life-cycle ritual) that could survive wholesale abandonment of the caste hierarchy, or is the hierarchy constitutive of that coordination?',
    'Comparison of jurisdictions and communities that replaced dharmic personal law with secular or uniform civil codes (for example Goa''s civil code and users of the Special Marriage Act) and measurement of whether the coordination functions are served without the status order.',
    'If separable, the arrangement is a hybrid of coordination and extraction and the reformist reading gains support; if inseparable, the extraction is the coordination and the abolitionist reading is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the corpus''s coordination functions can be cleanly separated from its hierarchical order.').

omega_variable(
    victim_set_persistence_after_abolition,
    'Would abandoning the corpus eliminate the victim set, or would caste hierarchy persist under other normative backing (electoral, economic, endogamous)?',
    'Evidence from communities that abandoned the corpus''s ritual authority (converts to Buddhism, Islam, Christianity, Sikhism) and from endogamy rates: discrimination persists across religious boundaries, so the text is one support among several.',
    'If the hierarchy survives without the corpus, this constraint''s abolition removes one authority but not the victim relation, and the reading''s expected structural delta (victim set eliminated by dismantling the hierarchy) needs the caste order itself modeled as a separate constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_persistence_after_abolition, empirical, 'Whether textual abolition removes the victim relation or only one of its supports.').

omega_variable(
    varna_order_naturalness,
    'Is the varna order a natural feature of stratified social organization that any normative system would reproduce, or a constructed hierarchy maintained by identifiable beneficiaries?',
    'Cross-cultural comparison of hereditary status systems and their persistence where the legitimating text is absent; examination of whether beneficiaries actively maintain the order or merely receive from it passively.',
    'If natural, the corpus is closer to a feature of social organization and the victim set belongs to the underlying order rather than to the text; if constructed, the corpus is the legitimating instrument of an extractive arrangement and abandonment is the coherent remedy.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(varna_order_naturalness, conceptual, 'Naturalness of the varna hierarchy versus its construction and maintenance by beneficiaries.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dharmasastra_corpus__abolitionist_rejection, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dhar_tr_t0, dharmasastra_corpus__abolitionist_rejection, theater_ratio, 0, 0.25).
narrative_ontology:measurement_basis(dhar_tr_t0, observed).
narrative_ontology:measurement(dhar_tr_t15, dharmasastra_corpus__abolitionist_rejection, theater_ratio, 15, 0.32).
narrative_ontology:measurement_basis(dhar_tr_t15, observed).
narrative_ontology:measurement(dhar_tr_t30, dharmasastra_corpus__abolitionist_rejection, theater_ratio, 30, 0.4).
narrative_ontology:measurement_basis(dhar_tr_t30, observed).
narrative_ontology:measurement(dhar_tr_t45, dharmasastra_corpus__abolitionist_rejection, theater_ratio, 45, 0.47).
narrative_ontology:measurement_basis(dhar_tr_t45, observed).
narrative_ontology:measurement(dhar_tr_t60, dharmasastra_corpus__abolitionist_rejection, theater_ratio, 60, 0.52).
narrative_ontology:measurement_basis(dhar_tr_t60, observed).
narrative_ontology:measurement(dhar_tr_t75, dharmasastra_corpus__abolitionist_rejection, theater_ratio, 75, 0.55).
narrative_ontology:measurement_basis(dhar_tr_t75, observed).

% Extraction over time
narrative_ontology:measurement(dhar_be_t0, dharmasastra_corpus__abolitionist_rejection, base_extractiveness, 0, 0.82).
narrative_ontology:measurement_basis(dhar_be_t0, observed).
narrative_ontology:measurement(dhar_be_t15, dharmasastra_corpus__abolitionist_rejection, base_extractiveness, 15, 0.8).
narrative_ontology:measurement_basis(dhar_be_t15, observed).
narrative_ontology:measurement(dhar_be_t30, dharmasastra_corpus__abolitionist_rejection, base_extractiveness, 30, 0.77).
narrative_ontology:measurement_basis(dhar_be_t30, observed).
narrative_ontology:measurement(dhar_be_t45, dharmasastra_corpus__abolitionist_rejection, base_extractiveness, 45, 0.74).
narrative_ontology:measurement_basis(dhar_be_t45, observed).
narrative_ontology:measurement(dhar_be_t60, dharmasastra_corpus__abolitionist_rejection, base_extractiveness, 60, 0.73).
narrative_ontology:measurement_basis(dhar_be_t60, observed).
narrative_ontology:measurement(dhar_be_t75, dharmasastra_corpus__abolitionist_rejection, base_extractiveness, 75, 0.74).
narrative_ontology:measurement_basis(dhar_be_t75, observed).

% Suppression requirement over time
narrative_ontology:measurement(dhar_su_t0, dharmasastra_corpus__abolitionist_rejection, suppression_requirement, 0, 0.85).
narrative_ontology:measurement_basis(dhar_su_t0, observed).
narrative_ontology:measurement(dhar_su_t15, dharmasastra_corpus__abolitionist_rejection, suppression_requirement, 15, 0.78).
narrative_ontology:measurement_basis(dhar_su_t15, observed).
narrative_ontology:measurement(dhar_su_t30, dharmasastra_corpus__abolitionist_rejection, suppression_requirement, 30, 0.68).
narrative_ontology:measurement_basis(dhar_su_t30, observed).
narrative_ontology:measurement(dhar_su_t45, dharmasastra_corpus__abolitionist_rejection, suppression_requirement, 45, 0.62).
narrative_ontology:measurement_basis(dhar_su_t45, observed).
narrative_ontology:measurement(dhar_su_t60, dharmasastra_corpus__abolitionist_rejection, suppression_requirement, 60, 0.63).
narrative_ontology:measurement_basis(dhar_su_t60, observed).
narrative_ontology:measurement(dhar_su_t75, dharmasastra_corpus__abolitionist_rejection, suppression_requirement, 75, 0.68).
narrative_ontology:measurement_basis(dhar_su_t75, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dharmasastra_corpus__abolitionist_rejection, identity_coordination).
narrative_ontology:affects_constraint(dharmasastra_corpus__abolitionist_rejection, dharmasastra_corpus__orthodox_literalist).
narrative_ontology:affects_constraint(dharmasastra_corpus__abolitionist_rejection, dharmasastra_corpus__reformist_contextual).

% DUAL FORMULATION NOTE:
% The dharmasastra_corpus kernel decomposes into three readings (abolitionist_rejection, orthodox_literalist, reformist_contextual), each a separate constraint with its own epsilon and stakeholder structure. They share the kernel but not the classification; this note appears in all family members so the decomposition is legible from any one of them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
