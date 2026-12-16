% ============================================================================
% CONSTRAINT STORY: usul_al_fiqh_method__hanbali_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_usul_al_fiqh_method__hanbali_reading, []).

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
 *   constraint_id: usul_al_fiqh_method__hanbali_reading
 *   human_readable: Hanbali Usul al-Fiqh: Textual Restriction, Minimal Qiyas, and Sadd al-Dhara'i
 *   domain: religious/legal/epistemological
 *
 * SUMMARY:
 *   Usul al-fiqh is the methodology by which Islamic law is derived from its
 *   sources. The Hanbali reading, rooted in Ahmad ibn Hanbal's hadith-party
 *   milieu, systematized by Ibn Qudama, Ibn Taymiyya and Ibn al-Qayyim, and
 *   institutionalized in the modern period through the Najdi-Wahhabi
 *   alliance, holds textual sources to be maximally restrictive: qiyas is
 *   confined to cases of clear textual silence, a weak hadith is preferred to
 *   an analogy, and sadd al-dhara'i blocks permissible means that lead to
 *   prohibited ends, so innovation is closed off rather than argued.
 *   Structurally this is a legal-interpretive authority system whose declared
 *   fidelity to text is the coordination story and whose foreclosure of
 *   rationalist and customary legal development is the extraction. The claim
 *   is tangled rope; the metrics are authored independently of the claim and
 *   of any predicted engine output.
 *
 * KEY AGENTS:
 *   - hanbali_ulema_establishment: agenda setter (organized/identity_locked) â administers the method and holds the interpretive monopoly
 *   - ahl_al_hadith_scholars: beneficiary (organized/mobile) â authentication work becomes legally load-bearing
 *   - state_patron_of_textualism: beneficiary (institutional/mobile) â funds the institutions and borrows legitimacy
 *   - ahl_al_ray_rationalists: payer (moderate/constrained) â reason-based argument confined to silence or relabeled
 *   - mutazila_theologians: payer (moderate/constrained) â theological rationalism classified as innovation
 *   - customary_practice_communities: payer (powerless/trapped) â custom not admitted as an independent source
 *   - sufi_ritual_practitioners: payer (organized/constrained) â devotions classified as unauthorized innovation
 *   - lay_muslims_muqallidun: payer with beneficiary secondary role (powerless/trapped) â receive determinacy, bear obligation
 *   - women_subject_to_textual_rulings: payer (powerless/trapped) â claims constrained by report-over-analogy
 *   - comparative_legal_historians: observer (analytical/analytical) â reconstruct the declaration/practice gap
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(usul_al_fiqh_method__hanbali_reading, 0.62).
domain_priors:suppression_score(usul_al_fiqh_method__hanbali_reading, 0.68).
domain_priors:theater_ratio(usul_al_fiqh_method__hanbali_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanbali_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanbali_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanbali_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanbali_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanbali_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(usul_al_fiqh_method__hanbali_reading, tangled_rope).
narrative_ontology:human_readable(usul_al_fiqh_method__hanbali_reading, "Hanbali Usul al-Fiqh: Textual Restriction, Minimal Qiyas, and Sadd al-Dhara'i").
narrative_ontology:topic_domain(usul_al_fiqh_method__hanbali_reading, "religious/legal/epistemological").

domain_priors:requires_active_enforcement(usul_al_fiqh_method__hanbali_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(usul_al_fiqh_method__hanbali_reading, '601cec74-cede-4d6f-b990-6060ebdaed7d').
narrative_ontology:cs_kernel_codification('601cec74-cede-4d6f-b990-6060ebdaed7d', fixed_text).
narrative_ontology:cs_authority_grounding('601cec74-cede-4d6f-b990-6060ebdaed7d', lineage).
narrative_ontology:cs_interpretation_layer_present('601cec74-cede-4d6f-b990-6060ebdaed7d').
narrative_ontology:cs_reading_relation('601cec74-cede-4d6f-b990-6060ebdaed7d', usul_al_fiqh_method__hanafi_reading, forecloses).
narrative_ontology:cs_reading_relation('601cec74-cede-4d6f-b990-6060ebdaed7d', usul_al_fiqh_method__maliki_reading, coexists_with).
narrative_ontology:cs_reading_relation('601cec74-cede-4d6f-b990-6060ebdaed7d', usul_al_fiqh_method__shafii_reading, influences).
narrative_ontology:cs_axiom('601cec74-cede-4d6f-b990-6060ebdaed7d', foundational, qiyas_confined_to_textual_silence).
narrative_ontology:cs_axiom_status(qiyas_confined_to_textual_silence, holdable).
narrative_ontology:cs_axiom_grounding('601cec74-cede-4d6f-b990-6060ebdaed7d', qiyas_confined_to_textual_silence, theological).
narrative_ontology:cs_axiom('601cec74-cede-4d6f-b990-6060ebdaed7d', foundational, weak_report_outranks_analogy).
narrative_ontology:cs_axiom_status(weak_report_outranks_analogy, holdable).
narrative_ontology:cs_axiom_grounding('601cec74-cede-4d6f-b990-6060ebdaed7d', weak_report_outranks_analogy, empirically_contingent).
narrative_ontology:cs_reference_frame('601cec74-cede-4d6f-b990-6060ebdaed7d', nass_primacy_over_ray).
narrative_ontology:cs_drift_state('601cec74-cede-4d6f-b990-6060ebdaed7d', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('601cec74-cede-4d6f-b990-6060ebdaed7d', '').
narrative_ontology:cs_kernel_id(usul_al_fiqh_method__hanbali_reading, usul_al_fiqh_method).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__hanbali_reading, hanbali_ulema_establishment).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__hanbali_reading, ahl_al_hadith_scholars).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__hanbali_reading, state_patron_of_textualism).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanbali_reading, ahl_al_ray_rationalists).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanbali_reading, mutazila_theologians).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanbali_reading, customary_practice_communities).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanbali_reading, sufi_ritual_practitioners).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanbali_reading, women_subject_to_textual_rulings).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__hanbali_reading, lay_muslims_muqallidun).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanbali_reading, lay_muslims_muqallidun).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and transmits the method: trains jurists in the source hierarchy, issues fatwas that apply it, and certifies who may interpret. Its standing rests on being an authorized reader of the corpus, so leaving the method means leaving the position it confers. In the modern period it sits inside state institutions (fatwa councils, universities, sharia faculties) whose budgets and appointments it depends on, while presenting itself as the guardian of textual fidelity against accretion.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, hanbali_ulema_establishment, agenda_setter,
    organized, generational, identity_locked, continental).

% Collect, grade, and authenticate reports. The method makes their grading work legally load-bearing: an authenticated report outranks a jurist's analogy and a weak report still outranks one, so judgments about chains and transmitters become the pivot of the whole legal order. Their skills are portable across schools and across state boundaries, and they bear few of the costs of the rulings they authenticate.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, ahl_al_hadith_scholars, beneficiary,
    organized, generational, mobile, global).

% Funds the institutions that administer the method, appoints its officials, and borrows legitimacy from its claim to be the authentic reading of revelation. It could in principle impose a different school, as other states have done, but gains a centralized and stable legal authority from this one; its cost of switching is legitimacy rather than capability.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, state_patron_of_textualism, beneficiary,
    institutional, generational, mobile, national).

% Argue that reason, analogy, and juristic preference are legitimate extensions of a finite text into novel cases. The method confines that reasoning to narrow textual silence and classifies its wider use as innovation, so their arguments must be recast in transmitted-report form or abandoned. They retain standing in other schools and in civil law institutions, but cannot win a case inside Hanbali jurisdiction on their own premises.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, ahl_al_ray_rationalists, payer,
    moderate, biographical, constrained, continental).

% Hold that reason has an independent authority in theology and law. The method treats their positions as innovations to be blocked rather than arguments to be answered. They were once powerful enough to persecute the hadith party; now their framework survives mainly in academic, modernist, and Shia contexts, and their arguments cannot be voiced inside the interpretive seat that governs their community.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, mutazila_theologians, payer,
    moderate, biographical, constrained, continental).

% Live by practices (local custom, ritual forms, family arrangements) that the method evaluates against a textual corpus they have not mastered. Their practice is ratified, modified, or declared innovated, and they have no route to argue their case except through jurists trained in a method that does not recognize custom as an independent source. Leaving means abandoning the community that carries the practice.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, customary_practice_communities, payer,
    powerless, generational, trapped, local).

% Practice devotions (dhikr forms, saint veneration, commemorations) that textualist critics classify as innovation. They argue continuity and communal consensus; the method answers that the absence of textual warrant is decisive. They are organized and locally embedded, but cannot reverse the classification from within the method's own premises, only from outside them.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, sufi_ritual_practitioners, payer,
    organized, generational, constrained, regional).

% Follow the rulings the method produces without participating in their derivation. They receive determinacy (a clear answer on worship, marriage, inheritance, transactions) and bear the obligation side of the same rulings, including constraints on their families they did not negotiate. Exit means leaving the community or the faith, not changing the method.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, lay_muslims_muqallidun, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(usul_al_fiqh_method__hanbali_reading, lay_muslims_muqallidun, beneficiary).

% Are governed by rulings derived from reports, sometimes weak ones, that constrain their claims in marriage, guardianship, testimony, and inheritance. Preferring a report to an analogy forecloses arguments that would reason from changed circumstances or public interest, and access to the interpretive seat is effectively closed to them. Leaving is not an option that changes the ruling that binds them.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, women_subject_to_textual_rulings, payer,
    powerless, biographical, trapped, national).

% Reconstruct the method's development, compare the four readings, and measure the gap between declared textualism and actual juristic practice. They hold no stake in the rulings, but they shape the account other parties use to legitimize or criticize the tradition.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanbali_reading, comparative_legal_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(usul_al_fiqh_method__hanbali_reading, hanbali_ulema_establishment).
narrative_ontology:fixing_cost_class(usul_al_fiqh_method__hanbali_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a real problem: given a finite transmitted corpus and an expanding set of novel cases, how does a community reach determinate, shared, and contestable legal answers? The method supplies a source hierarchy, an authentication procedure, and a rule for what to do when the texts run out.
% TRANSFER_FUNCTION: Moves interpretive authority, and the deference it commands, from reason-based jurists, customary communities, and lay practitioners to the hadith-transmission scholars and to the jurists certified in their method; it also converts legal uncertainty into binding obligation carried by lay subjects.
% ABSENT_VOICES: Customary communities, women subject to the rulings, Sufi practitioners, and Mu'tazili rationalists are present in the society but not seated in the interpretive conversation; their objections are classified as innovation rather than answered. The excluded seat is exactly where the method's costs land.
% DISAPPEARANCE_RATIONALE: If the Hanbali reading vanished overnight, analogy and customary practice would re-enter the space it forecloses, the Saudi legal and educational establishment would lose its methodological basis, Salafi movements worldwide would lose their most restrictive source hierarchy, and the hadith-authentication discipline would lose its legal standing. The arrangement is load-bearing for an actual legal order, not a description of a natural fact.
% FOUNDING_PROBLEM: In the second and third centuries of Islam, reasoned opinion, local custom, and a growing mass of ungraded reports competed with a fixed revelation for authority: how to keep revelation decisive against accretion when the text is silent on most cases.
% FOUNDING_PROBLEM_CORROBORATION: The ulema establishment attests the problem is still live, citing continuing innovations that demand blocking. Outside the beneficiary set: the rival schools' usul works treat Hanbali restriction as a position to be argued against; medieval historians (Ibn Khaldun's account of the hadith party's rise) and modern academic legal historians (Makdisi, Melchert, Hallaq) document the school's growth into a normal analogical legal system, which attests that the original textualist problem was substantially absorbed by the accretive process it opposed. No source inside the beneficiary set concedes that.
narrative_ontology:disappearance_verdict(usul_al_fiqh_method__hanbali_reading, world_rearranges).
narrative_ontology:founding_problem_status(usul_al_fiqh_method__hanbali_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(usul_al_fiqh_method__hanbali_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(usul_al_fiqh_method__hanbali_reading, 'none', 1).
narrative_ontology:epsilon_provenance(usul_al_fiqh_method__hanbali_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(usul_al_fiqh_method__hanbali_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(usul_al_fiqh_method__hanbali_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(usul_al_fiqh_method__hanbali_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: the method's output is the binding legal obligation of a large population, and it forecloses argumentative routes (analogy, custom, public interest) that the sibling readings leave open; what is extracted is not the authority of the text but the human interpretive monopoly built on it. Suppression 0.68 is higher than extraction because persistence requires active work (authentication, fatwa, courts, innovation-classification) rather than participant preference. The temporal series runs on one shared grid: consolidation through the Abbasid centuries (t=30), a fall at t=40 when colonial legal displacement put codified and secular courts in the method's jurisdiction, a peak at t=50 with the oil-state institutionalization of the Najdi-Wahhabi alliance, and a slight settling at t=60 under contemporary reform and codification pressure. Theater 0.42 is moderate rather than high: the textual discipline is genuinely practiced (the hadith apparatus is real work), while the claim to minimal interpretation is not sustainable, since the school's own fiqh corpus is heavily analogical; theater peaks at t=50 when the rhetoric of textual purity was most loudly institutionalized. Accessibility collapse 0.55: three sibling schools and secular legal orders remain live, so alternatives do not fully vanish, but within the community of interpretation they collapse sharply once the method is accepted. Resistance 0.58: contested continuously by Mu'tazili theology, Sufi practice, rival schools, and modern reform, and never dislodged from inside its own institutions.
 *
 * PERSPECTIVAL GAP:
 *   From the ulema establishment's seat the constraint computes near the beneficiary end: it is a discipline that yields determinate answers and confers authority, and its costs look like the ordinary costs of scholarship. From the customary community's or the woman claimant's seat the same structure computes near the target end: obligations arrive without negotiation and argumentative routes are closed before the argument is heard. From the state's seat it is a legitimacy subsidy; from the historian's seat it is an observable authority structure with a measurable declaration/practice gap. The engine should produce these divergent per-seat classifications from the same structural data â the divergence is the constraint's signature, not an artifact.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where agents collect without bearing the method's costs: the hadith scholars (whose grading becomes legally decisive), the ulema establishment (which holds the interpretive monopoly), and the state patron (which converts the method into legitimacy). Victims are declared where the method forecloses what an agent could otherwise argue or practice: reason-based jurists and Mu'tazili theologians (moderate power, constrained exit), Sufi practitioners (organized but without a route to reverse classification from inside), and customary communities, lay subjects, and women (powerless, trapped). Exit modulates the derivation: trapped payers sit nearest the full-target end, mobile beneficiaries nearest the beneficiary end, and the ulema establishment is identity-locked rather than merely benefited because its authority is constituted by the method it administers. Note that from within the reading itself the arrangement would be scored near zero extraction, since fidelity to revelation is not experienced as extraction; the structural assessment is what the directionality derivation encodes, and that perspectival difference is the point of the exercise.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the Hanbali reading is a genuine coordination structure with extraction riding on it (tangled rope), extraction with a coordination story as cover (snare), or an inert institution (piton). The founding problem is not dead: the corpus really is finite and cases really are novel, so a source hierarchy does real work. Nor is it a piton: there are concentrated beneficiaries (the ulema establishment, the state patron) and the theater ratio, while moderate, is not dominant. The honest classification is tangled rope: the coordination is real, the extraction is real, and the same structure carries both. If the practice-gap omega resolves toward full performativity, the payer seats tilt toward snare; if it resolves toward disciplined analogy, the beneficiary seats tilt toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This constraint is one reading of the kernel usul_al_fiqh_method; would the sibling readings (hanafi, maliki, shafii) author the same epsilon for the same standing arrangement?',
    'Cross-reading comparison once the sibling constraint files exist: hold the referent (the standing source-hierarchy arrangement) fixed and compare authored epsilon per reading, per the reading-indexed-value rule.',
    'If the sibling readings converge on epsilon, the kernel contest is normative rather than structural and the tangled-rope claim belongs to the shared kernel; if they diverge, the Hanbali reading''s higher epsilon is specific to maximal textual restriction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel-level under-determination of epsilon across readings of usul_al_fiqh_method.').

omega_variable(
    textualism_practice_gap,
    'Does the declared minimal-qiyas textualism describe the school''s actual juristic output, given the extensive analogy in its own fiqh corpus?',
    'Systematic coding of analogy instances in classical Hanbali fiqh texts against the method''s declared rule, compared with Hanafi and Shafii corpora.',
    'If the school''s practice is heavily analogical, the declared restrictiveness is a legitimacy narrative over a normal legal system, which raises the theater ratio and lowers the reading''s claim to distinctive textual fidelity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(textualism_practice_gap, empirical, 'Declared textual restrictiveness versus actual analogical practice.').

omega_variable(
    weak_report_reliability_tradeoff,
    'Does preferring a weak hadith to an analogy increase or decrease the probability that the derived ruling matches revelation''s intent?',
    'Hadith-critical grading of the weak reports actually used in Hanbali rulings, compared against the counterfactual analogical ruling''s fit with the authenticated corpus.',
    'If weak reports are less reliable than the analogies they displace, the preference is an epistemic cost borne by those governed by the rulings rather than a fidelity gain.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(weak_report_reliability_tradeoff, empirical, 'Epistemic consequences of preferring weak transmission to analogy.').

omega_variable(
    sadd_al_dharai_scope,
    'How far does blocking-the-means extend: only to textually identified harms, or to speculative harms that would otherwise be permitted conduct?',
    'Catalogue the domains where sadd al-dhara''i has actually foreclosed conduct and classify each underlying harm as textually identified or speculative.',
    'Broad scope converts the method from a textual guard into an expansive prohibition generator, raising suppression and tilting the customary-community seat toward snare-like operation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sadd_al_dharai_scope, conceptual, 'Scope of sadd al-dhara''i and its suppression consequences.').

omega_variable(
    enforcement_locus,
    'Is the constraint''s persistence carried by internalized scholarly consensus or by state enforcement (courts, market oversight, fatwa licensing)?',
    'Compare periods where Hanbali jurists lacked state power (ninth to twelfth century Baghdad) with periods where they held it (post-alliance Najd, modern state institutions), measuring the method''s stability for each seat.',
    'If state enforcement is load-bearing, the coordination story is cover for institutional extraction and the tangled-rope reading tilts snare for the payer seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_locus, empirical, 'Consensus versus coercion as the persistence mechanism.').

omega_variable(
    textual_restriction_naturalness,
    'Is maximal textual restriction a property of the source corpus itself (the text really does close the space for analogy) or a constructed reading imposed on an under-determined corpus?',
    'Compare the domains where all four readings converge on a ruling (text-determined) against those where they diverge (text-under-determined); the divergence rate measures how much of the restriction is interpretive choice.',
    'A high divergence rate means the claim to fidelity is a reading-selection, and the extraction measured here is the cost of one party''s selection being institutionalized.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(textual_restriction_naturalness, conceptual, 'Whether textual closure is discovered in the corpus or imposed on it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(usul_al_fiqh_method__hanbali_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(usul_tr_t0, usul_al_fiqh_method__hanbali_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(usul_tr_t10, usul_al_fiqh_method__hanbali_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(usul_tr_t20, usul_al_fiqh_method__hanbali_reading, theater_ratio, 20, 0.34).
narrative_ontology:measurement(usul_tr_t30, usul_al_fiqh_method__hanbali_reading, theater_ratio, 30, 0.4).
narrative_ontology:measurement(usul_tr_t40, usul_al_fiqh_method__hanbali_reading, theater_ratio, 40, 0.36).
narrative_ontology:measurement(usul_tr_t50, usul_al_fiqh_method__hanbali_reading, theater_ratio, 50, 0.46).
narrative_ontology:measurement(usul_tr_t60, usul_al_fiqh_method__hanbali_reading, theater_ratio, 60, 0.42).

% Extraction over time
narrative_ontology:measurement(usul_be_t0, usul_al_fiqh_method__hanbali_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(usul_be_t10, usul_al_fiqh_method__hanbali_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(usul_be_t20, usul_al_fiqh_method__hanbali_reading, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(usul_be_t30, usul_al_fiqh_method__hanbali_reading, base_extractiveness, 30, 0.61).
narrative_ontology:measurement(usul_be_t40, usul_al_fiqh_method__hanbali_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(usul_be_t50, usul_al_fiqh_method__hanbali_reading, base_extractiveness, 50, 0.66).
narrative_ontology:measurement(usul_be_t60, usul_al_fiqh_method__hanbali_reading, base_extractiveness, 60, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(usul_su_t0, usul_al_fiqh_method__hanbali_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(usul_su_t10, usul_al_fiqh_method__hanbali_reading, suppression_requirement, 10, 0.46).
narrative_ontology:measurement(usul_su_t20, usul_al_fiqh_method__hanbali_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(usul_su_t30, usul_al_fiqh_method__hanbali_reading, suppression_requirement, 30, 0.63).
narrative_ontology:measurement(usul_su_t40, usul_al_fiqh_method__hanbali_reading, suppression_requirement, 40, 0.57).
narrative_ontology:measurement(usul_su_t50, usul_al_fiqh_method__hanbali_reading, suppression_requirement, 50, 0.72).
narrative_ontology:measurement(usul_su_t60, usul_al_fiqh_method__hanbali_reading, suppression_requirement, 60, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(usul_al_fiqh_method__hanbali_reading, information_standard).
narrative_ontology:affects_constraint(usul_al_fiqh_method__hanbali_reading, hanafi_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__hanbali_reading, maliki_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__hanbali_reading, shafii_reading).

% DUAL FORMULATION NOTE:
% usul_al_fiqh_method decomposes into four readings (hanafi, maliki, shafii, hanbali) by the epsilon-invariance principle: the shared kernel is textual authority, and each reading instantiates a different source hierarchy with a different epsilon, a different beneficiary/victim structure, and a different failure mode. The Hanbali reading sits at the maximal-restriction end: highest textual closure, least room for analogy or custom, strongest suppression of reason-based argument, and the tightest identity-lock on its interpretive class.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
