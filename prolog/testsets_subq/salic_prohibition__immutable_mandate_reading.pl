% ============================================================================
% CONSTRAINT STORY: salic_prohibition__immutable_mandate_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__immutable_mandate_reading, []).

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
 *   constraint_id: salic_prohibition__immutable_mandate_reading
 *   human_readable: Salic Prohibition as Irrevocable Fundamental Law of the French Crown
 *   domain: political/constitutional/dynastic
 *
 * SUMMARY:
 *   This constraint is the standing arrangement by which the French crown was
 *   reserved to males descended in the male line and enforced as an
 *   irrevocable fundamental law of the kingdom rather than a statute a king
 *   could repeal. Its operative episodes are the disputed successions of 1316
 *   (Jeanne of Navarre against Philip V), 1328 (Philip VI against Edward
 *   III's claim through Isabella), the Treaty of Troyes and its repudiation,
 *   and the 1593 arret of the Parlement of Paris barring foreign princes and
 *   princes claiming through a woman. Crown jurists converted a Frankish
 *   land-inheritance text that says nothing about the crown into a
 *   constitutional axiom, then into natural and divine law. This file
 *   instantiates one reading of the salic_prohibition kernel: the
 *   immutable_mandate_reading. epsilon is assessed for the standing
 *   arrangement under contest - the enforced exclusion - assessed by this
 *   reading's own lights, not for the reading's endorsed alternative. The
 *   reading's own claim is mountain-shaped (nature, not policy); the authored
 *   metrics and structural data describe what the arrangement actually does.
 *
 * KEY AGENTS:
 *   - agnatic_male_claimants: primary beneficiary (powerful/mobile) - receive the crown, its revenues, and command
 *   - crown_jurists: agenda-setter and secondary beneficiary (organized/constrained) - construct and maintain the doctrine
 *   - parlement_de_paris: agenda-setter and enforcer (institutional/constrained) - registers and adjudicates
 *   - female_dynastic_claimants: primary target (moderate/identity_locked) - categorically excluded heiresses
 *   - cognatic_claimant_princes: target with alternatives (powerful/mobile) - foreign princes claiming through women
 *   - war_bearing_subjects: diffuse target (powerless/trapped) - fight and pay for enforcement
 *   - papal_curia: excluded claimant (institutional/constrained) - dispensing authority denied
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__immutable_mandate_reading, 0.74).
domain_priors:suppression_score(salic_prohibition__immutable_mandate_reading, 0.8).
domain_priors:theater_ratio(salic_prohibition__immutable_mandate_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__immutable_mandate_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(salic_prohibition__immutable_mandate_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(salic_prohibition__immutable_mandate_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__immutable_mandate_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(salic_prohibition__immutable_mandate_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__immutable_mandate_reading, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__immutable_mandate_reading, "Salic Prohibition as Irrevocable Fundamental Law of the French Crown").
narrative_ontology:topic_domain(salic_prohibition__immutable_mandate_reading, "political/constitutional/dynastic").

domain_priors:requires_active_enforcement(salic_prohibition__immutable_mandate_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__immutable_mandate_reading, 'e7e9bd6c-af4b-4fcc-892b-4b3064ab246c').
narrative_ontology:cs_kernel_codification('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', formalized).
narrative_ontology:cs_authority_grounding('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', lineage).
narrative_ontology:cs_interpretation_layer_present('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c').
narrative_ontology:cs_reading_relation('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', salic_prohibition__sovereign_override_reading, forecloses).
narrative_ontology:cs_reading_relation('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', foundational, agnatic_succession_is_immutable_natural_law).
narrative_ontology:cs_axiom_status(agnatic_succession_is_immutable_natural_law, holdable).
narrative_ontology:cs_axiom_grounding('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', agnatic_succession_is_immutable_natural_law, deontological).
narrative_ontology:cs_axiom('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', secondary, female_succession_is_categorically_void).
narrative_ontology:cs_axiom_status(female_succession_is_categorically_void, holdable).
narrative_ontology:cs_axiom_grounding('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', female_succession_is_categorically_void, theological).
narrative_ontology:cs_reference_frame('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', immutable_salic_natural_law).
narrative_ontology:cs_drift_state('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', contemporary_secular_constitutional_order, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('e7e9bd6c-af4b-4fcc-892b-4b3064ab246c', '').
narrative_ontology:cs_kernel_id(salic_prohibition__immutable_mandate_reading, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__immutable_mandate_reading, agnatic_male_claimants).
narrative_ontology:constraint_beneficiary(salic_prohibition__immutable_mandate_reading, crown_jurists).
narrative_ontology:constraint_victim(salic_prohibition__immutable_mandate_reading, female_dynastic_claimants).
narrative_ontology:constraint_victim(salic_prohibition__immutable_mandate_reading, cognatic_claimant_princes).
narrative_ontology:constraint_victim(salic_prohibition__immutable_mandate_reading, war_bearing_subjects).
narrative_ontology:constraint_vindicates(salic_prohibition__immutable_mandate_reading, fundamental_laws_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The nearest males in the royal bloodline. Every disputed succession elevates one of them to the crown with its revenues, offices, and command of war. They do not run the doctrine and do not need to argue for it: the rule hands them everything by birth, and they have alternatives (renunciation, foreign service, ecclesiastical careers, other inheritances) if it did not. The constraint is a windfall for them, not a cage.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, agnatic_male_claimants, beneficiary,
    powerful, generational, mobile, continental).

% Civil and canon lawyers in the crown's service who assemble the genealogies, cite the Salic text, the Roman law of succession, and biblical precedent, and write the treatises that turn a contested precedent into a fundamental law. Their offices, pensions, and professional standing depend on the doctrine's authority. They can serve it or lose their place, but they cannot step outside the constitutional order they interpret.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, crown_jurists, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(salic_prohibition__immutable_mandate_reading, crown_jurists, agenda_setter).

% The sovereign court that registers royal edicts and adjudicates inheritance disputes. It examines claims, hears counsel, and in 1593 declared that no foreign prince and no prince claiming through a woman could succeed to the French crown. It can delay, remonstrate, and interpret, and its jurisdiction is constituted by the very fundamental laws it applies; it cannot refuse them without undermining its own authority.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, parlement_de_paris, agenda_setter,
    institutional, generational, constrained, national).

% Daughters and heiresses whose standing is defined by a blood right the doctrine declares void in their persons. Jeanne of Navarre litigated for the French crown and lost; others were required to renounce before marriage. They can marry, renounce, or litigate, but renunciation means ceasing to be what they are as dynasts, and every litigation reopens the exclusion. Their sons inherit the claim and the war that comes with it.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, female_dynastic_claimants, payer,
    moderate, biographical, identity_locked, continental).

% Foreign or cadet princes who claim through a woman (Edward III through Isabella, the Habsburgs through the female line, the Carlists through a daughter) and whom the doctrine declares incapable. They hold other thrones and inheritances, so they are never trapped; but the French crown is the largest prize in Europe, and each generation re-litigates by war what the doctrine forecloses by law.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, cognatic_claimant_princes, payer,
    powerful, generational, mobile, continental).

% Farmers, taxpayers, and the men pressed into the companies. The doctrine promises peace and delivers wars fought in their fields: the Hundred Years' War, the wars of religion, the Spanish succession. They have no forum in which the prohibition's terms could be contested and no way out of the realm it governs.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, war_bearing_subjects, payer,
    powerless, immediate, trapped, regional).

% Claims the authority to dispense, legitimate, and transfer crowns and has exercised it elsewhere. In the Salic framework its jurisdiction over succession is denied: descent is declared settled by nature and blood, not by papal grant. It is present in every negotiation (legates, annulments, alliances) but is not admitted as a party that could alter the rule.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, papal_curia, excluded,
    institutional, generational, constrained, global).

% Historians and constitutional comparatists who set the French settlement beside the cognatic practice of England, Castile, and Navarre. They document that the prohibition was one solution among several and that its natural-law warrant postdates its use, which is precisely what the immutable reading denies. They neither bear its costs nor collect its gains.
narrative_ontology:constraint_stakeholder(salic_prohibition__immutable_mandate_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(salic_prohibition__immutable_mandate_reading, agnatic_male_claimants).
narrative_ontology:fixing_cost_class(salic_prohibition__immutable_mandate_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles dynastic succession with a single, impersonal, non-negotiable rule: the nearest male in the male line. It answers 'who succeeds?' without requiring the previous sovereign's discretion, without interregnum, and without a council of claimants, in a dynasty that repeatedly failed in the direct male line.
% TRANSFER_FUNCTION: Moves the crown, its revenues, offices, military command, and the right to make war from female and cognatic heirs (and their clients) to agnatic claimants; and moves the cost of enforcing that transfer from the dynasts to the subjects who pay and fight.
% ABSENT_VOICES: Female dynastic claimants and their counsel were not admitted as parties to the adjudication that voided them (Jeanne of Navarre litigated and lost; the estates of 1316 and 1328 deliberated without the heiresses). The papal curia would claim dispensing jurisdiction and is denied it. The war-bearing subjects have no forum at all. The cognatic claimant princes speak only through war, since by the doctrine's terms they have no legal claim at all. These seats are documented as excluded, not as silent.
% DISAPPEARANCE_RATIONALE: If the prohibition vanished in 1328, Edward III's claim through Isabella would have been adjudicable on its merits, the Hundred Years' War's dynastic casus belli would have collapsed, the Parlement's fundamental-law jurisprudence would have lost its central object, the Bourbon succession (and through it the Spanish Bourbon line) would have been contingent, and the War of the Spanish Succession and the Carlist wars would have had a different shape. The rule's disappearance does not leave the world unchanged; it leaves a different Europe. That is the mark of a constructed arrangement rather than a natural fact.
% FOUNDING_PROBLEM: How to settle a disputed succession without interregnum, civil war, or the inheritance of a great kingdom by a foreign prince, in a dynasty whose male line failed repeatedly.
% FOUNDING_PROBLEM_CORROBORATION: The crown jurists and the Parlement attest that the problem is still live and that only the immutable rule solves it. Outside the benefiting parties, the female claimants and their heirs attest that the problem was solved at their expense; comparatists attest that cognatic monarchies (England, Castile, Navarre) settled successions without the rule; and the historical record attests that the rule's enforcement produced its own succession wars (Hundred Years' War, War of the Spanish Succession, Carlist wars). No source outside the benefiting parties attests the natural-law necessity of the exclusion.
narrative_ontology:disappearance_verdict(salic_prohibition__immutable_mandate_reading, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__immutable_mandate_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__immutable_mandate_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(salic_prohibition__immutable_mandate_reading, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__immutable_mandate_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__immutable_mandate_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(salic_prohibition__immutable_mandate_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(salic_prohibition__immutable_mandate_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled rope. The rule performs a genuine coordination function - a single, impersonal, non-negotiable answer to 'who succeeds?' that prevents interregnum and multi-claimant war in a dynasty that failed in the male line repeatedly - and the same structure extracts asymmetrically: categorical exclusion of half the dynasty, and the conversion of dynastic priority into a license for war. It is not a rope because the exclusion is not a byproduct of coordination but its content, and the enforcement cost falls on parties who never consented. It is not a snare because the coordination is real: France did not dissolve into interregnum in 1316, 1328, 1498, or 1589, and rival claimants repeatedly accepted outcomes (Navarre kept cognatic practice and ceased pressing the French claim). It is not a mountain, despite the reading's own claim: the doctrine is an artifact of juristic work whose chronology (post-1316 elaboration, fifteenth- and sixteenth-century systematization) postdates the disputes it justifies, and it has identifiable beneficiaries. Extractiveness 0.74 because exclusion is categorical rather than preferential and because agnatic priority was invoked to justify war; suppression 0.80 because persistence depended on registering the rule as fundamental law, denying the papal forum, barring women from adjudication, and fighting; theater 0.40 because the genealogical and scriptural apparatus is substantially post-hoc while the enforcement is not; accessibility collapse 0.55 because cognatic alternatives were live and practiced in England, Castile, and Navarre, so alternatives were suppressed rather than absent; resistance 0.58 because female claimants, their sons, and foreign dynasties contested it repeatedly and the Parlement itself sometimes hesitated.
 *
 * PERSPECTIVAL GAP:
 *   From the agnatic claimant's seat the rule is providential legitimacy: it hands him a crown he did not earn and describes the hand as nature. From the female claimant's seat the same rule does not rank her lower but voids her in her person: her blood is the same blood and is declared incapable of transmitting anything. From the war-bearing subject's seat the rule is a warrant for the companies that burn his fields in the name of a peace it promises and does not deliver. From the jurist's seat it is a professional achievement and an office. The engine computes these seats from the same structural data; the divergence is the constraint.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low-d end: agnatic male claimants receive the crown and its revenues without bearing enforcement costs, and crown jurists convert the doctrine into offices and standing. Targets sit toward the high-d end: female dynastic claimants are identity-locked, since their dynastic self is constituted by the very blood the doctrine declares incapable, which pushes them toward full target; war-bearing subjects are trapped and bear enforcement costs directly; cognatic claimant princes are targets but mobile ones, holding other inheritances, which damps their effective extraction relative to the female claimants. The Parlement is a mixed agenda setter: it derives jurisdiction from the rule while being constrained by the crown. The papal curia is excluded rather than targeted - its claimed jurisdiction is denied, not extracted from.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the Salic prohibition is coordination (rope), extraction (snare), or an atrophied rule (piton). The reading under contest asserts a fourth answer: that it is nature (mountain). Each mislabel is excluded by different structural data. Mountain is excluded by the presence of beneficiaries and by the doctrine's construction chronology. Pure snare is excluded by the succession settlements: enough parties accepted the rule's outcomes that it functioned as a coordination device. Piton is the live alternative in residual cases: in France the crown itself is gone and the rule is vestigial; in Spain the 1830 Pragmatic Sanction was overturned in practice by Isabella II's accession and the Carlist wars, and the 1978 Constitution retains male preference without its natural-law warrant; in Japan the imperial house still excludes women. The authored theater ratio (0.40) stays below the piton threshold because in the interval under study the rule was doing real allocative work, not merely ceremonial work.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of kernel salic_prohibition (immutable_mandate_reading). What would the sibling readings change structurally?',
    'Compare the three readings on the same kernel: the sovereign_override_reading relocates authority from nature and blood to the sovereign legislator, making the prohibition revocable and the beneficiary set contingent on royal will; the cognatic_reversion_reading denies the kernel''s applicability outside Frankish territories, dissolving the exclusion into a local custom.',
    'If either sibling is adopted, the beneficiary set (agnatic claimants, jurists) loses its natural-law warrant and the extraction becomes visible as positive-law rent; classification would move toward snare (sovereign override) or toward rope or mountain (cognatic practice).',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer structure: which kernel this is, which reading it instantiates, and what the siblings would change').

omega_variable(
    natural_law_or_constructed_doctrine,
    'Is the Salic mandate a genuine natural or divine constraint, or a constructed constitutional doctrine that benefits identifiable agents?',
    'Chronology against claimed antiquity: the exclusion of women from the French crown is attested only after 1316 and is elaborated by crown jurists in the fifteenth and sixteenth centuries, while its Frankish origin is asserted from a sixth-century text on land inheritance (De terra Salica) that never mentions the crown.',
    'If constructed, the reading''s natural-law premise collapses and the constraint is tangled rope or snare; if genuine, the beneficiaries are incidental and the mountain claim survives.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(natural_law_or_constructed_doctrine, empirical, 'Whether the immutable mandate is nature or juristic construction').

omega_variable(
    preventive_war_efficacy,
    'Did agnatic priority actually reduce succession warfare, or did the wars of enforcement exceed the wars it prevented?',
    'Comparative count of succession wars in Salic versus cognatic monarchies over the same centuries, holding constant dynastic failure rates.',
    'If enforcement produced more war than it prevented, the coordination function is partly a cover story and effective extraction rises; if not, the coordination half of the tangled rope is stronger than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(preventive_war_efficacy, empirical, 'Whether the rule''s peace dividend is real').

omega_variable(
    identity_lock_voluntariness,
    'Is the female claimants'' identity lock genuinely constitutive, or is it imposed by the doctrine?',
    'Records of required renunciations before marriage and their legal effect: if heiresses renounced under compulsion and the renunciation was enforceable, the lock is imposed; if they refused and could not, it is constitutive.',
    'If imposed rather than constitutive, exit is trapped rather than identity_locked and effective extraction rises further.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_lock_voluntariness, empirical, 'Whether the identity lock is constitutive or imposed').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__immutable_mandate_reading, 1316, 1593).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t1316, salic_prohibition__immutable_mandate_reading, theater_ratio, 1316, 0.2).
narrative_ontology:measurement(sali_tr_t1328, salic_prohibition__immutable_mandate_reading, theater_ratio, 1328, 0.24).
narrative_ontology:measurement(sali_tr_t1420, salic_prohibition__immutable_mandate_reading, theater_ratio, 1420, 0.3).
narrative_ontology:measurement(sali_tr_t1498, salic_prohibition__immutable_mandate_reading, theater_ratio, 1498, 0.35).
narrative_ontology:measurement(sali_tr_t1593, salic_prohibition__immutable_mandate_reading, theater_ratio, 1593, 0.4).

% Extraction over time
narrative_ontology:measurement(sali_be_t1316, salic_prohibition__immutable_mandate_reading, base_extractiveness, 1316, 0.52).
narrative_ontology:measurement(sali_be_t1328, salic_prohibition__immutable_mandate_reading, base_extractiveness, 1328, 0.6).
narrative_ontology:measurement(sali_be_t1420, salic_prohibition__immutable_mandate_reading, base_extractiveness, 1420, 0.68).
narrative_ontology:measurement(sali_be_t1498, salic_prohibition__immutable_mandate_reading, base_extractiveness, 1498, 0.71).
narrative_ontology:measurement(sali_be_t1593, salic_prohibition__immutable_mandate_reading, base_extractiveness, 1593, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t1316, salic_prohibition__immutable_mandate_reading, suppression_requirement, 1316, 0.42).
narrative_ontology:measurement(sali_su_t1328, salic_prohibition__immutable_mandate_reading, suppression_requirement, 1328, 0.55).
narrative_ontology:measurement(sali_su_t1420, salic_prohibition__immutable_mandate_reading, suppression_requirement, 1420, 0.68).
narrative_ontology:measurement(sali_su_t1498, salic_prohibition__immutable_mandate_reading, suppression_requirement, 1498, 0.74).
narrative_ontology:measurement(sali_su_t1593, salic_prohibition__immutable_mandate_reading, suppression_requirement, 1593, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(salic_prohibition__immutable_mandate_reading, identity_coordination).
narrative_ontology:affects_constraint(salic_prohibition__immutable_mandate_reading, sovereign_override_reading).
narrative_ontology:affects_constraint(salic_prohibition__immutable_mandate_reading, cognatic_reversion_reading).

% DUAL FORMULATION NOTE:
% Constraint family salic_prohibition, decomposed per the epsilon-invariance principle into three structurally distinct claims: immutable_mandate_reading (this file - natural/divine and unappealable), sovereign_override_reading (revocable positive law; the Spanish Pragmatic Sanction of 1789 and its 1830 reversal are its clearest instantiation), and cognatic_reversion_reading (Frankish anachronism never properly binding on non-Frankish territories; Navarre and Castile are its evidence). The readings share a kernel but differ in beneficiary sets and epsilon. Sibling constraint ids follow the kernel__reading convention (salic_prohibition__sovereign_override_reading, salic_prohibition__cognatic_reversion_reading); the edges above use the reading ids as given in the kernel manifest.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
