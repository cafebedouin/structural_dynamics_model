% ============================================================================
% CONSTRAINT STORY: magna_carta_clause_39__originalist_limitation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_clause_39__originalist_limitation_reading, []).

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
 *   constraint_id: magna_carta_clause_39__originalist_limitation_reading
 *   human_readable: Magna Carta Clause 39 as a Bounded Remedial Grant (Originalist Limitation Reading)
 *   domain: constitutional_law/legal_history/political_theory
 *
 * SUMMARY:
 *   Magna Carta's Clause 39 ('No free man shall be seized or imprisoned ...
 *   except by the lawful judgment of his equals or by the law of the land')
 *   is a kernel that several readings instantiate differently. This story is
 *   the originalist limitation reading: the clause is a bounded remedial
 *   instrument addressed to specific royal abuses documented in 1215
 *   (disseisin, imprisonment, amercement, the exploitation of feudal
 *   incidents), negotiated by a baronage with its own interests, and enforced
 *   by war and a baronial council rather than by a general rights principle.
 *   On this reading the beneficiary class is the negotiating baronage and the
 *   free tenants who shared their status, the extraction is moderate and
 *   directed at the Crown's prerogative, and the later universalization of
 *   the clause is an interpretive accretion rather than its meaning. The
 *   constraint is authored as a clean reading: the sibling readings (liberal
 *   due process, feudal prerogative) are other constraints, not variant
 *   measurements of this one.
 *
 * KEY AGENTS:
 *   - charter_baronage: primary beneficiary and co-author of the terms (organized/constrained) - secures relief from amercement, disseisin, and imprisonment and pays the war costs of enforcement
 *   - royal_prerogative_administration: extraction target (institutional/constrained) - loses discretion over the persons and property of tenants-in-chief
 *   - free_tenants_of_the_realm: derivative beneficiary (moderate/constrained) - protected as 'free men' but not party to the negotiation
 *   - unfree_commonality: excluded (powerless/trapped) - bound by 'the law of the land' without the clause's protection
 *   - papal_curia: validity adjudicator (institutional/mobile) - annuls the 1215 charter and supports the 1216-1217 reissues
 *   - common_law_interpreters: later agenda setter (institutional/constrained) - converts the bounded grant into a general due-process principle
 *   - legal_historians: analytical observer (analytical/analytical) - reconstructs the bounded reading from the 1215 record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_clause_39__originalist_limitation_reading, 0.46).
domain_priors:suppression_score(magna_carta_clause_39__originalist_limitation_reading, 0.45).
domain_priors:theater_ratio(magna_carta_clause_39__originalist_limitation_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_clause_39__originalist_limitation_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(magna_carta_clause_39__originalist_limitation_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(magna_carta_clause_39__originalist_limitation_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_clause_39__originalist_limitation_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(magna_carta_clause_39__originalist_limitation_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_clause_39__originalist_limitation_reading, tangled_rope).
narrative_ontology:human_readable(magna_carta_clause_39__originalist_limitation_reading, "Magna Carta Clause 39 as a Bounded Remedial Grant (Originalist Limitation Reading)").
narrative_ontology:topic_domain(magna_carta_clause_39__originalist_limitation_reading, "constitutional_law/legal_history/political_theory").

domain_priors:requires_active_enforcement(magna_carta_clause_39__originalist_limitation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_clause_39__originalist_limitation_reading, '1f09b9e8-7af3-47dd-9a6d-e9ad28385198').
narrative_ontology:cs_kernel_codification('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', fixed_text).
narrative_ontology:cs_authority_grounding('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', lineage).
narrative_ontology:cs_interpretation_layer_present('1f09b9e8-7af3-47dd-9a6d-e9ad28385198').
narrative_ontology:cs_reading_relation('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', magna_carta_clause_39__liberal_due_process_reading, coexists_with).
narrative_ontology:cs_reading_relation('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', magna_carta_clause_39__feudal_prerogative_reading, influences).
narrative_ontology:cs_axiom('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', foundational, clause_39_bounded_by_documented_1215_grievances).
narrative_ontology:cs_axiom_status(clause_39_bounded_by_documented_1215_grievances, holdable).
narrative_ontology:cs_axiom_grounding('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', clause_39_bounded_by_documented_1215_grievances, empirically_contingent).
narrative_ontology:cs_axiom('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', secondary, charter_protection_attaches_to_free_status_not_personhood).
narrative_ontology:cs_axiom_status(charter_protection_attaches_to_free_status_not_personhood, holdable).
narrative_ontology:cs_axiom_grounding('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', charter_protection_attaches_to_free_status_not_personhood, conventional).
narrative_ontology:cs_reference_frame('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', bounded_remedial_grant_framework).
narrative_ontology:cs_drift_state('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', contemporary_due_process_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1f09b9e8-7af3-47dd-9a6d-e9ad28385198', '').
narrative_ontology:cs_kernel_id(magna_carta_clause_39__originalist_limitation_reading, magna_carta_clause_39).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__originalist_limitation_reading, charter_baronage).
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__originalist_limitation_reading, free_tenants_of_the_realm).
narrative_ontology:constraint_victim(magna_carta_clause_39__originalist_limitation_reading, royal_prerogative_administration).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__originalist_limitation_reading, common_law_interpreters).
narrative_ontology:constraint_vindicates(magna_carta_clause_39__originalist_limitation_reading, royal_power_subject_to_law).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The tenants-in-chief who presented grievances, seized London, and negotiated the 1215 charter at Runnymede, then held the king to it through a council with distraint powers. They secured relief from arbitrary amercement, disseisin, imprisonment, and the exploitation of feudal incidents. They also paid for it: war, excommunication, hostages, and the annulment of the charter within months. Their enforcement capacity, not a general rights principle, is what made the clause operate.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__originalist_limitation_reading, charter_baronage, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(magna_carta_clause_39__originalist_limitation_reading, charter_baronage, agenda_setter).

% Knights, sokemen, and freeholders who fall under the clause's phrase 'free man' and receive judgment by peers in the king's courts. They are not party to the negotiation and their benefit is derivative of the baronial settlement; it is bounded by status, since villeins and other unfree tenants are outside the term. Later confirmations were traded for taxation that free tenants and towns paid.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__originalist_limitation_reading, free_tenants_of_the_realm, beneficiary,
    moderate, biographical, constrained, national).

% The king's government and its officers, who lose discretion over the persons, lands, and goods of tenants-in-chief: arbitrary imprisonment, disseisin, and amercement are to be replaced by judgment in the king's court. John repudiated the charter within months with papal support, and later kings confirmed it in exchange for taxation. The same administration's courts also become the forum in which the clause is interpreted, so the Crown is both the constrained party and part of the enforcement apparatus.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__originalist_limitation_reading, royal_prerogative_administration, payer,
    institutional, civilizational, constrained, national).

% Villeins and bond tenants, the majority of the rural population, are not 'free men' and therefore outside the clause's protection, while 'the law of the land' that it establishes governs them as well. Their position is the limit case of the bounded reading: the charter's settlement legitimates a legal order in which they are bound but not protected, and they have no voice at Runnymede or in the reissues.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__originalist_limitation_reading, unfree_commonality, excluded,
    powerless, biographical, trapped, local).

% The papacy adjudicated the charter's standing: Innocent III annulled the 1215 charter as shameful, demeaning, illegal and unjust in August 1215, and the legate Guala supported the 1216 and 1217 reissues under Henry III's minority. Its adjudication determined which text had authority, and its support was part of the enforcement apparatus that made the reissue operative.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__originalist_limitation_reading, papal_curia, agenda_setter,
    institutional, generational, mobile, continental).

% Judges, serjeants, and treatise writers from the fourteenth century onward, who administer the clause in the king's courts and treat the charter as fundamental law. Coke reads Chapter 29 (the 1225 numbering of the 1215 clause) expansively in the seventeenth century; the Petition of Right, Blackstone, and the American due process clauses build on that reading. They convert a bounded remedial grant into a general principle, and draw professional and institutional authority from the charter's symbolic capital.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__originalist_limitation_reading, common_law_interpreters, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_clause_39__originalist_limitation_reading, common_law_interpreters, beneficiary).

% Historians and legal scholars (McKechnie, Holt, Turner and their successors) who reconstruct the 1215 context from the charter's own text, the reissue sequence, the baronial grievance schedule, and the contemporary chronicles. They attest that the clause addressed specific abuses and a bounded class, and they dispute how far the later reading can claim continuity with it.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__originalist_limitation_reading, legal_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_clause_39__originalist_limitation_reading, charter_baronage).
narrative_ontology:fixing_cost_class(magna_carta_clause_39__originalist_limitation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles a real procedural problem: it substitutes an articulable, court-administered process (judgment by peers or the law of the land) for the king's unfettered will in disseisin, imprisonment, and amercement, giving the parties a standard they can plead and a council that can enforce it.
% TRANSFER_FUNCTION: Transfers discretion over amercements, reliefs, disseisin, imprisonment, and the levy of scutage from the royal administration to the baronage and free tenants; enforcement capacity is transferred to a baronial council with distraint rights.
% ABSENT_VOICES: The unfree majority, bound to manors, are not 'free men' and are outside the clause; townsmen, the Jewish community whose debts were the subject of neighbouring clauses, and women are not parties to the negotiation. They would object that 'the law of the land' binds them without protecting them; they are not in the room at Runnymede, and the 1216-1225 reissues speak for them without them.
% DISAPPEARANCE_RATIONALE: If Clause 39 vanished overnight, the liberal reading holds that habeas corpus, the Petition of Right, and the Fifth and Fourteenth Amendments' due process clauses lose a canonical ancestor and some doctrinal scaffolding; the originalist reading holds that the operative modern protections rest on statutes and constitutional texts and that what would vanish is mostly the charter's symbolic capital. The parties dispute which, hence contested.
% FOUNDING_PROBLEM: King John's arbitrary disseisin, imprisonment, amercement, and exploitation of feudal incidents against his tenants-in-chief, aggravated by the failed French campaign and scutage; the barons wanted a written, enforceable limit on royal will.
% FOUNDING_PROBLEM_CORROBORATION: The 1215 text, the baronial grievance schedule, and chroniclers such as Wendover attest the founding problem from outside the king's administration; legal historians (McKechnie, Holt, Turner) attest that the problem was specific and the remedy bounded; the liberal reading's corroboration comes from later judicial and legislative reception (Coke, the Petition of Right, the US due process clauses), not from the 1215 record. No party outside the modern benefiting interpretive class attests the expansive reading's continuity with 1215.
narrative_ontology:disappearance_verdict(magna_carta_clause_39__originalist_limitation_reading, contested).
narrative_ontology:founding_problem_status(magna_carta_clause_39__originalist_limitation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_clause_39__originalist_limitation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_clause_39__originalist_limitation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_clause_39__originalist_limitation_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_clause_39__originalist_limitation_reading_tests).
:- end_tests(magna_carta_clause_39__originalist_limitation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is tangled_rope because the constraint does real coordination work (substituting judgment at law for royal will) while its benefits are status-bound and its enforcement is coercive. The metrics are moderate rather than coordination-low: extractiveness 0.46 reflects the modest extraction of Crown prerogative plus the later accretion of authority to the interpretive class; suppression 0.45 reflects the armed enforcement of 1215 and the interpretive authority that now holds the settlement in place; theater_ratio 0.50 reflects the substantial ceremonial and rhetorical use of the charter relative to its operative procedural function; accessibility_collapse 0.55 because 'the law of the land' foreclosed the vocabulary of legitimate rule without settling the clause's meaning; resistance 0.35 because the Crown resisted (annulment, later Stuart conflicts) and originalist interpreters still resist the expansive reading. The measurement series run on one shared time grid, so every metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the baronial seat the clause is a remedy that cost them a war; from the Crown's seat it is an imposed limit on lawful discretion; from the unfree seat it is a settlement among their masters that names them as outside the law's protection; from the interpreters' seat it is a fountainhead. Under this reading the gap between the barons' and the interpreters' experience is the important one: the same text is a bounded remedy at one seat and a source of general authority at another. The engine computes each seat's type from the structural data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations put charter_baronage and free_tenants_of_the_realm at the low-d end: the constraint subsidizes them with protections against the Crown's discretion. royal_prerogative_administration is declared a victim, which puts the Crown's seat at the high-d end: the constraint extracts from its discretionary power over persons and property. The unfree commonality is excluded rather than declared a victim: the clause neither protects nor directly extracts from them, it leaves them under 'the law of the land' without its benefit. The common-law interpreters are neither declared beneficiary nor victim: they administer the clause and collect symbolic and institutional capital from it, a mixed position the derivation is not asked to resolve. No overrides are authored because each seat's structural relationship is declared directly.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the 1215 settlement still serves its founding problem. Under this reading the specific grievances are long gone and the clause persists because the interpretive tradition and constitutional doctrine keep it alive: the persistence is partly inertial. That is why founding_problem_status is authored as contested rather than dead: the underlying problem (arbitrary detention) arguably persists in general form, while the bounded remedial settlement is obsolete in its particulars. The classification keeps this from collapsing into pure extraction: the coordination function (procedural regularity, habeas corpus) is real, and the extraction is bounded by the reading's own account.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_magna_carta_clause_39,
    'Which reading of Clause 39 is authoritative: the bounded 1215 remedial grant (this reading), the universal due-process principle (liberal reading), or the hierarchical procedural privilege (feudal reading)?',
    'No single resolution: the readings are committer-axis commitments. Weight-shifting evidence: historical reconstruction of the 1215 grievance list (supports this reading''s boundedness), the charter''s reception history (supports the liberal reading''s claim that the principle was universalized), and the text''s own status language (''free man'', ''judgment of peers'') (supports the feudal reading''s hierarchy).',
    'If the bounded reading is correct, the beneficiary class is the negotiating baronage and free tenants and extractiveness is moderate; if the liberal reading is correct, the beneficiary class is all persons subject to arbitrary power and the modern arrangement is assessed very differently.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment_magna_carta_clause_39, conceptual, 'This constraint is one reading of the magna_carta_clause_39 kernel; the sibling readings instantiate different constraints from the same text.').

omega_variable(
    original_meaning_determinacy,
    'Is the 1215 meaning of Clause 39 determinate enough to bound its application to a documented grievance list?',
    'Historical-legal scholarship on the baronial grievance schedule, the 1215/1216/1217/1225 texts, and contemporary litigation records; comparison of the clause''s phrasing with the known abuses.',
    'If the meaning is under-determined, the originalist limitation reading cannot bound the beneficiary class and the constraint''s extractiveness moves toward the liberal reading''s assessment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(original_meaning_determinacy, empirical, 'Whether original meaning can do the limiting work this reading assigns it.').

omega_variable(
    free_man_boundary,
    'Did ''free man'' in 1215 denote all free tenants or a narrower propertied class, and does the answer change the beneficiary structure?',
    'Social-historical demography of thirteenth-century England (free tenants, sokemen, burgesses, villeins) combined with the charter''s enforcement records.',
    'A broader ''free man'' extends the beneficiary class beyond the baronage and raises the coordination component; a narrower one sharpens the reading''s claim that the charter was a status-bound settlement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(free_man_boundary, empirical, 'The boundary of the beneficiary class under the bounded reading.').

omega_variable(
    modern_interpretive_receipt,
    'Do the gains of the modern expansive reading accrue to the legal-interpretive class or to rights claimants generally?',
    'Analysis of who invokes Clause 39 in litigation and who benefits from the resulting doctrine.',
    'If the gains accrue to the interpretive class, the modern operation is capture-flavored under this reading; if to claimants generally, the coordination component survives.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(modern_interpretive_receipt, empirical, 'Where the modern charter''s gains actually land.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_clause_39__originalist_limitation_reading, 1215, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t1215, magna_carta_clause_39__originalist_limitation_reading, theater_ratio, 1215, 0.1).
narrative_ontology:measurement(magn_tr_t1225, magna_carta_clause_39__originalist_limitation_reading, theater_ratio, 1225, 0.15).
narrative_ontology:measurement(magn_tr_t1354, magna_carta_clause_39__originalist_limitation_reading, theater_ratio, 1354, 0.25).
narrative_ontology:measurement(magn_tr_t1628, magna_carta_clause_39__originalist_limitation_reading, theater_ratio, 1628, 0.32).
narrative_ontology:measurement(magn_tr_t1791, magna_carta_clause_39__originalist_limitation_reading, theater_ratio, 1791, 0.42).
narrative_ontology:measurement(magn_tr_t2025, magna_carta_clause_39__originalist_limitation_reading, theater_ratio, 2025, 0.5).

% Extraction over time
narrative_ontology:measurement(magn_be_t1215, magna_carta_clause_39__originalist_limitation_reading, base_extractiveness, 1215, 0.28).
narrative_ontology:measurement(magn_be_t1225, magna_carta_clause_39__originalist_limitation_reading, base_extractiveness, 1225, 0.3).
narrative_ontology:measurement(magn_be_t1354, magna_carta_clause_39__originalist_limitation_reading, base_extractiveness, 1354, 0.33).
narrative_ontology:measurement(magn_be_t1628, magna_carta_clause_39__originalist_limitation_reading, base_extractiveness, 1628, 0.37).
narrative_ontology:measurement(magn_be_t1791, magna_carta_clause_39__originalist_limitation_reading, base_extractiveness, 1791, 0.42).
narrative_ontology:measurement(magn_be_t2025, magna_carta_clause_39__originalist_limitation_reading, base_extractiveness, 2025, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(magn_su_t1215, magna_carta_clause_39__originalist_limitation_reading, suppression_requirement, 1215, 0.65).
narrative_ontology:measurement(magn_su_t1225, magna_carta_clause_39__originalist_limitation_reading, suppression_requirement, 1225, 0.5).
narrative_ontology:measurement(magn_su_t1354, magna_carta_clause_39__originalist_limitation_reading, suppression_requirement, 1354, 0.42).
narrative_ontology:measurement(magn_su_t1628, magna_carta_clause_39__originalist_limitation_reading, suppression_requirement, 1628, 0.48).
narrative_ontology:measurement(magn_su_t1791, magna_carta_clause_39__originalist_limitation_reading, suppression_requirement, 1791, 0.38).
narrative_ontology:measurement(magn_su_t2025, magna_carta_clause_39__originalist_limitation_reading, suppression_requirement, 2025, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_clause_39__originalist_limitation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_clause_39__originalist_limitation_reading, magna_carta_clause_39__liberal_due_process_reading).
narrative_ontology:affects_constraint(magna_carta_clause_39__originalist_limitation_reading, magna_carta_clause_39__feudal_prerogative_reading).

% DUAL FORMULATION NOTE:
% Three readings of one kernel text: they share the referent (Clause 39 as an authoritative limitation) but not extractiveness. This reading bounds the beneficiary class and extractiveness to the 1215 grievance set; the liberal reading universalizes the beneficiary class and reassesses extraction against arbitrary state power generally; the feudal reading relocates the clause within hierarchical procedural order. The originalist reading's historical reconstruction is upstream evidence for both siblings, since both must answer the 1215 record.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
