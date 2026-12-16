% ============================================================================
% CONSTRAINT STORY: magna_carta_1215__baronial_privilege_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_1215__baronial_privilege_reading, []).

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
 *   constraint_id: magna_carta_1215__baronial_privilege_reading
 *   human_readable: Magna Carta 1215 as Baronial Feudal Contract (Baronial-Privilege Reading)
 *   domain: legal_history/constitutional_law
 *
 * SUMMARY:
 *   Magna Carta of 1215 is read here as a feudal settlement: a sealed
 *   instrument negotiated between King John, an armed coalition of
 *   tenants-in-chief, and the English church hierarchy. In this reading the
 *   charter's guarantees are addressed to the landholding class that could
 *   make war on the king: relief and wardship at ancient rates, consent of
 *   the common counsel to scutage, protection of heirs and widows' dowers,
 *   judgment by peers and the law of the land, and regularized writs. 'Free
 *   man' in clause 39 denotes tenurial freedom - the status of a landholder
 *   with a lord's court and a place in the feudal order - not personhood. The
 *   unfree tenantry, the free but unlanded, women without landholding
 *   standing, and the Jewish communities named only as creditors are outside
 *   the protection set: they are governed by the same order, and their
 *   obligations continue to flow to their lords and to the crown. The
 *   settlement coordinates the elite genuinely and extracts from those it
 *   does not coordinate; that combination is what the metrics describe.
 *
 * KEY AGENTS:
 *   - landholding_baronage: primary beneficiary (organized/constrained) - obtains the protections, pays feudal incidents
 *   - english_church_hierarchy: beneficiary (institutional/constrained) - secures free elections, brokers the settlement
 *   - english_crown: agenda setter (powerful/constrained) - administers the order, seals, annuls, reissues
 *   - non_landholding_commoners: target (powerless/trapped) - bound by the order, outside the protection set
 *   - villein_and_unfree_tenantry: target (powerless/trapped) - manorial burdens unchanged
 *   - widows_and_heiresses: excluded (powerless/constrained) - objects of clauses, not parties
 *   - jewish_communities_in_england: excluded (powerless/trapped) - named only as creditors
 *   - constitutional_historians: analytical observer (analytical/analytical) - reconstructs the reading from records
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_1215__baronial_privilege_reading, 0.71).
domain_priors:suppression_score(magna_carta_1215__baronial_privilege_reading, 0.82).
domain_priors:theater_ratio(magna_carta_1215__baronial_privilege_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_1215__baronial_privilege_reading, extractiveness, 0.71).
narrative_ontology:constraint_metric(magna_carta_1215__baronial_privilege_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(magna_carta_1215__baronial_privilege_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_1215__baronial_privilege_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(magna_carta_1215__baronial_privilege_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_1215__baronial_privilege_reading, tangled_rope).
narrative_ontology:human_readable(magna_carta_1215__baronial_privilege_reading, "Magna Carta 1215 as Baronial Feudal Contract (Baronial-Privilege Reading)").
narrative_ontology:topic_domain(magna_carta_1215__baronial_privilege_reading, "legal_history/constitutional_law").

domain_priors:requires_active_enforcement(magna_carta_1215__baronial_privilege_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_1215__baronial_privilege_reading, '7ae8a3cc-4c41-4030-975f-889abed4fbf3').
narrative_ontology:cs_kernel_codification('7ae8a3cc-4c41-4030-975f-889abed4fbf3', fixed_text).
narrative_ontology:cs_authority_grounding('7ae8a3cc-4c41-4030-975f-889abed4fbf3', lineage).
narrative_ontology:cs_interpretation_layer_present('7ae8a3cc-4c41-4030-975f-889abed4fbf3').
narrative_ontology:cs_reading_relation('7ae8a3cc-4c41-4030-975f-889abed4fbf3', magna_carta_1215__universal_rights_reading, coexists_with).
narrative_ontology:cs_reading_relation('7ae8a3cc-4c41-4030-975f-889abed4fbf3', magna_carta_1215__living_document_reading, influences).
narrative_ontology:cs_axiom('7ae8a3cc-4c41-4030-975f-889abed4fbf3', foundational, charter_binds_only_contracting_tenants_in_chief).
narrative_ontology:cs_axiom_status(charter_binds_only_contracting_tenants_in_chief, holdable).
narrative_ontology:cs_axiom_grounding('7ae8a3cc-4c41-4030-975f-889abed4fbf3', charter_binds_only_contracting_tenants_in_chief, conventional).
narrative_ontology:cs_axiom('7ae8a3cc-4c41-4030-975f-889abed4fbf3', foundational, free_man_denotes_landholding_status).
narrative_ontology:cs_axiom_status(free_man_denotes_landholding_status, holdable).
narrative_ontology:cs_axiom_grounding('7ae8a3cc-4c41-4030-975f-889abed4fbf3', free_man_denotes_landholding_status, empirically_contingent).
narrative_ontology:cs_axiom('7ae8a3cc-4c41-4030-975f-889abed4fbf3', secondary, baronial_distraint_is_the_lawful_guarantee).
narrative_ontology:cs_axiom_status(baronial_distraint_is_the_lawful_guarantee, overridden).
narrative_ontology:cs_axiom_grounding('7ae8a3cc-4c41-4030-975f-889abed4fbf3', baronial_distraint_is_the_lawful_guarantee, conventional).
narrative_ontology:cs_reference_frame('7ae8a3cc-4c41-4030-975f-889abed4fbf3', feudal_contract_among_tenants_in_chief).
narrative_ontology:cs_drift_state('7ae8a3cc-4c41-4030-975f-889abed4fbf3', contemporary_parliamentary_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('7ae8a3cc-4c41-4030-975f-889abed4fbf3', '').
narrative_ontology:cs_kernel_id(magna_carta_1215__baronial_privilege_reading, magna_carta_1215).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_1215__baronial_privilege_reading, landholding_baronage).
narrative_ontology:constraint_beneficiary(magna_carta_1215__baronial_privilege_reading, english_church_hierarchy).
narrative_ontology:constraint_victim(magna_carta_1215__baronial_privilege_reading, non_landholding_commoners).
narrative_ontology:constraint_victim(magna_carta_1215__baronial_privilege_reading, villein_and_unfree_tenantry).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(magna_carta_1215__baronial_privilege_reading, landholding_baronage).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the feudal lordship from which all tenures derive, collects relief, wardship, marriage, and scutage, and administers the courts whose writs the charter regulates. Seals the charter under armed pressure in 1215, obtains its annulment from the pope within months, and reissues it in 1216, 1217, and 1225 with the enforcement clause removed. Its prerogative is capped by the settlement while its legitimacy is also enhanced by it; it can neither ignore the charter nor enforce it against the barony without cost.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, english_crown, agenda_setter,
    powerful, generational, constrained, national).

% Tenants-in-chief who hold by military service and sit in the king's court. They obtain caps on relief and wardship, consent to scutage, protection of heirs and widows' dower, and the promise of judgment by peers and the law of the land. They owe knights' service, incidents, and fines, and they can make war when the settlement fails. Their protection reaches their own free tenants through the lord's court, but not the unfree or the unlanded.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, landholding_baronage, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_1215__baronial_privilege_reading, landholding_baronage, payer).

% Bishops and abbots, led by Stephen Langton, who mediate between king and barons and secure the first clause: the English church's freedom and free elections. They hold by the same feudal tenure as the barons and sit in the same councils. They enforce the settlement through spiritual sanctions and are themselves the object of royal pressure when the king moves to annul it.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, english_church_hierarchy, beneficiary,
    institutional, generational, constrained, national).

% Free peasants, craftsmen, and many townsmen who hold no fee from the king and have no seat in the common counsel. They are subject to amercement, tallage, military levies, and their lord's court, and the charter's protections for 'free men' are read here as tenurial, so they do not reach them. Their options are flight, borough custom, appeal to the king's court, or open disorder; each is bounded by tenure and jurisdiction.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, non_landholding_commoners, payer,
    powerless, biographical, trapped, local).

% Unfree tenants bound to the land, owing labor services, merchet, heriot, and the lord's will in marriage and inheritance. Clause 20 restrains their amercement but is enforced through the lord, not by them; they are subjects of the manorial order the charter ratifies, with no standing to complain of a breach and no exit except flight or manumission.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, villein_and_unfree_tenantry, payer,
    powerless, biographical, trapped, local).

% Women holding dower or inheritance, who appear in the charter as objects of clauses 7 and 8 (dower, no forced remarriage) but not as 'free men' with standing. They are valuable to the crown and to wardens through marriage and wardship; their protections are granted by landlords' bargain rather than held as parties, and women without lands appear nowhere at all.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, widows_and_heiresses, excluded,
    powerless, biographical, constrained, local).

% Communities under royal protection as a fiscal resource, whose loans fund baronial and royal expenditure and whose debts clauses 10 and 11 regulate. They are named in the charter only as creditors whose claims are capped or deferred, never as parties with standing; the same decades bring massacre, heavy tallage, and expulsion in 1290. Their position marks the protection set's boundary: protection is what the king sells, not what the charter guarantees.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, jewish_communities_in_england, excluded,
    powerless, biographical, trapped, national).

% Reconstruct the charter's audience, enforcement, and meaning from plea rolls, chronicles, and the reissue record. They attest that 'free man' was tenurial in usage and that the settlement's beneficiaries were the landholding class, while also tracing the procedural forms that outlived it. Their reading determines what the modern public is told the charter was.
narrative_ontology:constraint_stakeholder(magna_carta_1215__baronial_privilege_reading, constitutional_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_1215__baronial_privilege_reading, landholding_baronage).
narrative_ontology:fixing_cost_class(magna_carta_1215__baronial_privilege_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles the standing grievance between the crown and the armed tenantry by fixing the feudal incidents (relief, wardship, marriage, amercement), requiring common counsel for scutage and the great tallages, and providing a lawful route of judgment by peers and the king's court instead of private war; it also secures the church's free elections. It coordinates the landholding elite and the crown; it does not coordinate the population governed by them.
% TRANSFER_FUNCTION: Moves fiscal and jurisdictional advantage within the elite: the crown's unilateral exactions are capped and regularized, baronial relief is fixed at ancient rates, heirs and widows' dowers are protected, and debts to Jewish lenders are regulated and in part redirected to the crown. The obligations of the lower tenantry and the unfree flow to their lords unchanged, and manorial and shrieval exactions continue to be collected from them.
% ABSENT_VOICES: The unfree tenantry, the free but unlanded, the townsmen who were allies but not parties, women without landholding standing, and the Jewish communities named only as creditors are not in the room at Runnymede and have no standing to complain of a breach. Their objection would be that the charter fixes the terms of their subjection without granting them any of its protections; their absence is the protection set's boundary, not an accident of the assembly.
% DISAPPEARANCE_RATIONALE: If the settlement vanished overnight in 1215, the barony would lose its caps on relief, wardship, and marriage and its consent to scutage; the crown's prerogative would expand, the church would lose its elections claim, and the negotiation would revert to war. The rearrangement is confined to the elite: the manorial order governing the unfree and unlanded would continue without the charter, so their lives would change little. The verdict is world_rearranges because arrangements among the named parties genuinely depend on it.
% FOUNDING_PROBLEM: The Angevin crown's arbitrary exercise of feudal and judicial power over its tenants-in-chief: relief and wardship at will, the sale of heiresses and widows in marriage, amercement without judgment, disseisin without trial, scutage and tallage without consent, and the financing of continental war through these means; alongside it, the church's claim to free elections.
% FOUNDING_PROBLEM_CORROBORATION: The crown's side is corroborated outside the beneficiary set by the papal bull of August 1215 annulling the charter as coerced and unlawful, and by the royal chancery's reissues, which dropped the security clause while retaining the fiscal clauses. The church's role is attested by Langton's mediation and the 1225 reissue under a minority government. Modern legal historians (Holt, Turner, Vincent) attest the tenurial reading and the narrow beneficiary set from plea-roll evidence. The excluded leave no attestation of their own: no villein, townsman, widow, or Jewish creditor testifies to the founding problem or its status. Whether the problem remains live is disputed: the feudal grievances are spent (tenures abolished in 1660), while the charter is still cited for a general rule of law.
narrative_ontology:disappearance_verdict(magna_carta_1215__baronial_privilege_reading, world_rearranges).
narrative_ontology:founding_problem_status(magna_carta_1215__baronial_privilege_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_1215__baronial_privilege_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_1215__baronial_privilege_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_1215__baronial_privilege_reading, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_1215__baronial_privilege_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(magna_carta_1215__baronial_privilege_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(magna_carta_1215__baronial_privilege_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled rope, from what the structure is, not from what the metrics are tuned to say. The arrangement does two things at once: it binds a king to limits without a standing superior (peers' judgment, common counsel, the church as guarantor), and it fixes the terms of subjection for everyone outside the contracting class while leaving their burdens intact. Extractiveness is 0.71 at the end of the interval: the constraint extracts from those bound by the order but outside the protection set, and hardly at all from the barony, which is net beneficiary. Suppression is 0.82: the manorial courts, distraint, amercement, and the sheriff's administration keep the excluded in place, and the barony's coercive capacity is what gave the settlement force. Theater is 0.45 at 1297: the repeated confirmations, especially the statutory confirmation exchanged for taxation, are part functional renegotiation and part ritual, while the substantive clauses were progressively narrowed and the symbolic charter increasingly carried the load. Accessibility collapse 0.6 and resistance 0.5: flight, borough custom, appeal to the king's court, and open disorder were real but bounded options; resistance was sporadic from the excluded and recurrent from the barony. All three temporal series share one grid (1215, 1217, 1225, 1258, 1265, 1297), so no metric is sampled on a different clock; the dip in suppression at 1217 records the demobilization of baronial enforcement after the annulment and the reissue without the security clause, and its later rise records the consolidation of the common-law and manorial apparatus.
 *
 * PERSPECTIVAL GAP:
 *   The same document reads differently from each seat. From the baron's, it is a lawful constitution: the king is bound by counsel and peers' judgment, and recourse is law rather than war. From the villein's, it is silent: labor services, merchet, and the lord's court continue unchanged, and the king's sheriff still enforces the lord's dues. From the crown's, it is a coerced limitation that the papacy annulled within months and that the reissues stripped of the security clause. From the historian's, it is a settlement whose procedural forms outlived its class content. The engine computes these divergences from the seat data; this reading does not average them into a single perspective.
 *
 * DIRECTIONALITY LOGIC:
 *   The baronage and the church hierarchy are the declared beneficiaries: the settlement caps their feudal incidents, protects their heirs and dowers, and grants the church free elections; their relation to the constraint is beneficiary-side, so their d is low. The crown is seated as agenda setter: it administers the order, seals, annuls, and reissues the charter, and is also the object of baronial enforcement; its position is genuinely dual, but its power to set terms dominates, so no override is authored and the fallback for the powerful atom is left to stand. Non-landholding commoners and the unfree tenantry are the targets: they are bound by the order the charter ratifies and receive none of its protections; they are declared victims, carry payer roles, and their tenurial and jurisdictional exits are trapped, which puts them near the full-target end. Widows and the Jewish communities are seated as excluded: they appear in the text as objects of clauses, not as parties with standing, and their position is neither benefit nor contract.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading guards against two mislabels. Against pure extraction: the settlement established durable procedural forms - common counsel, the taxation-consent linkage, peers' judgment, regularized writs - that outlived the barony's private advantage, so a snare classification would discard a real coordination function. Against pure coordination: the protection set is the contracting class, and the burdens of the order the charter ratified fell on those who could not contract, so a rope classification would mistake the elite's peace for a general one. Tangled rope holds both, and the temporal series lets the engine detect atrophy: if the procedural content is superseded while confirmation ritual continues and manorial extraction persists, theater rises and the constraint drifts toward piton without this reading having to assert it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the structural disagreement among the readings of the magna_carta_1215 kernel located?',
    'Read the sibling constraints (magna_carta_1215__universal_rights_reading, magna_carta_1215__living_document_reading) against this one and compare their declared protection sets, victim sets, and drift states.',
    'If the divergence is located in the extension of ''free man'', the sibling universal reading moves the excluded population from victim to beneficiary and lowers epsilon for them; if it is located in how meaning is fixed over time, only the drift state changes and the seat structure stays.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this story is one reading of the Magna Carta kernel; the readings differ on franchise extension and on how the text''s meaning is fixed.').

omega_variable(
    free_man_extension,
    'Did ''free man'' in clause 39 reach free commoners, or only those holding land in fee with standing in a lord''s court?',
    'Plea rolls and charter usage of liber homo across thirteenth-century records; Bracton''s account of status; town charters claiming the term; the 1217-1225 reissues'' language as applied to boroughs.',
    'A wider extension would reduce the extraction attributed to this constraint for commoners and shift the claimed type toward rope; a tenurial extension confirms the narrow protection set and the tangled-rope classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(free_man_extension, empirical, 'Whether the ''free man'' franchise is tenurial or personhood-based in the 1215 instrument.').

omega_variable(
    confirmation_function,
    'Were the repeated confirmations (1225, 1258, 1297) functional renegotiations or ritual theater?',
    'Compare the substantive clauses reissued and the political concessions (taxation consent) obtained at each confirmation against the enforcement actually available; a confirmation that wrested new fiscal concessions is functional, one that restated repealed protections is theater.',
    'If mostly theater, the theater ratio rises and the constraint drifts toward piton as the manorial order continues to carry the extraction; if functional, the tangled-rope reading is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(confirmation_function, empirical, 'Whether confirmation ceremonies carried real bargaining content or symbolic repetition.').

omega_variable(
    coordination_scope_vs_beneficiary_scope,
    'Does the narrow beneficiary set entail a narrow coordination function, or did the settlement produce procedural goods that reached beyond its parties?',
    'Trace which procedural forms (common counsel, peers'' judgment, regular writs) were actually used by non-barons in the thirteenth century - borough courts, free tenants'' pleas, ecclesiastical courts.',
    'If non-parties used the forms, the constraint''s coordination function is broader than its beneficiary set and extractiveness should be read as lower for those who gained; if not, the extraction reading holds with little remainder.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_scope_vs_beneficiary_scope, conceptual, 'Whether coordination benefit and beneficiary set coincide.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_1215__baronial_privilege_reading, 1215, 1300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t1215, magna_carta_1215__baronial_privilege_reading, theater_ratio, 1215, 0.15).
narrative_ontology:measurement(magn_tr_t1217, magna_carta_1215__baronial_privilege_reading, theater_ratio, 1217, 0.28).
narrative_ontology:measurement(magn_tr_t1225, magna_carta_1215__baronial_privilege_reading, theater_ratio, 1225, 0.32).
narrative_ontology:measurement(magn_tr_t1258, magna_carta_1215__baronial_privilege_reading, theater_ratio, 1258, 0.35).
narrative_ontology:measurement(magn_tr_t1265, magna_carta_1215__baronial_privilege_reading, theater_ratio, 1265, 0.38).
narrative_ontology:measurement(magn_tr_t1297, magna_carta_1215__baronial_privilege_reading, theater_ratio, 1297, 0.45).

% Extraction over time
narrative_ontology:measurement(magn_be_t1215, magna_carta_1215__baronial_privilege_reading, base_extractiveness, 1215, 0.68).
narrative_ontology:measurement(magn_be_t1217, magna_carta_1215__baronial_privilege_reading, base_extractiveness, 1217, 0.7).
narrative_ontology:measurement(magn_be_t1225, magna_carta_1215__baronial_privilege_reading, base_extractiveness, 1225, 0.7).
narrative_ontology:measurement(magn_be_t1258, magna_carta_1215__baronial_privilege_reading, base_extractiveness, 1258, 0.69).
narrative_ontology:measurement(magn_be_t1265, magna_carta_1215__baronial_privilege_reading, base_extractiveness, 1265, 0.7).
narrative_ontology:measurement(magn_be_t1297, magna_carta_1215__baronial_privilege_reading, base_extractiveness, 1297, 0.71).

% Suppression requirement over time
narrative_ontology:measurement(magn_su_t1215, magna_carta_1215__baronial_privilege_reading, suppression_requirement, 1215, 0.72).
narrative_ontology:measurement(magn_su_t1217, magna_carta_1215__baronial_privilege_reading, suppression_requirement, 1217, 0.68).
narrative_ontology:measurement(magn_su_t1225, magna_carta_1215__baronial_privilege_reading, suppression_requirement, 1225, 0.7).
narrative_ontology:measurement(magn_su_t1258, magna_carta_1215__baronial_privilege_reading, suppression_requirement, 1258, 0.76).
narrative_ontology:measurement(magn_su_t1265, magna_carta_1215__baronial_privilege_reading, suppression_requirement, 1265, 0.8).
narrative_ontology:measurement(magn_su_t1297, magna_carta_1215__baronial_privilege_reading, suppression_requirement, 1297, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_1215__baronial_privilege_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_1215__baronial_privilege_reading, magna_carta_1215__universal_rights_reading).
narrative_ontology:affects_constraint(magna_carta_1215__baronial_privilege_reading, magna_carta_1215__living_document_reading).

% DUAL FORMULATION NOTE:
% The Magna Carta 1215 kernel is decomposed into three readings of one text: baronial_privilege_reading (this file), universal_rights_reading, and living_document_reading. They share a referent but differ in the extension of 'free man' and in how the text's meaning is fixed over time, so they carry different extractiveness, different victim sets, and different drift states; they are linked as a constraint family rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
