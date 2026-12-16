% ============================================================================
% CONSTRAINT STORY: magna_carta_clause_39__feudal_prerogative_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_clause_39__feudal_prerogative_reading, []).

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
 *   constraint_id: magna_carta_clause_39__feudal_prerogative_reading
 *   human_readable: Magna Carta Clause 39 as Feudal Privilege: Judgment of Peers within the Lordly Order
 *   domain: legal/political/constitutional
 *
 * SUMMARY:
 *   Clause 39 of the 1215 Magna Carta provides that no 'free man' shall be
 *   seized, imprisoned, disseised, outlawed, or exiled, nor shall the king
 *   proceed against him, except by the lawful judgment of his peers or by the
 *   law of the land. This reading takes the clause to be a feudal instrument:
 *   'free man' is a status term for those holding land of the king or a lord
 *   and therefore having a court of peers; 'judgment of peers' is the
 *   jurisdiction of a lordly court over those of the same degree; 'the law of
 *   the land' is the customary law of the feudal order, not a universal code.
 *   The settlement preserves the crown's prerogative outside the enumerated
 *   acts (forest, wardship, purveyance, scutage, and the king's own justice),
 *   and its beneficiaries are the tenants-in-chief, the church, and free
 *   tenants, while the unfree remain outside the formula. Across 1215-1300
 *   the charter is annulled, reissued, confirmed, and ritually read, while
 *   its procedure is absorbed into the royal courts and its enforcement
 *   clause is dropped.
 *
 * KEY AGENTS:
 *   - england_crown: agenda setter (powerful/constrained) â grants, annuls, and reissues the charter; retains prerogative outside its enumeration
 *   - magna_carta_baronage: primary beneficiary and enforcer (organized/arbitrage) â dictates the settlement and collects its protections
 *   - english_church: beneficiary and broker (institutional/mobile) â clause 1 liberties; appeals to Rome
 *   - papal_curia: external agenda setter (institutional/mobile) â annuls and licenses the charter
 *   - lesser_free_tenants: secondary beneficiary (moderate/constrained) â protected free men without baronial leverage
 *   - unfree_peasantry: payer (powerless/trapped) â outside the 'free man' formula, bound to manorial jurisdiction
 *   - jewish_communities: excluded (powerless/trapped) â royal clients and creditors with no peer standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_clause_39__feudal_prerogative_reading, 0.38).
domain_priors:suppression_score(magna_carta_clause_39__feudal_prerogative_reading, 0.52).
domain_priors:theater_ratio(magna_carta_clause_39__feudal_prerogative_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_clause_39__feudal_prerogative_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(magna_carta_clause_39__feudal_prerogative_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(magna_carta_clause_39__feudal_prerogative_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_clause_39__feudal_prerogative_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(magna_carta_clause_39__feudal_prerogative_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_clause_39__feudal_prerogative_reading, tangled_rope).
narrative_ontology:human_readable(magna_carta_clause_39__feudal_prerogative_reading, "Magna Carta Clause 39 as Feudal Privilege: Judgment of Peers within the Lordly Order").
narrative_ontology:topic_domain(magna_carta_clause_39__feudal_prerogative_reading, "legal/political/constitutional").

domain_priors:requires_active_enforcement(magna_carta_clause_39__feudal_prerogative_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_clause_39__feudal_prerogative_reading, 'cf104f38-f617-4ee7-a266-9e5999cdc3bd').
narrative_ontology:cs_kernel_codification('cf104f38-f617-4ee7-a266-9e5999cdc3bd', fixed_text).
narrative_ontology:cs_authority_grounding('cf104f38-f617-4ee7-a266-9e5999cdc3bd', lineage).
narrative_ontology:cs_interpretation_layer_present('cf104f38-f617-4ee7-a266-9e5999cdc3bd').
narrative_ontology:cs_reading_relation('cf104f38-f617-4ee7-a266-9e5999cdc3bd', magna_carta_clause_39__liberal_due_process_reading, coexists_with).
narrative_ontology:cs_reading_relation('cf104f38-f617-4ee7-a266-9e5999cdc3bd', magna_carta_clause_39__originalist_limitation_reading, influences).
narrative_ontology:cs_axiom('cf104f38-f617-4ee7-a266-9e5999cdc3bd', foundational, liber_homo_is_a_status_term).
narrative_ontology:cs_axiom_status(liber_homo_is_a_status_term, holdable).
narrative_ontology:cs_axiom_grounding('cf104f38-f617-4ee7-a266-9e5999cdc3bd', liber_homo_is_a_status_term, empirically_contingent).
narrative_ontology:cs_axiom('cf104f38-f617-4ee7-a266-9e5999cdc3bd', foundational, prerogative_survives_outside_enumeration).
narrative_ontology:cs_axiom_status(prerogative_survives_outside_enumeration, holdable).
narrative_ontology:cs_axiom_grounding('cf104f38-f617-4ee7-a266-9e5999cdc3bd', prerogative_survives_outside_enumeration, conventional).
narrative_ontology:cs_axiom('cf104f38-f617-4ee7-a266-9e5999cdc3bd', secondary, peer_judgment_is_lordly_jurisdiction).
narrative_ontology:cs_axiom_status(peer_judgment_is_lordly_jurisdiction, holdable).
narrative_ontology:cs_axiom_grounding('cf104f38-f617-4ee7-a266-9e5999cdc3bd', peer_judgment_is_lordly_jurisdiction, conventional).
narrative_ontology:cs_axiom('cf104f38-f617-4ee7-a266-9e5999cdc3bd', secondary, baronial_distraint_enforces_the_charter).
narrative_ontology:cs_axiom_status(baronial_distraint_enforces_the_charter, overridden).
narrative_ontology:cs_axiom_grounding('cf104f38-f617-4ee7-a266-9e5999cdc3bd', baronial_distraint_enforces_the_charter, conventional).
narrative_ontology:cs_reference_frame('cf104f38-f617-4ee7-a266-9e5999cdc3bd', lordly_peer_judgment).
narrative_ontology:cs_drift_state('cf104f38-f617-4ee7-a266-9e5999cdc3bd', late_plantagenet_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('cf104f38-f617-4ee7-a266-9e5999cdc3bd', '').
narrative_ontology:cs_kernel_id(magna_carta_clause_39__feudal_prerogative_reading, magna_carta_clause_39).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__feudal_prerogative_reading, magna_carta_baronage).
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__feudal_prerogative_reading, english_church).
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__feudal_prerogative_reading, lesser_free_tenants).
narrative_ontology:constraint_victim(magna_carta_clause_39__feudal_prerogative_reading, unfree_peasantry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Grants the charter under baronial duress at Runnymede, obtains its annulment from Innocent III within months, and reissues it in 1216, 1217, and 1225 as the price of baronial loyalty and taxation. The clause binds the crown's power to seize land, imprison, or disseise free tenants without a court finding, but the forest, wardship, purveyance, scutage, and the king's own courts remain in its hands. Its exit is constrained: it cannot govern without the charter's legitimacy, yet it reads its prerogative into every gap, and Edward I confirms the charters and then seeks absolution from the confirmation in 1305.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__feudal_prerogative_reading, england_crown, agenda_setter,
    powerful, generational, constrained, national).

% The tenants-in-chief who imposed the charter and enforced it through the committee of twenty-five. They collect the substantive protections: limits on relief and wardship abuse, on amercement, on disseisin without judgment, and the tax-consent provisions. Their leverage is arbitrage-grade: they can fight, negotiate, switch allegiance to a French prince as they did in 1216, or trade confirmations for taxation. They administer the settlement only through the 1215 security clause, which the reissues drop.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__feudal_prerogative_reading, magna_carta_baronage, beneficiary,
    organized, biographical, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_clause_39__feudal_prerogative_reading, magna_carta_baronage, agenda_setter).

% Clause 1 guarantees the English Church's liberties and free elections. Archbishop Stephen Langton brokers between king and barons, and the church can appeal to the Roman curia when the crown resists. Every reissue confirms its liberties; its exit is the appeal to Rome, which makes it the most mobile of the domestic seats and the one whose interests are written into the charter's first article.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__feudal_prerogative_reading, english_church, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_clause_39__feudal_prerogative_reading, english_church, agenda_setter).

% Adjudicates the charter's validity from outside the realm: Innocent III annuls the 1215 issue as extorted and derogatory to royal dignity, and the legate Guala licenses its reissue in 1216-1217 in exchange for royal service and a crusading commitment. It collects the church's interests and the crown's obedience, bears none of the settlement's costs, and can reverse or license the arrangement at will. Its exit is mobile; it has no stake in an English baronial document beyond its effect on the church and the crusade.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__feudal_prerogative_reading, papal_curia, agenda_setter,
    institutional, civilizational, mobile, continental).

% Freeholders, knights, and men of means who are 'free men' without being barons. The 1216 and 1217 reissues speak of all free men, and the county court gives them judgment by peers in small tenures. They are protected against royal disseisin but still owe feudal incidents and still depend on the same lords' courts; their alternative to the king's justice is their lord's, which is not much of an alternative.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__feudal_prerogative_reading, lesser_free_tenants, beneficiary,
    moderate, biographical, constrained, regional).

% Villeins and bond tenants bound to the manor, outside the 'free man' formula. Their law of the land is the lord's court and manorial custom, not the king's common pleas, and in the century after the charter the royal courts increasingly refuse to inquire into villeinage. They carry the labor and renders that sustain the households and revenues on which the baronial settlement rests, and their only exit is flight, which the law pursues.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__feudal_prerogative_reading, unfree_peasantry, payer,
    powerless, generational, trapped, local).

% Under royal protection as the crown's clients and creditors, with no standing in the peer courts that clause 39 defines. The barons' program includes relief from debts owed to Jews, and clauses 10 and 11 protect Christian debtors' heirs. Through the interval their position narrows: the 1218 articles, the tallages of the 1240s, the Statute of Jewry in 1275, and the expulsion of 1290. They would have something to say about judgment by peers; they are not in the conversation.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__feudal_prerogative_reading, jewish_communities, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_clause_39__feudal_prerogative_reading, magna_carta_baronage).
narrative_ontology:fixing_cost_class(magna_carta_clause_39__feudal_prerogative_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Regularizes the resolution of disputes between the crown and the men who hold land of it: seizure, imprisonment, disseisin, outlawry, and exile are to follow a judgment in the court of the person's peers or the law of the land, which makes tenure, inheritance, and the crown's feudal revenue predictable for both sides.
% TRANSFER_FUNCTION: Moves procedural security and political leverage from the crown to the tenant-in-chief class and the church, and moves legitimacy and a fiscal settlement (relief, wardship, scutage, consent to taxation) from the barons to the crown. The unfree, who hold no land of the king and have no peers' court, transfer labor and renders to the same hierarchy without receiving its procedure.
% ABSENT_VOICES: Villeins and bond tenants, the Jewish communities under royal protection, women (present in the charter only through dower, wardship, and the restriction on their testimony in appeals of death), and townsmen without franchise would object that 'free man' excludes them. None was at Runnymede; they appear in the record only through manorial rolls, the Exchequer of the Jews, and the debt clauses that treat them as creditors rather than persons with standing.
% DISAPPEARANCE_RATIONALE: If clause 39 and its procedure vanished in 1215, the baronial grievance would remain, but the specific arrangements built on it would reorganize: the common pleas fixed at Westminster, the writ system for recovering land, amercement proportionality, and the political grammar of confirmed charters. The crown would recover its prerogative, the barons would rebel or bargain for a substitute, and the unfree would notice little, since their law of the land was the manor either way. The hierarchy survives; the procedural settlement does not.
% FOUNDING_PROBLEM: Angevin government had made royal seizure, imprisonment, amercement, and the sale of justice unpredictable: tenants-in-chief could be disseised on the king's writ, amerced at will, and charged relief and wardship at ruinous rates. The charter was built to bind the crown to a known procedure for the men who held of it.
% FOUNDING_PROBLEM_CORROBORATION: The crown's own conduct attests it from outside the beneficiary orders: John sought and obtained the papal annulment, and Edward I confirmed the charters and then procured absolution from the confirmation in 1305, which shows the king experienced the grievance as live. The repeated reissues and confirmations (1216, 1217, 1225, 1237, 1253, 1258, 1297) and the barons' wars attest it from the beneficiary side, and the villeinage rolls attest that for the unfree it was never addressed. No source outside the beneficiary orders claims the problem was dead.
narrative_ontology:disappearance_verdict(magna_carta_clause_39__feudal_prerogative_reading, world_rearranges).
narrative_ontology:founding_problem_status(magna_carta_clause_39__feudal_prerogative_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_clause_39__feudal_prerogative_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_clause_39__feudal_prerogative_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_clause_39__feudal_prerogative_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_clause_39__feudal_prerogative_reading_tests).
:- end_tests(magna_carta_clause_39__feudal_prerogative_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the constraint's operation, not the reading's normative assessment. Extractiveness is moderate and declines across the interval (0.48 to 0.38): the clause's protection is real but class-bound, and as its procedure is absorbed into the royal courts the arbitrary seizure of free tenants' land becomes more regular while the exclusion of the unfree hardens. Suppression is moderate (0.52): the coercion is not in the clause but in the hierarchy it presupposes, enforced episodically by war, annulment, and reissue, which is why the suppression series rises at 1215, 1249, and 1266 and falls in the minority and under Edward I. Theater rises from 0.10 to 0.45 as the charter becomes a twice-yearly ritual of legitimacy traded for taxation. Accessibility collapse (0.55) is middling: barons could rebel or bargain, but the alternative was another monarchy, and for the unfree the alternatives were flight or nothing. Resistance (0.55) is the barons' repeated refusal of the crown's prerogative and the crown's repeated refusal of the charter's limits. All three series share one six-point grid (1215, 1232, 1249, 1266, 1283, 1300) so no metric is sampled at a time where another is not.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the crown's position the charter is a coerced limitation on a prerogative held by divine right; from the barons' it is the enforcement of ancient custom against an innovating king; from the church's it is the guarantee of election freedom and a bargaining chip between the two; from the free tenant's it is a real but thin protection that still depends on his lord's court; from the villein's it is a boundary marker declaring who counts as a person in law, and it excludes him; from the Jewish community's it is a settlement among its debtors. The engine computes each seat's classification from the structural data; the reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The baronage, the church, and the free tenants are the declared beneficiaries: the clause's procedure runs to them, and their exit options (arbitrage for the barons, mobility for the church, constraint for the free tenants) modulate how far toward the beneficiary end each sits. The unfree are the declared bearers of the cost: excluded from the 'free man' formula, bound to manorial jurisdiction, trapped by law and custom, and therefore nearest the full-target end. The crown and the curia are agenda setters rather than beneficiaries: they administer or adjudicate the settlement, and their derived directionality falls between. The institutional atom aggregates two seats with genuinely different relationships (the English church, a direct clause 1 beneficiary, and the papal curia, an external adjudicator with no direct stake), so its derived value should be read as a blend rather than as either seat's true position; this is documented in an omega rather than patched with an override that would apply to both.
 *
 * MANDATROPHY ANALYSIS:
 *   The charter's 1215 mandate was baronial enforcement of a settlement against the crown, through the security clause's distraint. The reissues dropped that enforcement mechanism, and by 1300 the charter's function had migrated: its procedure was administered by the royal courts, its confirmations were traded for taxation, and its text was a recurring ritual of legitimacy. The enforcement design has atrophied while the constraint persists; the tangled-rope claim rests on the genuine coordination the procedure still performed in the royal courts and on the class-bound extraction it continued to underwrite, not on the survival of the baronial design.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the Clause 39 kernel does the evidence support: this feudal-privilege reading, the liberal due-process reading, or the originalist-limitation reading?',
    'Compare thirteenth-century plea rolls and the text of the 1215, 1217, and 1225 issues against the later interpretive tradition (Coke''s seventeenth-century reading) and against the use of the clause in actual litigation.',
    'If the feudal reading fails, the beneficiary set widens beyond the tenant-in-chief class and the extraction profile falls; if it holds, the universal-rights reading is a later construction layered on a class-bound instrument.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This constraint is one reading of kernel magna_carta_clause_39 (feudal_prerogative_reading); sibling readings are the liberal due-process and originalist-limitation readings, which disagree about the scope of ''liber homo'' and the referent of ''lex terrae''.').

omega_variable(
    liber_homo_extension,
    'Who counted as ''liber homo'' in 1215-1225 practice: only tenants-in-chief and peers, or also knights, townsmen, and women?',
    'Survey of thirteenth-century plea rolls and legal treatises (Bracton) on the standing of each class to invoke royal procedure.',
    'A broader extension would raise the beneficiary count and lower the extraction attributed to class exclusion; a narrower one would confirm the elite-only reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(liber_homo_extension, empirical, 'The boundary of the protected class determines how narrow the reading''s rights are.').

omega_variable(
    enforcement_locus,
    'Did the charter''s operative force come from baronial armed enforcement (the 1215 security clause) or from its absorption into royal-court procedure?',
    'Compare the frequency of charter-based pleas in the royal courts with the frequency of baronial confirmations and wars.',
    'If royal courts are the enforcement locus, the crown is the effective administrator and the baronage''s capture is less than the 1215 settlement implies; if armed baronial enforcement dominates, the constraint is closer to a baronial instrument.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_locus, empirical, 'Who actually enforces the charter determines the directionality of crown and baronage.').

omega_variable(
    villeinage_exclusion,
    'Did the ''free man'' formula and the growth of royal common pleas accelerate the exclusion of villeins from the king''s justice?',
    'Manorial and royal court records tracing pleas of villeinage and the development of the action of trespass against lords.',
    'If yes, the unfree are genuine bearers of the constraint''s cost and the tangled-rope classification is supported; if no, the extraction is diffuse and the constraint is closer to a rope among the free.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(villeinage_exclusion, empirical, 'Whether the class boundary in the clause produced concrete extraction from the unfree.').

omega_variable(
    institutional_atom_aggregation,
    'Is the institutional power atom''s derived directionality a faithful description of either the English church or the papal curia?',
    'Per-agent directionality analysis rather than per-atom aggregation, once the engine supports seat-level derivation.',
    'If the blend is misleading, the church''s beneficiary position is overstated and the curia''s adjudicating position understated, which would shift their seat classifications.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(institutional_atom_aggregation, conceptual, 'Two institutional seats with different structural relationships share one power atom, so the derived value is a blend.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_clause_39__feudal_prerogative_reading, 0, 85).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magna_carta_clause_39_feudal_tr_t0, magna_carta_clause_39__feudal_prerogative_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(magna_carta_clause_39_feudal_tr_t17, magna_carta_clause_39__feudal_prerogative_reading, theater_ratio, 17, 0.22).
narrative_ontology:measurement(magna_carta_clause_39_feudal_tr_t34, magna_carta_clause_39__feudal_prerogative_reading, theater_ratio, 34, 0.3).
narrative_ontology:measurement(magna_carta_clause_39_feudal_tr_t51, magna_carta_clause_39__feudal_prerogative_reading, theater_ratio, 51, 0.34).
narrative_ontology:measurement(magna_carta_clause_39_feudal_tr_t68, magna_carta_clause_39__feudal_prerogative_reading, theater_ratio, 68, 0.42).
narrative_ontology:measurement(magna_carta_clause_39_feudal_tr_t85, magna_carta_clause_39__feudal_prerogative_reading, theater_ratio, 85, 0.45).

% Extraction over time
narrative_ontology:measurement(magna_carta_clause_39_feudal_be_t0, magna_carta_clause_39__feudal_prerogative_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(magna_carta_clause_39_feudal_be_t17, magna_carta_clause_39__feudal_prerogative_reading, base_extractiveness, 17, 0.46).
narrative_ontology:measurement(magna_carta_clause_39_feudal_be_t34, magna_carta_clause_39__feudal_prerogative_reading, base_extractiveness, 34, 0.44).
narrative_ontology:measurement(magna_carta_clause_39_feudal_be_t51, magna_carta_clause_39__feudal_prerogative_reading, base_extractiveness, 51, 0.41).
narrative_ontology:measurement(magna_carta_clause_39_feudal_be_t68, magna_carta_clause_39__feudal_prerogative_reading, base_extractiveness, 68, 0.4).
narrative_ontology:measurement(magna_carta_clause_39_feudal_be_t85, magna_carta_clause_39__feudal_prerogative_reading, base_extractiveness, 85, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(magna_carta_clause_39_feudal_su_t0, magna_carta_clause_39__feudal_prerogative_reading, suppression_requirement, 0, 0.68).
narrative_ontology:measurement(magna_carta_clause_39_feudal_su_t17, magna_carta_clause_39__feudal_prerogative_reading, suppression_requirement, 17, 0.5).
narrative_ontology:measurement(magna_carta_clause_39_feudal_su_t34, magna_carta_clause_39__feudal_prerogative_reading, suppression_requirement, 34, 0.56).
narrative_ontology:measurement(magna_carta_clause_39_feudal_su_t51, magna_carta_clause_39__feudal_prerogative_reading, suppression_requirement, 51, 0.64).
narrative_ontology:measurement(magna_carta_clause_39_feudal_su_t68, magna_carta_clause_39__feudal_prerogative_reading, suppression_requirement, 68, 0.5).
narrative_ontology:measurement(magna_carta_clause_39_feudal_su_t85, magna_carta_clause_39__feudal_prerogative_reading, suppression_requirement, 85, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_clause_39__feudal_prerogative_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_clause_39__feudal_prerogative_reading, magna_carta_clause_39__liberal_due_process_reading).
narrative_ontology:affects_constraint(magna_carta_clause_39__feudal_prerogative_reading, magna_carta_clause_39__originalist_limitation_reading).

% DUAL FORMULATION NOTE:
% The kernel 'Magna Carta clause 39' decomposes into three readings with different epsilon: the feudal-prerogative reading (class-bound procedure within hierarchy), the liberal due-process reading (universal rights against arbitrary power), and the originalist-limitation reading (a list of 1215 abuses). They share a text and a referent but not a constraint: each has its own beneficiary set and its own extraction profile, so they are separate stories linked as one family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
