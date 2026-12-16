% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-29
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading
 *   human_readable: Salic Prohibition as Revocable House Statute (Sovereign Override Reading)
 *   domain: constitutional_law/dynastic_succession/political_history
 *
 * SUMMARY:
 *   In 1713 the Habsburg house head Charles VI promulgated the Pragmatic
 *   Sanction, providing that the hereditary lands pass to his daughter Maria
 *   Theresa if the male line failed. The act presupposed that the Salic
 *   exclusion was a house statute the sovereign could amend, not an immutable
 *   law of nature or divinity: the archduchesses were made to accept it, the
 *   diets of the hereditary lands were brought to recognize it, and foreign
 *   powers were paid in privileges for guarantees. On Charles's death in 1740
 *   Maria Theresa succeeded; Bavaria, Saxony, Spain, and Prussia contested
 *   the inheritance, the imperial electors chose a Bavarian emperor in 1742,
 *   and the War of the Austrian Succession ran until 1748. Under this reading
 *   the sovereign's act is legitimate, the challengers are rebels against
 *   legitimate authority, and the war is a defensive war to protect dynastic
 *   continuity.
 *
 * KEY AGENTS:
 *   - habsburg_house_head: legislative agenda setter (institutional/constrained)
 *   - pragmatic_heir: designated female successor (powerful/identity_locked)
 *   - agnatic_claimants: Salic beneficiaries (powerful/mobile)
 *   - guarantor_powers: treaty guarantors and defectors (institutional/arbitrage)
 *   - imperial_electors: imperial constitutional body (organized/mobile)
 *   - salic_jurists: interpretive authority (organized/constrained)
 *   - dynastic_subjects: war taxpayers (powerless/trapped)
 *   - silesian_estates: excluded provincial estates (organized/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading, 0.68).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading, 0.74).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading, "Salic Prohibition as Revocable House Statute (Sovereign Override Reading)").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading, "constitutional_law/dynastic_succession/political_history").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading, 'd6b12381-519b-4e66-939c-f1bdda4c8c79').
narrative_ontology:cs_kernel_codification('d6b12381-519b-4e66-939c-f1bdda4c8c79', fixed_text).
narrative_ontology:cs_authority_grounding('d6b12381-519b-4e66-939c-f1bdda4c8c79', lineage).
narrative_ontology:cs_interpretation_layer_present('d6b12381-519b-4e66-939c-f1bdda4c8c79').
narrative_ontology:cs_reading_relation('d6b12381-519b-4e66-939c-f1bdda4c8c79', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('d6b12381-519b-4e66-939c-f1bdda4c8c79', salic_prohibition__cognatic_reversion_reading, coexists_with).
narrative_ontology:cs_axiom('d6b12381-519b-4e66-939c-f1bdda4c8c79', foundational, salic_prohibition_revocable_by_sovereign_act).
narrative_ontology:cs_axiom_status(salic_prohibition_revocable_by_sovereign_act, holdable).
narrative_ontology:cs_axiom_grounding('d6b12381-519b-4e66-939c-f1bdda4c8c79', salic_prohibition_revocable_by_sovereign_act, conventional).
narrative_ontology:cs_axiom('d6b12381-519b-4e66-939c-f1bdda4c8c79', secondary, dynastic_indivisibility_grounds_female_succession).
narrative_ontology:cs_axiom_status(dynastic_indivisibility_grounds_female_succession, holdable).
narrative_ontology:cs_axiom_grounding('d6b12381-519b-4e66-939c-f1bdda4c8c79', dynastic_indivisibility_grounds_female_succession, instrumental).
narrative_ontology:cs_reference_frame('d6b12381-519b-4e66-939c-f1bdda4c8c79', house_law_as_revisable_statute).
narrative_ontology:cs_drift_state('d6b12381-519b-4e66-939c-f1bdda4c8c79', contemporary_constitutional_monarchy, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('d6b12381-519b-4e66-939c-f1bdda4c8c79', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading, agnatic_claimants).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading, guarantor_powers).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading, imperial_electors).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading, pragmatic_heir).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading, dynastic_subjects).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading, pragmatic_heir).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading, dynastic_indivisibility_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Charles VI, and after 1740 Maria Theresa, holds the house's legislative seat. The head promulgates the Pragmatic Sanction in 1713, obtains the archduchesses' acceptance, bargains with the diets of the hereditary lands, and trades privileges for foreign guarantees. He can amend the house's succession rule but cannot leave the house whose rule it is; his act binds only if the agnates, the diets, and the guarantors accept it.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, habsburg_house_head, agenda_setter,
    institutional, generational, constrained, continental).

% Maria Theresa is named successor by the Sanction and inherits in 1740. She collects the inheritance but pays for it with war, a contested imperial title, and the loss of Silesia. Her claim is fused with her person: renouncing it would be renouncing who she is, so exit is not a move she can make.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, pragmatic_heir, payer,
    powerful, biographical, identity_locked, continental).
narrative_ontology:stakeholder_secondary_role(salic_prohibition__sovereign_override_reading, pragmatic_heir, beneficiary).

% The Bavarian, Saxon, and Spanish lines press their claims under the Salic exclusion. They collect whatever the prohibition or its contest can be made to yield: the imperial crown for Bavaria in 1742, Italian duchies for Spain, and leverage in every negotiation. They can press, bargain, or drop their claims as opportunity shifts.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, agnatic_claimants, beneficiary,
    powerful, generational, mobile, continental).

% Britain, the Dutch Republic, Russia, France, Prussia, and Spain sign guarantees of the Sanction. They are not a single interest: Britain subsidizes Austria to check France, France guarantees to restrain Austria and then joins the war, Prussia guarantees and then seizes Silesia. What they collect is the price of recognition: subsidies, trade, territory, and the balance of power. Their exit is the defection the guarantee itself makes available.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, guarantor_powers, beneficiary,
    institutional, generational, arbitrage, global).

% The electors of the Empire must recognize the imperial succession. They trade recognition of the Pragmatic Sanction for privileges, elect Charles Albert of Bavaria as Charles VII in 1742, and elect Francis Stephen in 1745. They collect concessions from every claimant who needs their vote and can shift that vote as the war shifts.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, imperial_electors, beneficiary,
    organized, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(salic_prohibition__sovereign_override_reading, imperial_electors, agenda_setter).

% House jurists and genealogists interpret the Lex Salica, prepare the pedigrees, and argue whether the Pragmatic Sanction is consistent with the house's constitution. They administer the interpretive layer on which the sovereign's authority depends, serve at the house's pleasure, and cannot leave the doctrinal order they interpret.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, salic_jurists, agenda_setter,
    organized, biographical, constrained, continental).

% The peasantry, towns, and taxpayers of the hereditary lands and the contested provinces pay the war taxes, supply recruits, and endure requisitions. They have no voice in the dynastic dispute and no exit from its costs; the succession is settled by the same war that consumes them.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, dynastic_subjects, payer,
    powerless, biographical, trapped, regional).

% The provincial estates of Silesia are the war's actual prize: they are not party to the dynastic dispute, but their allegiance and revenues are transferred from Vienna to Berlin in the settlement. They would object to the transfer; there is no seat for them in the succession council, and their province is traded by the powers that do have seats.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading, silesian_estates, excluded,
    organized, biographical, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(salic_prohibition__sovereign_override_reading, guarantor_powers).
narrative_ontology:fixing_cost_class(salic_prohibition__sovereign_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Determines a single legitimate successor to an undivided dynastic inheritance, preventing partition and civil war among collaterals; the Pragmatic Sanction extends the same function to a female heir when the male line fails.
% TRANSFER_FUNCTION: Moves the hereditary lands, titles, revenues, and military obligations of the Habsburg monarchy among dynastic claimants, and moves the war taxes and billets of the subjects to the armies and creditors of the powers that guarantee or contest the succession.
% ABSENT_VOICES: The provincial estates of Silesia, ceded without their consent; the female dynasts outside the designated line; and the ordinary subjects, who bear the war but have no seat in the dynastic council. They would object that the succession is settled over their heads.
% DISAPPEARANCE_RATIONALE: If the Salic claim had no force overnight, the Bavarian, Saxon, and Spanish pretensions would lose their legal cover, Maria Theresa's succession would be undisputed within the dynasty, the imperial election would proceed differently, and the Silesian war would be naked conquest rather than a succession war. Administration of the inheritance would rearrange; great-power competition would not vanish, so the rearrangement is real but narrower than the war's full scope.
% FOUNDING_PROBLEM: The composite Habsburg monarchy required a determinate successor to keep its lands undivided and its offices filled when the male line failed, without opening a war of succession among agnates.
% FOUNDING_PROBLEM_CORROBORATION: The diets of the hereditary lands attest the problem from outside the house's legislative seat: they accepted the Sanction as the price of their privileges and had no interest in a succession war. The guarantor powers attest it by treaty, but they are beneficiaries of the guarantee trade, so their attestation is discounted; the agnatic claimants' memorials attest it too, though they are also beneficiaries. The war itself is the strongest corroboration that the problem remained unsolved.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(salic_prohibition__sovereign_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.68: the prohibition, enforced against the sovereign's act, transfers the inheritance and the war's costs away from the designated heir and the subjects. Suppression is 0.74 because the arrangement's persistence from 1740 to 1748 depended on armies, not on consent. Theater is 0.58: the legal forms (pedigrees, memorials, guarantees) remained real, but an increasing share of activity defended great-power positions rather than the succession rule. Accessibility collapse is 0.55: the sovereign's act itself was a live alternative and the estates and powers retained choices. Resistance is 0.62: the Sanction was resistance to the prohibition, and the agnatic claims were resistance to the Sanction. The measurement series share one time grid (0, 7, 14, 21, 27, 30, 35) so every metric is authored at every point, and the final values equal the base scores. The claimed type is tangled_rope: a genuine coordination function (a determinate successor for an undivided inheritance) and an asymmetric extraction (the female line excluded, the subjects taxed for the enforcement) run through the same structure.
 *
 * PERSPECTIVAL GAP:
 *   From the house sovereign's seat the Sanction is a legitimate family settlement and the war is a rebellion; from the agnatic claimants' seat the Sanction is an ultra vires act and the Salic rule is the constitution; from the subjects' seat the whole legal quarrel is a war tax. The engine computes these divergences from power and exit options, not from the prose.
 *
 * DIRECTIONALITY LOGIC:
 *   The agnatic claimants, guarantor powers, and imperial electors are declared beneficiaries: they collect from the prohibition's enforcement (titles, territories, concessions), so their directionality sits near the beneficiary end. The pragmatic heir and the dynastic subjects are declared victims: they bear the war, so their directionality sits near the target end, and the heir's identity-locked exit pushes her further toward the target end than a mobile claimant. The house sovereign is neither declared beneficiary nor victim: it is the constrained legislator whose directionality sits in between. The jurists sit near symmetric, serving and being bound by the same doctrinal order.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (a determinate successor for an undivided inheritance) is live, not dead: the war is the proof. The legal form has drifted toward theater as the war becomes great-power competition, but the coordination function has not atrophied. Classifying as tangled_rope prevents two misreadings: pure coordination would ignore the asymmetric extraction from the female line and the war taxpayers; pure extraction would ignore the genuine coordination service a succession rule provides. The reading itself does not settle whether the Salic rule or power competition drives the extraction; that is an omega.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus_of_authority,
    'Is the Salic prohibition a revocable act of the house sovereign, an immutable dynastic mandate, or a Frankish rule never received in these territories?',
    'Compare the legal record of sovereign overrides (Pragmatic Sanction 1713, its acceptance by the archduchesses and diets, the Spanish auto acordado and its later reversals) against the record of agnatic enforcement and territorial reception of the Lex Salica.',
    'If revocable, the female heir is the legitimate successor and the agnatic claimants are rebels; if immutable, the sovereign''s act is ultra vires and the heir is a usurper; if never received, the prohibition is a foreign import and both other readings are misplaced.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus_of_authority, conceptual, 'Committer omega: this story is one reading of the salic_prohibition kernel; the sibling readings locate authority differently.').

omega_variable(
    pragmatic_sanction_binding_force,
    'Did the 1713 Pragmatic Sanction bind the agnates and the imperial constitution, or was it a unilateral house act that only the guarantee treaties made enforceable?',
    'Examine the internal Habsburg family pacts (the 1703 succession pact and the 1713 act), the acceptance oaths of the archduchesses and diets, and the treaty guarantees; compare with the legal memorials of Bavaria, Saxony, and Spain.',
    'If binding, the war is rebellion; if not, the war is legitimate enforcement of the house constitution and the Salic claim is a real legal title rather than a pretext.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pragmatic_sanction_binding_force, empirical, 'Whether the sovereign''s override carried legal force.').

omega_variable(
    salic_pretext_vs_cause,
    'Did the Salic succession principle cause the War of the Austrian Succession, or did it supply legal cover for great-power competition (Prussia''s Silesian conquest, Spanish-Italian ambitions)?',
    'Counterfactual comparison: Prussia''s claim rested on JÃ¼lich-Berg rather than Salic succession and Frederick invaded before any legal determination; correlate the claimants'' military objectives with their dynastic titles.',
    'If pretext, the measured extraction is largely great-power rent collection riding on a genuine coordination problem, supporting tangled_rope; if cause, the Salic rule itself is the extractive mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(salic_pretext_vs_cause, empirical, 'Whether the dynastic legal dispute drove the war or served as cover.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t0, salic_prohibition__sovereign_override_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(sali_tr_t7, salic_prohibition__sovereign_override_reading, theater_ratio, 7, 0.22).
narrative_ontology:measurement(sali_tr_t14, salic_prohibition__sovereign_override_reading, theater_ratio, 14, 0.28).
narrative_ontology:measurement(sali_tr_t21, salic_prohibition__sovereign_override_reading, theater_ratio, 21, 0.35).
narrative_ontology:measurement(sali_tr_t27, salic_prohibition__sovereign_override_reading, theater_ratio, 27, 0.45).
narrative_ontology:measurement(sali_tr_t30, salic_prohibition__sovereign_override_reading, theater_ratio, 30, 0.54).
narrative_ontology:measurement(sali_tr_t35, salic_prohibition__sovereign_override_reading, theater_ratio, 35, 0.58).

% Extraction over time
narrative_ontology:measurement(sali_be_t0, salic_prohibition__sovereign_override_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(sali_be_t7, salic_prohibition__sovereign_override_reading, base_extractiveness, 7, 0.42).
narrative_ontology:measurement(sali_be_t14, salic_prohibition__sovereign_override_reading, base_extractiveness, 14, 0.46).
narrative_ontology:measurement(sali_be_t21, salic_prohibition__sovereign_override_reading, base_extractiveness, 21, 0.5).
narrative_ontology:measurement(sali_be_t27, salic_prohibition__sovereign_override_reading, base_extractiveness, 27, 0.6).
narrative_ontology:measurement(sali_be_t30, salic_prohibition__sovereign_override_reading, base_extractiveness, 30, 0.66).
narrative_ontology:measurement(sali_be_t35, salic_prohibition__sovereign_override_reading, base_extractiveness, 35, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t0, salic_prohibition__sovereign_override_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(sali_su_t7, salic_prohibition__sovereign_override_reading, suppression_requirement, 7, 0.34).
narrative_ontology:measurement(sali_su_t14, salic_prohibition__sovereign_override_reading, suppression_requirement, 14, 0.4).
narrative_ontology:measurement(sali_su_t21, salic_prohibition__sovereign_override_reading, suppression_requirement, 21, 0.46).
narrative_ontology:measurement(sali_su_t27, salic_prohibition__sovereign_override_reading, suppression_requirement, 27, 0.62).
narrative_ontology:measurement(sali_su_t30, salic_prohibition__sovereign_override_reading, suppression_requirement, 30, 0.72).
narrative_ontology:measurement(sali_su_t35, salic_prohibition__sovereign_override_reading, suppression_requirement, 35, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(salic_prohibition__sovereign_override_reading, identity_coordination).
narrative_ontology:affects_constraint(salic_prohibition__sovereign_override_reading, salic_prohibition__immutable_mandate_reading).
narrative_ontology:affects_constraint(salic_prohibition__sovereign_override_reading, salic_prohibition__cognatic_reversion_reading).

% DUAL FORMULATION NOTE:
% The salic_prohibition kernel is decomposed into three readings, each a separate constraint with its own extractiveness and stakeholder structure: immutable_mandate (irrevocable natural or divine law), sovereign_override (revocable positive law subject to the sovereign), and cognatic_reversion (never properly received outside Frankish territories). This story is the sovereign_override reading and links to its siblings via affects_constraints. They are not the same constraint viewed from different angles: their beneficiary and victim structures and their extractiveness differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
