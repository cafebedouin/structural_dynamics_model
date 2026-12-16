% ============================================================================
% CONSTRAINT STORY: family_law_authority__hindu_dharmashastra_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_family_law_authority__hindu_dharmashastra_reading, []).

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
 *   constraint_id: family_law_authority__hindu_dharmashastra_reading
 *   human_readable: Sacramental Hindu Marriage Order under Dharmashastra Authority
 *   domain: religious governance / family law / comparative law
 *
 * SUMMARY:
 *   The Hindu dharmashastra reading treats marriage (vivaha) as a samskara: a
 *   sacrament constituting the householder stage of dharma, not a terminable
 *   agreement between parties. Validity is adjudicated by smriti texts and
 *   their commentaries, modified by regional custom: kanyadana, the saptapadi
 *   and related rites, caste endogamy, and the incorporation of the wife into
 *   the husband's household and ritual life. Property, ritual continuity
 *   through sons, and family alliance are transmitted through the
 *   institution, while the wife participates as the necessary ritual
 *   counterpart rather than as an autonomous contracting party. Statutory law
 *   has since layered divorce, widow remarriage, and coparcenary equality
 *   over the classical order, while retaining the ritual kernel as legal
 *   form. The referent assessed here is the standing arrangement as it
 *   actually operates, seen from within this reading: it genuinely
 *   coordinates household formation and ritual continuity, and it
 *   asymmetrically extracts from women, widows, and communities outside the
 *   varna order.
 *
 * KEY AGENTS:
 *   - dharmashastra_interpretive_lineages: agenda setter and beneficiary (organized/constrained) - interprets, certifies, and collects deference
 *   - hindu_marriage_act_administrators: statutory agenda setter (institutional/mobile) - preserves the ritual kernel while adding reform remedies
 *   - joint_family_coparceners: primary beneficiary (moderate/mobile) - receives dowry, labor, and property transmission
 *   - sacramental_wives: primary target (powerless/identity_locked) - bears ritual subordination and indissoluble identity
 *   - hindu_widows: target (powerless/trapped) - bears exclusion from remarriage, ritual, and property
 *   - avarna_dalit_communities: target and excluded (powerless/constrained) - bears caste-endogamy enforcement without a seat
 *   - civil_marriage_opters: excluded (moderate/arbitrage) - has legally exited at high social cost
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(family_law_authority__hindu_dharmashastra_reading, 0.62).
domain_priors:suppression_score(family_law_authority__hindu_dharmashastra_reading, 0.66).
domain_priors:theater_ratio(family_law_authority__hindu_dharmashastra_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(family_law_authority__hindu_dharmashastra_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(family_law_authority__hindu_dharmashastra_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(family_law_authority__hindu_dharmashastra_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(family_law_authority__hindu_dharmashastra_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(family_law_authority__hindu_dharmashastra_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(family_law_authority__hindu_dharmashastra_reading, tangled_rope).
narrative_ontology:human_readable(family_law_authority__hindu_dharmashastra_reading, "Sacramental Hindu Marriage Order under Dharmashastra Authority").
narrative_ontology:topic_domain(family_law_authority__hindu_dharmashastra_reading, "religious governance / family law / comparative law").

domain_priors:requires_active_enforcement(family_law_authority__hindu_dharmashastra_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(family_law_authority__hindu_dharmashastra_reading, '32ca664b-c79e-4cbf-9d6f-b877329c4820').
narrative_ontology:cs_kernel_codification('32ca664b-c79e-4cbf-9d6f-b877329c4820', fixed_text).
narrative_ontology:cs_authority_grounding('32ca664b-c79e-4cbf-9d6f-b877329c4820', lineage).
narrative_ontology:cs_interpretation_layer_present('32ca664b-c79e-4cbf-9d6f-b877329c4820').
narrative_ontology:cs_reading_relation('32ca664b-c79e-4cbf-9d6f-b877329c4820', family_law_authority__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('32ca664b-c79e-4cbf-9d6f-b877329c4820', family_law_authority__muslim_shariat_reading, coexists_with).
narrative_ontology:cs_reading_relation('32ca664b-c79e-4cbf-9d6f-b877329c4820', family_law_authority__parsi_zoroastrian_reading, coexists_with).
narrative_ontology:cs_reading_relation('32ca664b-c79e-4cbf-9d6f-b877329c4820', family_law_authority__secular_contractual_reading, influences).
narrative_ontology:cs_axiom('32ca664b-c79e-4cbf-9d6f-b877329c4820', foundational, marriage_is_samskara_not_contract).
narrative_ontology:cs_axiom_status(marriage_is_samskara_not_contract, holdable).
narrative_ontology:cs_axiom_grounding('32ca664b-c79e-4cbf-9d6f-b877329c4820', marriage_is_samskara_not_contract, theological).
narrative_ontology:cs_axiom('32ca664b-c79e-4cbf-9d6f-b877329c4820', foundational, sacramental_indissolubility).
narrative_ontology:cs_axiom_status(sacramental_indissolubility, overridden).
narrative_ontology:cs_axiom_grounding('32ca664b-c79e-4cbf-9d6f-b877329c4820', sacramental_indissolubility, deontological).
narrative_ontology:cs_axiom('32ca664b-c79e-4cbf-9d6f-b877329c4820', secondary, caste_endogamy_as_dharmic_validity_condition).
narrative_ontology:cs_axiom_status(caste_endogamy_as_dharmic_validity_condition, holdable).
narrative_ontology:cs_axiom_grounding('32ca664b-c79e-4cbf-9d6f-b877329c4820', caste_endogamy_as_dharmic_validity_condition, conventional).
narrative_ontology:cs_reference_frame('32ca664b-c79e-4cbf-9d6f-b877329c4820', sacramental_dharmic_marriage_order).
narrative_ontology:cs_drift_state('32ca664b-c79e-4cbf-9d6f-b877329c4820', post_statutory_codification_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('32ca664b-c79e-4cbf-9d6f-b877329c4820', '').
narrative_ontology:cs_kernel_id(family_law_authority__hindu_dharmashastra_reading, family_law_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(family_law_authority__hindu_dharmashastra_reading, joint_family_coparceners).
narrative_ontology:constraint_beneficiary(family_law_authority__hindu_dharmashastra_reading, dharmashastra_interpretive_lineages).
narrative_ontology:constraint_victim(family_law_authority__hindu_dharmashastra_reading, sacramental_wives).
narrative_ontology:constraint_victim(family_law_authority__hindu_dharmashastra_reading, hindu_widows).
narrative_ontology:constraint_victim(family_law_authority__hindu_dharmashastra_reading, avarna_dalit_communities).
narrative_ontology:constraint_vindicates(family_law_authority__hindu_dharmashastra_reading, dharma_as_householder_duty).
narrative_ontology:constraint_vindicates(family_law_authority__hindu_dharmashastra_reading, ritual_continuity_through_progeny).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hereditary pandit and commentator lineages attached to mathas, dharmasabhas, and caste councils. They interpret smriti texts and their commentaries, certify the ritual validity of unions, prescribe expiations, and adjudicate disputed marriages. Dakshina, patronage, and social deference flow to them from families who need certification. Statutory courts have taken most of their formal jurisdiction, but they remain decisive for ritual standing and for most wedding practice.
narrative_ontology:constraint_stakeholder(family_law_authority__hindu_dharmashastra_reading, dharmashastra_interpretive_lineages, agenda_setter,
    organized, generational, constrained, national).

% Courts, registrars, and the statutory Hindu marriage framework. They retain the ritual kernel as legal form (the saptapadi remains a requirement for a valid Hindu marriage) while layering divorce, maintenance, and coparcenary equality over it. Their authority is funded by the state, and they can reform the order they administer without bearing the ritual or familial costs it imposes.
narrative_ontology:constraint_stakeholder(family_law_authority__hindu_dharmashastra_reading, hindu_marriage_act_administrators, agenda_setter,
    institutional, generational, mobile, national).

% Members of the Hindu undivided family holding ancestral property and the household's ritual capital. Dowry, the bride's labor, and her ritual service flow into this household; property is transmitted along it; a son secures funerary continuity. They carry real obligations (hosting the wife, providing for offspring, financing weddings), but the net material flow is toward them, and they can partition and leave.
narrative_ontology:constraint_stakeholder(family_law_authority__hindu_dharmashastra_reading, joint_family_coparceners, beneficiary,
    moderate, biographical, mobile, local).

% Women married through the samskara, understood as kanyadana into the husband's family. They enact the rites that make the union dharmically valid, move into the conjugal household, and assume pativrata duties in which the husband's ritual standing is bound up with their conduct. Classically they could not dissolve the marriage; today they may invoke statutory divorce, but ritual identity, family pressure, and the stigma of leaving still bind them.
narrative_ontology:constraint_stakeholder(family_law_authority__hindu_dharmashastra_reading, sacramental_wives, payer,
    powerless, biographical, identity_locked, local).

% Women whose husbands have died. Classically barred from remarriage, excluded from auspicious ritual, subjected to ascetic regimes, and often denied a share of the husband's property by his kin, with immolation as the extreme historical case. Statutory law has lifted the formal bars, but social restriction, poverty, and kin pressure persist, particularly where they depend on the husband's family for shelter.
narrative_ontology:constraint_stakeholder(family_law_authority__hindu_dharmashastra_reading, hindu_widows, payer,
    powerless, biographical, trapped, local).

% Communities placed outside the varna order, whose marriages lack the sacramental standing of the twice-born and whose ritual labor is required but treated as polluting. They bear the enforcement costs of caste endogamy: segregation, economic exclusion, and violence against inter-caste couples. They have no seat in the interpretive conversation that defines valid marriage; Dalit and Ambedkarite movements have pressed civil marriage and religious conversion as exits.
narrative_ontology:constraint_stakeholder(family_law_authority__hindu_dharmashastra_reading, avarna_dalit_communities, payer,
    powerless, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(family_law_authority__hindu_dharmashastra_reading, avarna_dalit_communities, excluded).

% Couples who marry under the Special Marriage Act rather than the sacramental rites: inter-caste, inter-religious, or consciously secular. They hold a legal exit from the dharmic order, but they forfeit its ritual standing and often face family rupture, surveillance, and violence. They remain a small minority and are outside the conversation that defines the sacramental order.
narrative_ontology:constraint_stakeholder(family_law_authority__hindu_dharmashastra_reading, civil_marriage_opters, excluded,
    moderate, biographical, arbitrage, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(family_law_authority__hindu_dharmashastra_reading, joint_family_coparceners).
narrative_ontology:fixing_cost_class(family_law_authority__hindu_dharmashastra_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes the householder unit through which offspring are legitimized, property is transmitted across generations, mutual care obligations between spouses and kin are made enforceable, and funerary ritual continuity is secured within a caste-stratified agrarian society.
% TRANSFER_FUNCTION: Moves a bride's labor, fertility, and ritual status into the husband's household; moves dowry and gifts from the bride's family toward the groom's; consolidates ancestral property along the male lineage (and, since 2005, to daughters as coparceners); confers ritual standing on correctly allied families and withholds it from those outside the varna order.
% ABSENT_VOICES: Avarna and Dalit communities are structurally outside the sacramental order and would reject caste endogamy as a condition of dharmic validity; widows historically had no seat in the conversation that fixed their exclusion from remarriage and property; women are governed as objects of kanyadana rather than as parties. In the post-statutory era these voices enter through constitutional courts, feminist legal organizations, and Dalit movements rather than through the interpretive lineages.
% DISAPPEARANCE_RATIONALE: Wedding ritual, family property transmission, caste alliance networks, and the statutory provisions keyed to the ritual (the saptapadi as a legal formality) are all organized around this order. If it vanished overnight, the statutory code would lose its ritual referent, caste alliance networks would reconstitute on other grounds, and the obligations of maintenance and legitimacy would have to be rebuilt from contract or state regulation.
% FOUNDING_PROBLEM: How to regulate sexual union, the legitimacy of offspring, property succession, and ritual continuity across generations in a caste-stratified agrarian society where the household is the primary economic and ritual unit.
% FOUNDING_PROBLEM_CORROBORATION: The interpretive lineages attest the problem from within, but they are themselves beneficiaries of the order, so their attestation is not independent. Outside the beneficiary set, colonial administrators and anthropologists documented the property and ritual functions, and contemporary family-law scholarship, Dalit critique, and feminist legal analysis dispute which components remain necessary and which are rent-bearing residue.
narrative_ontology:disappearance_verdict(family_law_authority__hindu_dharmashastra_reading, world_rearranges).
narrative_ontology:founding_problem_status(family_law_authority__hindu_dharmashastra_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(family_law_authority__hindu_dharmashastra_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(family_law_authority__hindu_dharmashastra_reading, 'none', 1).
narrative_ontology:epsilon_provenance(family_law_authority__hindu_dharmashastra_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(family_law_authority__hindu_dharmashastra_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(family_law_authority__hindu_dharmashastra_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(family_law_authority__hindu_dharmashastra_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62: the arrangement transfers property, labor, and status along gender and caste lines, but it also delivers enforceable maintenance, legitimacy, and ritual meaning, so it is not pure extraction. Suppression is 0.66 because persistence has depended on caste councils, family sanction, and control of women's exit, though statutory agencies have displaced much of that enforcement. Theater is 0.38: ritual elaboration is growing while classical adjudicative function shrinks. Accessibility collapse is 0.55 (civil marriage and cohabitation exist but are socially costly) and resistance is 0.52 (reform movements, feminist litigation, Dalit critique, individual exit). The claimed type is my structural judgment, tangled_rope, authored independently of the metrics; I did not tune either to match the other, and where the engine's computation diverges from the claim, the divergence is the finding. The series share one time grid (0, 14, 28, 42, 56, 70), spanning the post-codification era: extractiveness declines modestly as statutory rights erode the extraction; theater rises as wedding display grows relative to adjudicative function; suppression requirement declines as enforcement migrates from caste councils to state agencies, with honor violence persisting as the residue.
 *
 * PERSPECTIVAL GAP:
 *   The seats do not experience the same constraint. For the coparceners and interpretive lineages it is legitimate transmission and dharma; for sacramental wives it is an identity-locked role binding their ritual standing to their husband's; for widows it is exclusion and dependency; for avarna communities it is a boundary enforced against them with violence; for civil-marriage opters it is an order they have left at high social cost. The engine computes each seat from the structural data; I only describe the situations.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (coparceners, interpretive lineages) sit near the beneficiary end: the arrangement subsidizes their property, status, and ritual authority. Victims (wives, widows, avarna communities) sit near the target end: they bear the costs and have locked, trapped, or constrained exits. The statutory administrators are neither target nor beneficiary: the automatic derivation would place a mobile institutional actor at the beneficiary end simply because it is not a victim, so I override the institutional power atom to d=0.5 to record a regulatory overlay that both preserves and reforms the order.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding functions are mixed. Household formation, legitimacy, maintenance, and ritual continuity remain live problems the institution still addresses. The caste-endogamy and ritual-status component is the one whose mandate is most plausibly dead: it persists through family pressure and social inertia while its dharmic justification has been voided in law and contested by reform movements. I mark the founding problem contested rather than dead because the parties themselves dispute which component is live, and because the coordination delivered is real rather than cover: hence tangled_rope, not snare, but also not rope, since the same structure transfers property, labor, and status asymmetrically and is held in place by active enforcement. Coalition power for the powerless seats is visible historically in Dalit and women's movements, which have repeatedly shifted the statutory order.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    family_law_kernel_reading_scope,
    'This constraint is one reading (hindu_dharmashastra_reading) of the family_law_authority kernel; which structural elements are reading-specific versus shared across the sibling readings?',
    'Pairwise comparison of the sibling constraint stories on extractiveness, beneficiary/victim sets, and exit options for the governed.',
    'If the extraction profile is shared across all readings, it belongs to the kernel (state-recognized marriage authority) rather than to this reading; if it is specific to this one, caste endogamy and joint-family property are the distinguishing extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(family_law_kernel_reading_scope, conceptual, 'Reading-specific vs kernel-shared structure in the dharmic marriage reading.').

omega_variable(
    sacramental_vs_statutory_authority,
    'Post-codification, does operative authority over Hindu marriage lie with the dharmic interpretive lineages or with the statutory framework that retains the ritual requirements while adding divorce and inheritance rights?',
    'Examination of case law and practice on ritual validity disputes, divorce and maintenance, and the continuing jurisdiction of caste councils.',
    'If statutory authority dominates, extractiveness should be assessed against the reformed legal order; if dharmic authorities dominate in practice, against the classical order. The difference changes the metric profile substantially.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sacramental_vs_statutory_authority, empirical, 'Which authority actually governs the standing arrangement today.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression borne by sacramental wives structural (economic dependency, joint-family residence, legal barriers) or internalized (pativrata identity, ritual merit framing)?',
    'Post-exit trajectory: whether suppression persists after women leave the sacramental marriage, tracked through destitution rates, remarriage stigma, and identity persistence.',
    'If internalized, suppression survives legal exit and the effective suppression is higher than the statutory measure suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression in the sacramental marital role.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(family_law_authority__hindu_dharmashastra_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fami_tr_t0, family_law_authority__hindu_dharmashastra_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(fami_tr_t14, family_law_authority__hindu_dharmashastra_reading, theater_ratio, 14, 0.3).
narrative_ontology:measurement(fami_tr_t28, family_law_authority__hindu_dharmashastra_reading, theater_ratio, 28, 0.33).
narrative_ontology:measurement(fami_tr_t42, family_law_authority__hindu_dharmashastra_reading, theater_ratio, 42, 0.35).
narrative_ontology:measurement(fami_tr_t56, family_law_authority__hindu_dharmashastra_reading, theater_ratio, 56, 0.37).
narrative_ontology:measurement(fami_tr_t70, family_law_authority__hindu_dharmashastra_reading, theater_ratio, 70, 0.38).

% Extraction over time
narrative_ontology:measurement(fami_be_t0, family_law_authority__hindu_dharmashastra_reading, base_extractiveness, 0, 0.78).
narrative_ontology:measurement(fami_be_t14, family_law_authority__hindu_dharmashastra_reading, base_extractiveness, 14, 0.74).
narrative_ontology:measurement(fami_be_t28, family_law_authority__hindu_dharmashastra_reading, base_extractiveness, 28, 0.7).
narrative_ontology:measurement(fami_be_t42, family_law_authority__hindu_dharmashastra_reading, base_extractiveness, 42, 0.67).
narrative_ontology:measurement(fami_be_t56, family_law_authority__hindu_dharmashastra_reading, base_extractiveness, 56, 0.64).
narrative_ontology:measurement(fami_be_t70, family_law_authority__hindu_dharmashastra_reading, base_extractiveness, 70, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(fami_su_t0, family_law_authority__hindu_dharmashastra_reading, suppression_requirement, 0, 0.8).
narrative_ontology:measurement(fami_su_t14, family_law_authority__hindu_dharmashastra_reading, suppression_requirement, 14, 0.76).
narrative_ontology:measurement(fami_su_t28, family_law_authority__hindu_dharmashastra_reading, suppression_requirement, 28, 0.72).
narrative_ontology:measurement(fami_su_t42, family_law_authority__hindu_dharmashastra_reading, suppression_requirement, 42, 0.7).
narrative_ontology:measurement(fami_su_t56, family_law_authority__hindu_dharmashastra_reading, suppression_requirement, 56, 0.68).
narrative_ontology:measurement(fami_su_t70, family_law_authority__hindu_dharmashastra_reading, suppression_requirement, 70, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(family_law_authority__hindu_dharmashastra_reading, identity_coordination).
narrative_ontology:affects_constraint(family_law_authority__hindu_dharmashastra_reading, family_law_authority__christian_canonical_reading).
narrative_ontology:affects_constraint(family_law_authority__hindu_dharmashastra_reading, family_law_authority__muslim_shariat_reading).
narrative_ontology:affects_constraint(family_law_authority__hindu_dharmashastra_reading, family_law_authority__parsi_zoroastrian_reading).
narrative_ontology:affects_constraint(family_law_authority__hindu_dharmashastra_reading, family_law_authority__secular_contractual_reading).

% DUAL FORMULATION NOTE:
% The family_law_authority kernel decomposes into five linked constraint stories, one per declared reading. Each member is an independent constraint with a single invariant extractiveness value in its own referent; the links exist only for contamination-propagation analysis, since a legitimacy shock to one personal-law regime (e.g. constitutional review of a ritual requirement) propagates to the others through the common statutory framework that recognizes them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(family_law_authority__hindu_dharmashastra_reading, institutional, 0.5).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
