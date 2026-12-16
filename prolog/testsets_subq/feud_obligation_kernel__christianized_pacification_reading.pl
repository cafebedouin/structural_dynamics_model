% ============================================================================
% CONSTRAINT STORY: feud_obligation_kernel__christianized_pacification_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_feud_obligation_kernel__christianized_pacification_reading, []).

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
 *   constraint_id: feud_obligation_kernel__christianized_pacification_reading
 *   human_readable: Ecclesiastical Pacification of Blood Feud under Divine-Law Authority
 *   domain: religious/legal/medieval
 *
 * SUMMARY:
 *   In Latin Christendom between roughly the Peace of Charroux (989) and the
 *   consolidation of canonical procedure (to c. 1289), the blood feud
 *   remained a binding obligation of honor while the church taught that
 *   vengeance belongs to God alone and that coercive punishment is lent only
 *   to institutions he appoints. Bishops convened peace councils, imposed
 *   oaths, set penitential tariffs, and wielded excommunication and
 *   interdict, seeking the complete suppression of the vendetta through
 *   penitential discipline. This document is ONE reading of the feud
 *   obligation kernel (christianized_pacification_reading); the sibling
 *   readings treat the same kernel as stateless coordination or as a
 *   destructive extraction cycle, and they are separate constraints linked by
 *   network edges, not alternative measurements folded into this one. The
 *   interval 0-300 is read as years c. 989-1289 CE, one unit per year.
 *
 * KEY AGENTS:
 *   - latin_church_hierarchy: agenda setter and beneficiary (institutional/arbitrage) - administers penance and collects tithe and jurisdiction
 *   - monastic_landholders: beneficiary (organized/mobile) - receives gifts, land, and intercessory fees
 *   - royal_and_imperial_authorities: agenda setter with constrained exit (institutional) - claims delegated coercive authority against the papacy's rival claim
 *   - feuding_kinship_groups: primary target (powerful/identity_locked) - honor-bound avengers, penanced and tithed
 *   - knightly_retainers: target (moderate/trapped) - the men who do the killing and the penance
 *   - enserfed_peasantry: target (powerless/trapped) - bears war, tithe, and interdict without voice
 *   - women_of_feuding_houses: target and excluded (powerless/trapped) - peace pledges and heirs whose property is disposed of
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(feud_obligation_kernel__christianized_pacification_reading, 0.54).
domain_priors:suppression_score(feud_obligation_kernel__christianized_pacification_reading, 0.7).
domain_priors:theater_ratio(feud_obligation_kernel__christianized_pacification_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(feud_obligation_kernel__christianized_pacification_reading, extractiveness, 0.54).
narrative_ontology:constraint_metric(feud_obligation_kernel__christianized_pacification_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(feud_obligation_kernel__christianized_pacification_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(feud_obligation_kernel__christianized_pacification_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(feud_obligation_kernel__christianized_pacification_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(feud_obligation_kernel__christianized_pacification_reading, tangled_rope).
narrative_ontology:human_readable(feud_obligation_kernel__christianized_pacification_reading, "Ecclesiastical Pacification of Blood Feud under Divine-Law Authority").
narrative_ontology:topic_domain(feud_obligation_kernel__christianized_pacification_reading, "religious/legal/medieval").

domain_priors:requires_active_enforcement(feud_obligation_kernel__christianized_pacification_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(feud_obligation_kernel__christianized_pacification_reading, 'a3965472-a5ff-4f1b-baec-f2cb0d74ed01').
narrative_ontology:cs_kernel_codification('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', fixed_text).
narrative_ontology:cs_authority_grounding('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', lineage).
narrative_ontology:cs_interpretation_layer_present('a3965472-a5ff-4f1b-baec-f2cb0d74ed01').
narrative_ontology:cs_reading_relation('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', feud_obligation_kernel__stateless_coordination_reading, coexists_with).
narrative_ontology:cs_reading_relation('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', feud_obligation_kernel__extraction_cycle_reading, influences).
narrative_ontology:cs_axiom('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', foundational, vengeance_reserved_to_divine_judgment).
narrative_ontology:cs_axiom_status(vengeance_reserved_to_divine_judgment, holdable).
narrative_ontology:cs_axiom_grounding('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', vengeance_reserved_to_divine_judgment, theological).
narrative_ontology:cs_axiom('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', foundational, ecclesial_delegation_is_the_only_lawful_title_to_coercion).
narrative_ontology:cs_axiom_status(ecclesial_delegation_is_the_only_lawful_title_to_coercion, holdable).
narrative_ontology:cs_axiom_grounding('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', ecclesial_delegation_is_the_only_lawful_title_to_coercion, conventional).
narrative_ontology:cs_reference_frame('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', ecclesial_custody_of_legitimate_violence).
narrative_ontology:cs_drift_state('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', post_gregorian_reform, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('a3965472-a5ff-4f1b-baec-f2cb0d74ed01', '').
narrative_ontology:cs_kernel_id(feud_obligation_kernel__christianized_pacification_reading, feud_obligation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(feud_obligation_kernel__christianized_pacification_reading, latin_church_hierarchy).
narrative_ontology:constraint_beneficiary(feud_obligation_kernel__christianized_pacification_reading, monastic_landholders).
narrative_ontology:constraint_victim(feud_obligation_kernel__christianized_pacification_reading, feuding_kinship_groups).
narrative_ontology:constraint_victim(feud_obligation_kernel__christianized_pacification_reading, knightly_retainers).
narrative_ontology:constraint_victim(feud_obligation_kernel__christianized_pacification_reading, enserfed_peasantry).
narrative_ontology:constraint_victim(feud_obligation_kernel__christianized_pacification_reading, women_of_feuding_houses).
narrative_ontology:constraint_vindicates(feud_obligation_kernel__christianized_pacification_reading, divine_monopoly_on_coercive_punishment).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes peace councils, promulgates the prohibition of vengeance, sets penitential tariffs, and wields excommunication and interdict against lords who keep fighting. It draws tithes, oblations, jurisdictional fees, and a growing share of the cases that once went to kin or to the king's court. Its authority rests on the claim that coercive punishment belongs to God and is lent only to the institutions he appoints.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__christianized_pacification_reading, latin_church_hierarchy, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(feud_obligation_kernel__christianized_pacification_reading, latin_church_hierarchy, beneficiary).

% Receive land, mills, and oblations from lords seeking spiritual insurance for their wars and their peace-making alike; their intercessions, masses, and burial services are the currency of the penitential economy. Their estates are largely insulated from the vendetta, and they can accept gifts from whichever kin group prevails.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__christianized_pacification_reading, monastic_landholders, beneficiary,
    organized, generational, mobile, regional).

% Issue peace and truce ordinances, enforce them through their own courts and military power, and draw legitimacy from anointing and from presenting themselves as executors of divine peace. They compete with ecclesiastical courts for jurisdiction over violence and perjury, while the papacy contests their claim to delegate coercive authority during the investiture struggle.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__christianized_pacification_reading, royal_and_imperial_authorities, agenda_setter,
    institutional, generational, constrained, continental).

% Bound by honor to avenge injuries to kin, they face penance, excommunication, and interdict if they pursue the feud, while the church offers sanctuary, composition, and courts as the alternative. They pay tithes, penance commutations, and gifts for the spiritual protection they seek; their standing as honorable men is constituted through the very obligation the church criminalizes.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__christianized_pacification_reading, feuding_kinship_groups, payer,
    powerful, biographical, identity_locked, regional).

% Landless or thinly landed warriors whose livelihood depends on serving feuding lords and on plunder; they are the men actually penanced for the killings, sent on pilgrimage, or excommunicated. Entry into a lord's household or a monastery are their only real alternatives, and both depend on the favor of the lord or the abbot.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__christianized_pacification_reading, knightly_retainers, payer,
    moderate, biographical, trapped, local).

% Work the land that sustains both feuding lords and the ecclesiastical tithe. Nominally shielded by the peace of God, they are unprotected in practice; when war, penance costs, or an interdict fall on a district, they bear them without any voice in the councils that set the terms. Flight is punishable and their ties to the land are legal.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__christianized_pacification_reading, enserfed_peasantry, payer,
    powerless, biographical, trapped, local).

% Exchanged as peace pledges between feuding houses, exposed to retaliation, and often the heirs whose property both the feud and the church courts dispose of. They bear the costs of the vendetta and of the penance imposed to end it, but they are not seated in the councils that set the terms.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__christianized_pacification_reading, women_of_feuding_houses, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(feud_obligation_kernel__christianized_pacification_reading, women_of_feuding_houses, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(feud_obligation_kernel__christianized_pacification_reading, latin_church_hierarchy).
narrative_ontology:fixing_cost_class(feud_obligation_kernel__christianized_pacification_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Converts private vengeance into adjudicated settlement: a third party with moral authority offers sanctuary, composition payments, and penance in place of the kin group's self-help, which dampens cycles of reciprocal homicide and shields noncombatants and ecclesiastical property.
% TRANSFER_FUNCTION: Moves a tenth of agrarian produce, land, testamentary gifts, and money commutations from lords and their tenants to the church and monasteries; moves jurisdiction over violence, oath, and marriage from kin groups and lay courts to ecclesiastical courts.
% ABSENT_VOICES: The unfree peasantry and the women exchanged as peace pledges bear the costs of both the feud and the penance but sit in no council that sets the terms. Knights who rejected the peace were excommunicated rather than heard, and the imperial party argued in the investiture contest that the church was usurping a coercive authority Scripture also grants the sword, but that voice was kept out of the councils that defined legitimate violence.
% DISAPPEARANCE_RATIONALE: If the ecclesiastical peace machinery vanished overnight, tithe revenue, church courts, and monastic landholding would vanish with it; kin groups would resume unmediated vengeance, royal courts would absorb the jurisdictional space, and the penitential system that made medieval lordship legible as Christian would collapse. The arrangement is not a natural fact.
% FOUNDING_PROBLEM: Unchecked kin vengeance among armed elites threatened noncombatants, church property, and social reproduction at a time when no effective public authority could adjudicate disputes.
% FOUNDING_PROBLEM_CORROBORATION: The church hierarchy attests that the problem is still live (sin, violence, the need for spiritual correction). Lay chroniclers, royal jurists, and modern historians of the peace movement attest from outside the beneficiary set that the problem was substantially absorbed by royal justice and state monopolies on violence by the later Middle Ages, and that the church's own blessing of crusade and just war changed which violence it opposed. No party outside the beneficiaries attests that penitential discipline is what solved it.
narrative_ontology:disappearance_verdict(feud_obligation_kernel__christianized_pacification_reading, world_rearranges).
narrative_ontology:founding_problem_status(feud_obligation_kernel__christianized_pacification_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(feud_obligation_kernel__christianized_pacification_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(feud_obligation_kernel__christianized_pacification_reading, 'none', 1).
narrative_ontology:epsilon_provenance(feud_obligation_kernel__christianized_pacification_reading, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(feud_obligation_kernel__christianized_pacification_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(feud_obligation_kernel__christianized_pacification_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(feud_obligation_kernel__christianized_pacification_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.54: the apparatus moved a tithe of agrarian produce, land, testamentary gifts, and money commutations to the church while genuinely reducing elite homicide, so it is neither pure coordination nor pure extraction. Suppression is high (0.70) because the mechanisms were coercive and exitless: excommunication severed the sacraments and social standing, interdict suspended them for whole districts, and compulsory confession (1215) made the discipline internal. Theater is moderate (0.38): peace oaths were routinely broken and councils were sometimes armed farces, yet the penitential and judicial machinery did real work. Accessibility collapse (0.55) and resistance (0.50) reflect that alternatives survived - royal courts, negotiated composition, simple non-compliance - and nobles, the imperial party, and heretics actively resisted. All temporal series are authored on one shared grid (0, 60, 120, 180, 240, 300) so no metric is sampled at a point where another was not measured.
 *
 * PERSPECTIVAL GAP:
 *   From the episcopal seat this is pastoral coordination: helpless noncombatants are protected from vendetta and the sinner is corrected. From the feuding kin group's seat the same structure is an imposed spiritual penalty that criminalizes an honorable duty while collecting tithes and land. From the peasant seat both lord and priest extract, and the promised peace arrives mostly as penance costs and interdict. The engine computes these divergences from the declared roles, powers, and exits; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The church hierarchy and the monastic houses are the structural beneficiaries: they collect tithes, gifts, and court fees and control the rules (low d). The feuding kin groups are targets: they pay tithes and commutations and face excommunication, but they are powerful and can negotiate, so their d is high without reaching the extreme. Knightly retainers and the enserfed peasantry are the most fully targeted: powerless or nearly so, trapped, and bearing costs they did not choose (near-maximum d). Women of feuding houses are targeted and excluded at once. Royal and imperial authorities are agenda setters whose exit is constrained by the same church that crowns them, placing them nearer the middle than the church hierarchy.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate to end the feud outlived the conditions that justified its original form: royal and later state justice absorbed the coordination function while the penitential apparatus persisted as jurisdiction and revenue. Classifying the arrangement as tangled rope rather than pure snare prevents the error of treating the real reduction in elite homicide as mere cover; classifying it as tangled rope rather than pure rope prevents the error of treating the peace claim as the whole story when the beneficiaries include the very seats that set the penalties. The R5 answer pair (founding problem contested, world rearranges) is the diagnostic that keeps the origin story from being accepted at face value.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the feud obligation kernel is structurally correct: sin against divine law, self-enforcing coordination, or a destructive extraction cycle?',
    'Compare measured extraction flows and dispute outcomes across documented feud cases where the church was and was not a party; the readings are distinct frameworks over one kernel, so resolution needs independent evidence about who bore costs and who received them.',
    'If the coordination reading is correct, the church''s penitential layer is rent on a functioning self-help system; if the extraction reading is correct, feud and pacification are both extraction and the church only redirects it; this reading treats pacification as a genuine coordination gain carrying an extraction overlay.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Committer-axis under-determination between the three declared readings of feud_obligation_kernel.').

omega_variable(
    penance_vs_jurisdiction,
    'Was penitential discipline aimed at suppressing vengeance, or at expanding ecclesiastical jurisdiction and revenue?',
    'Compare church courts'' revenue and jurisdictional gains with the actual decline in feud violence in the same dioceses; examine whether penance tariffs tracked harm done or ability to pay.',
    'If tariffs track ability to pay, the extraction reading is strengthened and the peace claim becomes cover; if they track harm and successfully end feud cycles, the coordination claim is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(penance_vs_jurisdiction, empirical, 'Whether penance functioned as pacification or as revenue and jurisdiction.').

omega_variable(
    feud_decline_causation,
    'Did ecclesiastical pacification, or royal and later state centralization, actually end the blood feud?',
    'Regional comparison of feud persistence where church courts were strong versus where royal courts were strong, using Iceland, Frisia, and England as contrasting cases.',
    'If state consolidation is the cause, the church''s measured coordination is largely a placeholder and its extraction a transitional rent; if church courts suppressed feuds independently, the tangled-rope reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(feud_decline_causation, empirical, 'Causal attribution for the decline of the feud.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the measured suppression structural (excommunication, interdict, courts) or internalized (fear of hell, sacramental dependence)?',
    'Post-Reformation and post-secularization trajectories: if the penitential hold persists after coercive enforcement collapses, the suppression is substantially internalized.',
    'If internalized, effective suppression is higher than the institutional measure suggests and travels with the agent after institutional exit, raising the inertia risk for the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    spiritual_harm_commensurability,
    'Is spiritual peril a measurable harm, or a theological construct that makes the extraction legible only from inside the faith?',
    'Compare the penance system''s treatment of harm with lay compensation schedules (wergeld) for the same injuries; ask whether the spiritual sanction added anything for the injured party or only for the church''s claim on the offender.',
    'If spiritual peril is only internally legible, victim-set membership on this reading is ideological rather than measurable, and the extraction measured is the church''s claim on the penitent, not a service to the harmed kin.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(spiritual_harm_commensurability, conceptual, 'Whether the victim set''s spiritual peril is a real harm or an interpretive construct.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(feud_obligation_kernel__christianized_pacification_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(feud_tr_t0, feud_obligation_kernel__christianized_pacification_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(feud_tr_t60, feud_obligation_kernel__christianized_pacification_reading, theater_ratio, 60, 0.2).
narrative_ontology:measurement(feud_tr_t120, feud_obligation_kernel__christianized_pacification_reading, theater_ratio, 120, 0.25).
narrative_ontology:measurement(feud_tr_t180, feud_obligation_kernel__christianized_pacification_reading, theater_ratio, 180, 0.3).
narrative_ontology:measurement(feud_tr_t240, feud_obligation_kernel__christianized_pacification_reading, theater_ratio, 240, 0.34).
narrative_ontology:measurement(feud_tr_t300, feud_obligation_kernel__christianized_pacification_reading, theater_ratio, 300, 0.38).

% Extraction over time
narrative_ontology:measurement(feud_be_t0, feud_obligation_kernel__christianized_pacification_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(feud_be_t60, feud_obligation_kernel__christianized_pacification_reading, base_extractiveness, 60, 0.41).
narrative_ontology:measurement(feud_be_t120, feud_obligation_kernel__christianized_pacification_reading, base_extractiveness, 120, 0.44).
narrative_ontology:measurement(feud_be_t180, feud_obligation_kernel__christianized_pacification_reading, base_extractiveness, 180, 0.47).
narrative_ontology:measurement(feud_be_t240, feud_obligation_kernel__christianized_pacification_reading, base_extractiveness, 240, 0.51).
narrative_ontology:measurement(feud_be_t300, feud_obligation_kernel__christianized_pacification_reading, base_extractiveness, 300, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(feud_su_t0, feud_obligation_kernel__christianized_pacification_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(feud_su_t60, feud_obligation_kernel__christianized_pacification_reading, suppression_requirement, 60, 0.54).
narrative_ontology:measurement(feud_su_t120, feud_obligation_kernel__christianized_pacification_reading, suppression_requirement, 120, 0.59).
narrative_ontology:measurement(feud_su_t180, feud_obligation_kernel__christianized_pacification_reading, suppression_requirement, 180, 0.63).
narrative_ontology:measurement(feud_su_t240, feud_obligation_kernel__christianized_pacification_reading, suppression_requirement, 240, 0.67).
narrative_ontology:measurement(feud_su_t300, feud_obligation_kernel__christianized_pacification_reading, suppression_requirement, 300, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(feud_obligation_kernel__christianized_pacification_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(feud_obligation_kernel__christianized_pacification_reading, feud_obligation_kernel__stateless_coordination_reading).
narrative_ontology:affects_constraint(feud_obligation_kernel__christianized_pacification_reading, feud_obligation_kernel__extraction_cycle_reading).

% DUAL FORMULATION NOTE:
% The three stories are readings of one kernel, not one constraint with a measurement parameter. Their extractiveness values differ because each locates the extraction differently: this reading at the church's penitential-jurisdictional apparatus, the coordination reading at the feud's own self-help overhead, the extraction reading at the feud's depletion of productive capacity. Each has its own beneficiary and victim sets and its own stakeholder surface, and each is linked to the others by network edges.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
