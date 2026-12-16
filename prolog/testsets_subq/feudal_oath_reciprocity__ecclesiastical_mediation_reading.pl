% ============================================================================
% CONSTRAINT STORY: feudal_oath_reciprocity__ecclesiastical_mediation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-30
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_feudal_oath_reciprocity__ecclesiastical_mediation_reading, []).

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
 *   constraint_id: feudal_oath_reciprocity__ecclesiastical_mediation_reading
 *   human_readable: Sacramental Feudal Oath under Ecclesiastical Mediation
 *   domain: legal/historical/religious-institutional
 *
 * SUMMARY:
 *   One reading of the feudal oath as a contested kernel: the oath understood
 *   as a sacramental act whose binding force is charity, interpreted by the
 *   church and enforced in the courts Christian. The reading's structural
 *   claim is that ecclesiastical mediation does limit secular extraction (a
 *   lord who breaks faith is a sinner, can be excommunicated, and can have
 *   his men released from homage) while the same mediation gives the church
 *   its own share of the extraction (tithes, fiefs, court fees, and the power
 *   to define sin). It is authored as a single invariant constraint: the
 *   sibling readings are other constraints with their own extractiveness, not
 *   other angles on this one. The claim/metric gap is deliberate: the
 *   reading's self-description is coordination under charity, while the
 *   authored metrics describe a substantially extractive, actively enforced
 *   arrangement that the engine may classify below that self-description.
 *
 * KEY AGENTS:
 *   - episcopal_ordinaries: interpretive agenda-setter and beneficiary (institutional/constrained) - administers the sacrament, holds the courts, collects tithes and fees
 *   - territorial_lords: beneficiary and constrained target (powerful/constrained) - receives sworn service, bound by theological limits
 *   - vassal_knights: beneficiary and payer (moderate/identity_locked) - bound in honor, protected in tenure
 *   - peasant_tenants: primary target (powerless/trapped) - bears labor dues, tithe and court fees, not a party to the oath
 *   - heretical_communities: target and excluded (powerless/trapped) - bears inquisition and confiscation for disputing the mediation
 *   - papal_curia: higher-level agenda-setter (institutional/constrained) - claims jurisdiction over oaths and vows
 *   - canon_lawyers: interpretive specialist and beneficiary (organized/mobile) - the movable workforce of the interpretive monopoly
 *   - royal_monarch: competing agenda-setter (institutional/arbitrage) - chooses between forums
 *   - heiresses_and_widows: excluded (moderate/constrained) - inherit tenure without voice in the oath
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 0.52).
domain_priors:suppression_score(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 0.6).
domain_priors:theater_ratio(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(feudal_oath_reciprocity__ecclesiastical_mediation_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__ecclesiastical_mediation_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__ecclesiastical_mediation_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(feudal_oath_reciprocity__ecclesiastical_mediation_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__ecclesiastical_mediation_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(feudal_oath_reciprocity__ecclesiastical_mediation_reading, tangled_rope).
narrative_ontology:human_readable(feudal_oath_reciprocity__ecclesiastical_mediation_reading, "Sacramental Feudal Oath under Ecclesiastical Mediation").
narrative_ontology:topic_domain(feudal_oath_reciprocity__ecclesiastical_mediation_reading, "legal/historical/religious-institutional").

domain_priors:requires_active_enforcement(feudal_oath_reciprocity__ecclesiastical_mediation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 'a69c6d48-2170-4529-bc83-ec512ac4235e').
narrative_ontology:cs_kernel_codification('a69c6d48-2170-4529-bc83-ec512ac4235e', fixed_text).
narrative_ontology:cs_authority_grounding('a69c6d48-2170-4529-bc83-ec512ac4235e', lineage).
narrative_ontology:cs_interpretation_layer_present('a69c6d48-2170-4529-bc83-ec512ac4235e').
narrative_ontology:cs_reading_relation('a69c6d48-2170-4529-bc83-ec512ac4235e', feudal_oath_reciprocity__lord_extraction_reading, influences).
narrative_ontology:cs_reading_relation('a69c6d48-2170-4529-bc83-ec512ac4235e', feudal_oath_reciprocity__vassal_coordination_reading, coexists_with).
narrative_ontology:cs_axiom('a69c6d48-2170-4529-bc83-ec512ac4235e', foundational, sacramental_oath_binds_conscience).
narrative_ontology:cs_axiom_status(sacramental_oath_binds_conscience, holdable).
narrative_ontology:cs_axiom_grounding('a69c6d48-2170-4529-bc83-ec512ac4235e', sacramental_oath_binds_conscience, theological).
narrative_ontology:cs_axiom('a69c6d48-2170-4529-bc83-ec512ac4235e', foundational, charitable_dominium_limits_exaction).
narrative_ontology:cs_axiom_status(charitable_dominium_limits_exaction, holdable).
narrative_ontology:cs_axiom_grounding('a69c6d48-2170-4529-bc83-ec512ac4235e', charitable_dominium_limits_exaction, deontological).
narrative_ontology:cs_reference_frame('a69c6d48-2170-4529-bc83-ec512ac4235e', sacramental_fides_under_canonical_jurisdiction).
narrative_ontology:cs_drift_state('a69c6d48-2170-4529-bc83-ec512ac4235e', high_medieval_canonical_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a69c6d48-2170-4529-bc83-ec512ac4235e', '').
narrative_ontology:cs_kernel_id(feudal_oath_reciprocity__ecclesiastical_mediation_reading, feudal_oath_reciprocity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__ecclesiastical_mediation_reading, episcopal_ordinaries).
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__ecclesiastical_mediation_reading, territorial_lords).
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__ecclesiastical_mediation_reading, vassal_knights).
narrative_ontology:constraint_victim(feudal_oath_reciprocity__ecclesiastical_mediation_reading, peasant_tenants).
narrative_ontology:constraint_victim(feudal_oath_reciprocity__ecclesiastical_mediation_reading, heretical_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__ecclesiastical_mediation_reading, canon_lawyers).
narrative_ontology:constraint_victim(feudal_oath_reciprocity__ecclesiastical_mediation_reading, territorial_lords).
narrative_ontology:constraint_victim(feudal_oath_reciprocity__ecclesiastical_mediation_reading, vassal_knights).
narrative_ontology:constraint_vindicates(feudal_oath_reciprocity__ecclesiastical_mediation_reading, episcopal_jurisdiction_over_oaths).
narrative_ontology:constraint_vindicates(feudal_oath_reciprocity__ecclesiastical_mediation_reading, charitable_limitation_of_dominium).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bishops and abbots administer the sacrament of homage, sit as judges in the courts Christian where oath-breaking is pleaded, and preach charity to lords as a duty. They also hold fiefs from kings and lay lords, collect tithes, procurations and court fees, and are themselves bound by homage. Their jurisdiction lasts only while lords accept it, so they cannot press the moral limit further than the lords will bear.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, episcopal_ordinaries, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__ecclesiastical_mediation_reading, episcopal_ordinaries, beneficiary).

% Receive sworn service from their knights and labor from their tenants, and their tenure is blessed by the church, which strengthens their claim against rivals. They also carry the constraints: a broken oath is a sin, an excommunication can release their men from homage, and a disputed tithe can bring an interdict on their lands. Defying the church courts is possible and some lords do it, but it costs legitimacy and allies.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, territorial_lords, beneficiary,
    powerful, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__ecclesiastical_mediation_reading, territorial_lords, payer).

% Swear homage and owe military service, counsel and attendance, receiving in return protection of their tenure and a court where they can complain against a lord. Their honor and their name are the oath itself; to renounce it is to become faithless. The church's teaching on charity is the only language in which they can ask a lord to be merciful, and they risk being judged perjured if they resist.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, vassal_knights, beneficiary,
    moderate, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__ecclesiastical_mediation_reading, vassal_knights, payer).

% Work the demesne and tenant lands, owing labor dues, rents, tithes and the fees of the manorial and ecclesiastical courts. They are not parties to the oath and have no voice in its interpretation. The charity preached from the pulpit is their only claim on their lords, and it is heard by the same judge who collects from them. Flight is punished and the land they hold is their only livelihood.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, peasant_tenants, payer,
    powerless, biographical, trapped, local).

% Preach that the church's wealth and jurisdiction betray the charity it invokes, and meet inquisition, confiscation and the stake. They live inside the sacramental culture that condemns them but outside its protection, so they bear the interpretive monopoly's cost most directly. Recantation is the only exit, and it requires naming others.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, heretical_communities, payer,
    powerless, generational, trapped, regional).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__ecclesiastical_mediation_reading, heretical_communities, excluded).

% Claims plenitude of jurisdiction over oaths, vows and the deposition of rulers, and issues the decretals that local courts apply. It receives appeals, fees and provisions from the whole Latin church, and its own wars and fiscal demands lean on the same sanctified obligations it interprets. Its reach is bounded by the willingness of bishops and kings to receive it.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, papal_curia, agenda_setter,
    institutional, civilizational, constrained, universal).

% Gloss and teach the texts that say when an oath binds, when a lord's exaction is unjust, and when a vassal may be released. Their careers move between the schools, the episcopal chanceries and Rome, so they are the least bound of anyone in the story. They earn benefices and fees from the jurisdiction they build, and they supply both the limit on lords and the technical defense of church revenue.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, canon_lawyers, beneficiary,
    organized, biographical, mobile, continental).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__ecclesiastical_mediation_reading, canon_lawyers, agenda_setter).

% Claims to be the fount of secular justice while swearing to defend the church, and can steer a dispute over homage into the king's court or the court Christian. He taxes vacant bishoprics, resists Roman appeals when convenient, and draws legitimacy from the same anointing that subjects his lords to a moral limit. He has more room to change forums than anyone else in the story.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, royal_monarch, agenda_setter,
    institutional, generational, arbitrage, national).

% Inherit fiefs but cannot perform the military service the oath requires, so homage is done for them by guardians, husbands or the king's officers. The church courts hear their pleas of dower, and the charity preached to lords is their only argument against a guardian's exaction, pressed in the same courts that collect from their lands.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__ecclesiastical_mediation_reading, heiresses_and_widows, excluded,
    moderate, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(feudal_oath_reciprocity__ecclesiastical_mediation_reading, episcopal_ordinaries).
narrative_ontology:fixing_cost_class(feudal_oath_reciprocity__ecclesiastical_mediation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a sworn, publicly witnessed relationship that secures land tenure, obliges military service and counsel, and gives both parties a forum for judgment. It also supplies the only moral vocabulary available for limiting a lord's demands in a society with no state monopoly on force.
% TRANSFER_FUNCTION: Moves labor and produce from tenants to lords and clergy (rents, dues, tithes, court fees); moves military service and counsel from vassals to lords; moves legitimacy and jurisdiction between church and lords. The church's share is tithe, benefice, probate and court fees, and the authority to define when an oath binds.
% ABSENT_VOICES: The tenants who work the land and the heretics being prosecuted would ask why charity binds lords but not lords' obligations to the poor. Neither is admitted to the interpretation of the oath: tenants are not parties to it, and heretics are outside the church's protection. The women who transmit fiefs but cannot swear homage are also absent; their claims pass through guardians and husbands.
% DISAPPEARANCE_RATIONALE: If the sacramental oath and its ecclesiastical enforcement vanished in 1200, tenure would lose its sworn basis along with the church courts' jurisdiction over oath, marriage and testament, and lords would extract at capacity until some other sanctified or violent mechanism replaced it. The tenants' obligations would not lighten; the vocabulary in which they could be limited would disappear with the institution.
% FOUNDING_PROBLEM: How to bind a landholding warrior class with private armies to its word, and how to give the weak any claim at all on the strong, in a society with no state monopoly on force. The oath made sacred was the answer: a lord's promise and a vassal's faith were placed under the judgment of the church, and charity was preached to the same lords as a limit on what they could exact.
% FOUNDING_PROBLEM_CORROBORATION: No one in the benefiting hierarchy attests it disinterestedly. Outside that set: the conciliar canons of the Peace and Truce of God record the violence the oath was meant to restrain; royal prohibition writs show lay courts experiencing the church's jurisdiction as a competing extraction rather than charity; inquisition registers preserve the heretics' testimony that the church's wealth contradicts its charity; and manorial court rolls show tenants paying the same courts that preach charity to their lords.
narrative_ontology:disappearance_verdict(feudal_oath_reciprocity__ecclesiastical_mediation_reading, world_rearranges).
narrative_ontology:founding_problem_status(feudal_oath_reciprocity__ecclesiastical_mediation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(feudal_oath_reciprocity__ecclesiastical_mediation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(feudal_oath_reciprocity__ecclesiastical_mediation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(feudal_oath_reciprocity__ecclesiastical_mediation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52) rather than low because the mediation's beneficiaries include the mediating institution: tithes, probate and court fees, and episcopal fiefs flow to the clergy, and the tenants who produce them have no standing in the oath. Suppression is higher (0.60) because the arrangement's persistence depends on active enforcement (canon courts, excommunication, interdict, and after 1184 inquisition), not on the voluntary compliance of those it governs. Theater is moderate (0.35): the liturgy and moral teaching do real work, but a growing share of the activity defends jurisdiction and revenue. Accessibility collapse is middling (0.5) because real alternatives existed (royal courts, communal charters, heresy) though each carried heavy costs. Resistance is 0.45: heretical movements, lay rulers in the Investiture Contest, and tenants all push back. The temporal series is authored on one shared time grid so every metric is present at every examined point, and the drifts are read as the mediation consolidating its jurisdiction across the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the episcopal seat the arrangement reads as a ministry that restrains violence and secures the poor's claims; from the tenants' seat the same courts collect their dues; from the knights' seat charity is the only tool they have against their own lords while the oath is also what binds them. The engine computes these per-seat classifications from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The church hierarchy sits near the beneficiary end (it defines the terms and collects from them), the lords sit between beneficiary and target (their tenure is sanctified, their conduct censured), the knights near the target end despite their protection (identity-locked, service-bound), the tenants and heretics at the target end (trapped, no voice). The powerful override raises the lord seat's directionality from the value the beneficiary declaration alone would produce, because excommunication and interdict make lords real targets of the constraint even as they benefit from it.
 *
 * MANDATROPHY ANALYSIS:
 *   Classifying this as pure extraction would misread a working court system that gave vassals and widows a forum against their lords; classifying it as pure coordination would misread who pays for it. The tangled reading keeps both. It is not a degraded vestige: the courts are functioning across this interval and the theater ratio is moderate rather than dominant, so the mandate has not clearly outlived its function. The omega on charity-as-limit-or-cover is where the remaining doubt sits.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is the ecclesiastical_mediation_reading of the feudal_oath_reciprocity kernel. Where exactly do the sibling readings disagree: in who is declared beneficiary, in the binding mechanism, or in the measured extraction?',
    'Compare the three readings side by side on beneficiary/victim declarations and extractiveness. The lord_extraction_reading would move the primary beneficiary seat toward territorial_lords and raise extractiveness toward capacity-limited exaction; the vassal_coordination_reading would drop the church from the beneficiary set and lower suppression by grounding enforcement in charter text rather than censure.',
    'If the readings differ only in framing while sharing extractiveness and beneficiaries, the kernel is under-determined and they should be merged; if they differ in beneficiaries and enforcement, each is a distinct constraint and the family links are correct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the sibling readings of feudal_oath_reciprocity structurally diverge.').

omega_variable(
    charity_limit_or_ideological_cover,
    'Is the church''s teaching that charity limits a lord''s exaction a real constraint on extraction, or the moral cover for the church''s own share of it?',
    'Trace where revenues actually go: tithe, probate and court fees to the clergy versus rents and labor to the lords; compare lordly behavior when censure was strong (interdict, crusade) with behavior when it was weak (papal schism, vacant sees).',
    'If the mediation mainly legitimizes an extraction it shares, this reading''s extractiveness should be raised toward the lord_extraction_reading''s; if excommunication demonstrably forced restitution, the limiting reading holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(charity_limit_or_ideological_cover, empirical, 'Whether charity is a limit on extraction or the legitimation of shared extraction.').

omega_variable(
    sacramental_or_customary_kernel,
    'Is the kernel of the feudal oath the sacramental form under canonical interpretation, or the customary reciprocal relationship as the parties themselves practiced it?',
    'Read the surviving sources against each other: liturgical ordines and canon-law decretals (sacramental framing) versus charter language, court rolls and dispute settlements (customary framing).',
    'Under the sacramental framing this constraint is a church-governed commitment system with lineage authority; under the customary framing it is a practice-based system with distributed authority, which changes the commitment-system classification and lowers the church''s weight in directionality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sacramental_or_customary_kernel, conceptual, 'Which kernel this reading takes the oath to be.').

omega_variable(
    suppression_mechanism_external_or_internalized,
    'Is the oath''s suppressive force mainly external (courts, interdict, excommunication) or internalized (honor, shame, fear of damnation)?',
    'Post-censure trajectory: if oath-keeping held in confessionally based societies after the church courts were abolished, the suppression was internalized; if it collapsed with the courts, it was external.',
    'If internalized, effective suppression is higher than the structural measure and the knights'' and tenants'' exits are narrower than the courts alone would make them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_external_or_internalized, empirical, 'Structural versus internalized suppression in the oath relationship.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(feudal_oath_reciprocity__ecclesiastical_mediation_reading, 0, 200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(feud_tr_t0, feudal_oath_reciprocity__ecclesiastical_mediation_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(feud_tr_t40, feudal_oath_reciprocity__ecclesiastical_mediation_reading, theater_ratio, 40, 0.25).
narrative_ontology:measurement(feud_tr_t80, feudal_oath_reciprocity__ecclesiastical_mediation_reading, theater_ratio, 80, 0.28).
narrative_ontology:measurement(feud_tr_t120, feudal_oath_reciprocity__ecclesiastical_mediation_reading, theater_ratio, 120, 0.3).
narrative_ontology:measurement(feud_tr_t160, feudal_oath_reciprocity__ecclesiastical_mediation_reading, theater_ratio, 160, 0.33).
narrative_ontology:measurement(feud_tr_t200, feudal_oath_reciprocity__ecclesiastical_mediation_reading, theater_ratio, 200, 0.35).

% Extraction over time
narrative_ontology:measurement(feud_be_t0, feudal_oath_reciprocity__ecclesiastical_mediation_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(feud_be_t40, feudal_oath_reciprocity__ecclesiastical_mediation_reading, base_extractiveness, 40, 0.43).
narrative_ontology:measurement(feud_be_t80, feudal_oath_reciprocity__ecclesiastical_mediation_reading, base_extractiveness, 80, 0.46).
narrative_ontology:measurement(feud_be_t120, feudal_oath_reciprocity__ecclesiastical_mediation_reading, base_extractiveness, 120, 0.48).
narrative_ontology:measurement(feud_be_t160, feudal_oath_reciprocity__ecclesiastical_mediation_reading, base_extractiveness, 160, 0.5).
narrative_ontology:measurement(feud_be_t200, feudal_oath_reciprocity__ecclesiastical_mediation_reading, base_extractiveness, 200, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(feud_su_t0, feudal_oath_reciprocity__ecclesiastical_mediation_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(feud_su_t40, feudal_oath_reciprocity__ecclesiastical_mediation_reading, suppression_requirement, 40, 0.43).
narrative_ontology:measurement(feud_su_t80, feudal_oath_reciprocity__ecclesiastical_mediation_reading, suppression_requirement, 80, 0.48).
narrative_ontology:measurement(feud_su_t120, feudal_oath_reciprocity__ecclesiastical_mediation_reading, suppression_requirement, 120, 0.52).
narrative_ontology:measurement(feud_su_t160, feudal_oath_reciprocity__ecclesiastical_mediation_reading, suppression_requirement, 160, 0.56).
narrative_ontology:measurement(feud_su_t200, feudal_oath_reciprocity__ecclesiastical_mediation_reading, suppression_requirement, 200, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(feudal_oath_reciprocity__ecclesiastical_mediation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(feudal_oath_reciprocity__ecclesiastical_mediation_reading, lord_extraction_reading).
narrative_ontology:affects_constraint(feudal_oath_reciprocity__ecclesiastical_mediation_reading, vassal_coordination_reading).

% DUAL FORMULATION NOTE:
% The three readings share one kernel (the oath) and differ in where bindingness is located: sacramental charity under church interpretation (this reading), lordly capacity (lord_extraction_reading), charter reciprocity (vassal_coordination_reading). They are not one constraint viewed from three angles: their extractiveness differs because each reading attributes the extraction to a different seat.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(feudal_oath_reciprocity__ecclesiastical_mediation_reading, powerful, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
