% ============================================================================
% CONSTRAINT STORY: nicene_creed_authority__liturgical_habituation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nicene_creed_authority__liturgical_habituation_reading, []).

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
 *   constraint_id: nicene_creed_authority__liturgical_habituation_reading
 *   human_readable: Nicene Creed as Liturgical Identity Boundary
 *   domain: theology/ecclesiology
 *
 * SUMMARY:
 *   A dominant fact about the Nicene-Constantinopolitan creed is that it is
 *   recited every week, in hundreds of languages, by people who could not
 *   defend its metaphysics under examination and who, when asked privately,
 *   often deny its clauses. This reading treats that fact as the kernel's
 *   central datum: the creed's authority is constituted by liturgical
 *   habituation rather than by cognitive assent to its propositions. It is
 *   learned as a language or a dance is learned, and it does its work as an
 *   identity boundary marker: it tells the reciter and the hearer who 'we'
 *   are, and it marks who is outside. The reading is one of three declared
 *   readings of the kernel nicene_creed_authority. The strict orthodox
 *   reading holds that the creed binds all believers to one metaphysical
 *   ontology and that deviation is heresy warranting sanction; the symbolic
 *   confessional reading holds that the creed is historically contingent
 *   witness whose authority derives from community discernment and personal
 *   faith. This reading does not deny that the creed has propositional
 *   content; it denies that the content is what does the binding. Its
 *   extractiveness is low because the arrangement coordinates identity rather
 *   than collecting rents: the costs it imposes are the ordinary costs of
 *   boundary maintenance, and no seat captures them as a concentrated gain.
 *
 * KEY AGENTS:
 *   - episcopal_and_conciliar_custodians: agenda setter (institutional/arbitrage) - authorize the text and administer its liturgical use
 *   - liturgical_congregations: primary beneficiary and cost-bearer (organized/constrained) - recite and receive identity continuity
 *   - confessional_dogmaticians: beneficiary (organized/mobile) - professional interpreters sustained by the propositional framing
 *   - dissonant_clergy: payer (moderate/identity_locked) - recite without assent, fused with the office
 *   - non_trinitarian_communities: payer and excluded (organized/mobile) - outside the credal boundary
 *   - ritual_studies_scholars: analytical observer (analytical/analytical) - document the practice/assent dissociation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nicene_creed_authority__liturgical_habituation_reading, 0.07).
domain_priors:suppression_score(nicene_creed_authority__liturgical_habituation_reading, 0.2).
domain_priors:theater_ratio(nicene_creed_authority__liturgical_habituation_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nicene_creed_authority__liturgical_habituation_reading, extractiveness, 0.07).
narrative_ontology:constraint_metric(nicene_creed_authority__liturgical_habituation_reading, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(nicene_creed_authority__liturgical_habituation_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nicene_creed_authority__liturgical_habituation_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(nicene_creed_authority__liturgical_habituation_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nicene_creed_authority__liturgical_habituation_reading, rope).
narrative_ontology:human_readable(nicene_creed_authority__liturgical_habituation_reading, "Nicene Creed as Liturgical Identity Boundary").
narrative_ontology:topic_domain(nicene_creed_authority__liturgical_habituation_reading, "theology/ecclesiology").

domain_priors:requires_active_enforcement(nicene_creed_authority__liturgical_habituation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nicene_creed_authority__liturgical_habituation_reading, 'b2122ffb-cba3-467b-a9b4-ea1b5bd8692d').
narrative_ontology:cs_kernel_codification('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', fixed_text).
narrative_ontology:cs_authority_grounding('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', practice).
narrative_ontology:cs_interpretation_layer_present('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d').
narrative_ontology:cs_reading_relation('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', nicene_creed_authority__strict_orthodox_reading, influences).
narrative_ontology:cs_reading_relation('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', nicene_creed_authority__symbolic_confessional_reading, influences).
narrative_ontology:cs_axiom('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', foundational, liturgical_habituation_constitutes_creedal_authority).
narrative_ontology:cs_axiom_status(liturgical_habituation_constitutes_creedal_authority, holdable).
narrative_ontology:cs_axiom_grounding('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', liturgical_habituation_constitutes_creedal_authority, conventional).
narrative_ontology:cs_axiom('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', foundational, creedal_binding_is_independent_of_metaphysical_assent).
narrative_ontology:cs_axiom_status(creedal_binding_is_independent_of_metaphysical_assent, holdable).
narrative_ontology:cs_axiom_grounding('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', creedal_binding_is_independent_of_metaphysical_assent, empirically_contingent).
narrative_ontology:cs_reference_frame('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', lex_orandi_constitutes_lex_credendi).
narrative_ontology:cs_drift_state('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', post_christendom_voluntarist_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b2122ffb-cba3-467b-a9b4-ea1b5bd8692d', '').
narrative_ontology:cs_kernel_id(nicene_creed_authority__liturgical_habituation_reading, nicene_creed_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nicene_creed_authority__liturgical_habituation_reading, episcopal_and_conciliar_custodians).
narrative_ontology:constraint_beneficiary(nicene_creed_authority__liturgical_habituation_reading, liturgical_congregations).
narrative_ontology:constraint_beneficiary(nicene_creed_authority__liturgical_habituation_reading, confessional_dogmaticians).
narrative_ontology:constraint_victim(nicene_creed_authority__liturgical_habituation_reading, dissonant_clergy).
narrative_ontology:constraint_victim(nicene_creed_authority__liturgical_habituation_reading, non_trinitarian_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(nicene_creed_authority__liturgical_habituation_reading, liturgical_congregations).
narrative_ontology:constraint_vindicates(nicene_creed_authority__liturgical_habituation_reading, lex_orandi_lex_credendi).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authorize, translate, and revise the creed's liturgical text; decide where and when it is recited; adjudicate disputes over wording (the filioque, 'catholic' versus 'Christian', inclusive-language proposals). Their standing is renewed every time an assembly recites what they have approved. They can move between jurisdictions or reinterpret an existing text, so their exit is comparatively open; what they hold is the authority to define the boundary.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__liturgical_habituation_reading, episcopal_and_conciliar_custodians, agenda_setter,
    institutional, generational, arbitrage, global).

% Stand and recite the creed week after week, often without being able to explain its clauses, and receive from it continuity with the dead, a shared identity across denominations and languages, and a familiar rhythm of worship. They also give up time, voice, and deference, and the words are not theirs to change. Exit means leaving a community and a tradition that constitute much of their social world.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__liturgical_habituation_reading, liturgical_congregations, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(nicene_creed_authority__liturgical_habituation_reading, liturgical_congregations, payer).

% Professional theologians and teachers who treat the creed as a propositional standard, write commentaries on it, teach it in seminaries, and advise bishops and synods. Their standing depends on the creed being taken as a doctrinal norm; they are the interpreters who supply the metaphysical readings. They are mobile across institutions and jurisdictions.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__liturgical_habituation_reading, confessional_dogmaticians, beneficiary,
    organized, generational, mobile, global).

% Ordained ministers who recite the creed while doubting or denying parts of its metaphysics (the virgin birth, the Trinity, the resurrection). They speak in one register while believing in another. Their sense of self is fused with the office, and leaving means losing vocation, community, and often income; most stay and manage the dissonance.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__liturgical_habituation_reading, dissonant_clergy, payer,
    moderate, biographical, identity_locked, national).

% Unitarians, Friends, Christadelphians, and other communities that reject the Trinity or the creed. They stand outside the boundary the creed draws and were historically subject to legal penalties and violence in credal regimes. They now have their own institutions and would argue that 'Christian' should not be defined by the creed, but they are not party to the liturgical conversation that repeats it.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__liturgical_habituation_reading, non_trinitarian_communities, payer,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(nicene_creed_authority__liturgical_habituation_reading, non_trinitarian_communities, excluded).

% Historians and anthropologists of liturgy who study the creed as an embodied practice rather than as a doctrine. They document the dissociation between recitation and belief, compare liturgies across traditions, and neither receive authority from the creed nor bear its costs; their exit is analytic distance.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__liturgical_habituation_reading, ritual_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nicene_creed_authority__liturgical_habituation_reading, diffuse).
narrative_ontology:fixing_cost_class(nicene_creed_authority__liturgical_habituation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Synchronizes Christian worship and identity across languages, cultures, and generations: it supplies a shared recitable core, a boundary for who is inside the 'we', and a mnemonic narrative of salvation that can be performed without a shared metaphysical theory. It solves the problem of coordinating a far-flung community's identity and liturgy without requiring agreement on contested ontology.
% TRANSFER_FUNCTION: Moves attention, authority, and legitimacy. Congregations give time, voice, and deference to the recited text and to those who authorize it; custodians receive legitimacy and jurisdictional authority; dogmaticians receive a professional object; outsiders receive exclusion. What is not reliably moved is metaphysical agreement: the reading holds that assent is neither required by the mechanism nor produced by it.
% ABSENT_VOICES: Catechumens (formed but not yet admitted), the non-creedal and non-Trinitarian communities (excluded from the boundary and historically subject to legal coercion), the illiterate laity of the pre-vernacular centuries, and doubting clergy who cannot say so openly. Non-Trinitarian communities would argue that the creed has become the definitional fence of 'Christian' rather than a confession of faith.
% DISAPPEARANCE_RATIONALE: If the creed vanished from the liturgy overnight, the identity-boundary work would not disappear but would migrate: baptismal formulas, the eucharistic anaphora, the lectionary, episcopal authority, and the songs would absorb it, and ecumenical relations would reorganize around the surviving markers. Congregations would lose a familiar habituation, custodians a portable instrument of legitimacy, and dogmaticians their shared standard. That the coordination would re-instantiate elsewhere is the reading's point: the function is habituation, not the text's metaphysics.
% FOUNDING_PROBLEM: The fourth-century church needed a portable, common confession to coordinate baptism, Eucharist, and episcopal communion across a linguistically and doctrinally fragmented empire, and to distinguish the community's identity from rival claimants (Arians, Eunomians, Sabellians, and others).
% FOUNDING_PROBLEM_CORROBORATION: Fourth-century historians (Kelly, Hanson, Ayres, Behr) attest the creed's origin in baptismal and conciliar identity politics from outside the beneficiary set; survey research (Pew Research Center and others) attests the dissociation between recitation and assent. The custodians attest that the doctrinal problem is still live, but their testimony comes from inside the beneficiary set.
narrative_ontology:disappearance_verdict(nicene_creed_authority__liturgical_habituation_reading, world_rearranges).
narrative_ontology:founding_problem_status(nicene_creed_authority__liturgical_habituation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nicene_creed_authority__liturgical_habituation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nicene_creed_authority__liturgical_habituation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nicene_creed_authority__liturgical_habituation_reading, 0.07, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nicene_creed_authority__liturgical_habituation_reading_tests).
:- end_tests(nicene_creed_authority__liturgical_habituation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is very low (0.07): recitation costs time and voice, and the boundary excludes outsiders, but no rent is collected from reciters. Suppression is low at the interval's end (0.20), but the temporal series records that it was high whenever the creed was enforced by imperial and confessional states: 0.20 at Nicaea (325), 0.65 after the Constantinopolitan settlement (381), 0.70 at the East-West rupture (1054), 0.80 in the confessional-state era (1545), 0.25 after the Second Vatican Council (1965), and 0.20 today. Theater ratio is moderate-low (0.28): under this reading the liturgical performance is functional, and the theatrical element is the dogmatic enforcement that treats recitation as assent. Accessibility collapse is low (0.30) because understanding the mechanism opens alternatives rather than closing them; resistance is low (0.30) because dissent is mostly absorbed into recitation rather than mounted against it. The claim (rope) is authored independently of the metrics: the reading holds that this is coordination, while the record shows the same arrangement was coercive whenever a state enforced it. The measurement series share one time grid so that every metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the custodians' seat the creed is a trust and a tool of communion; from the dissonant clergy seat it is a daily cost and an identity trap; from the congregations' seat it is a comfort and a boundary; from the non-Trinitarian seat it is a fence that defines them out of 'Christian'. The engine computes these per-seat classifications from the structural data; the authored claim does not adjudicate them. In particular, the excluded communities' seat may compute as substantially targeted even while the aggregate arrangement is coordination-dominant, and that divergence is the measurement, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   The custodians sit near the beneficiary end: they administer the text and gain legitimacy from its recitation, with arbitrage-grade exit between jurisdictions. The congregations sit mixed: they receive identity and continuity (beneficiary side) but are constrained by words they cannot change (target side). The dogmaticians sit beneficiary-side, since their profession is sustained by the creed's normative status, with mobile exit. The dissonant clergy sit near the target end: they bear the cost, are identity-locked, and have no arbitrage. The non-Trinitarian communities sit target-side as excluded parties, though their exit is mobile because they have built their own institutions. The scholars sit analytical: neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The mislabeling risk runs both ways. Reading the creed as pure extraction would miss that the reciters are net beneficiaries of identity and continuity and that no one collects a rent; reading it as pure coordination would miss the boundary costs borne by outsiders and the identity lock of the clergy. The reading locates the mandate in the identity function, which is live, while the doctrinal enforcement that historically accompanied it has atrophied into voluntarist forms; the founding problem is therefore contested rather than dead. The receipt surface is authored as diffuse because no seat converts the arrangement's small extraction into a concentrated gain: custodial authority and dogmatic standing are benefits of the coordination, not receipts of an extraction, and the costs fall on dissonant clergy and excluded communities without anyone collecting them. Fixing is authored as prohibitive because revision triggers schism-level institutional conflict relative to the modest relief it would bring.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Which reading of the kernel is correct: does the creed bind through liturgical habituation, through metaphysical assent, or through community discernment?',
    'Comparative empirical study: measure public recitation against private belief, examine communities that recite revised texts, and test whether identity effects survive creedal revision.',
    'If assent does the binding, the strict orthodox reading is the better model and the beneficiary set shifts toward the custodians and dogmaticians; if habituation, this reading; if communal discernment, the symbolic reading. The three readings would then have different extractiveness and different beneficiary sets.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Which declared reading correctly models the creed''s binding mechanism.').

omega_variable(
    assent_recitation_dissociation,
    'How widely do regular reciters dissent from the creed''s propositions?',
    'Survey and ethnographic data on belief in the Trinity, the virgin birth, and the resurrection among weekly reciters, compared across traditions and regions.',
    'A wide dissociation supports the assent-independence claim; a narrow one weakens it and shifts the reading toward the strict orthodox account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(assent_recitation_dissociation, empirical, 'Empirical size of the recitation/assent gap.').

omega_variable(
    boundary_cost_classification,
    'Is the exclusion of non-creedal communities an intrinsic cost of identity coordination or a capturable rent?',
    'Comparative legal history of non-Trinitarian communities under imperial, medieval, early modern, and voluntarist regimes, checking whether any seat converted the exclusion into material gain.',
    'If intrinsic, extractiveness stays low and the arrangement is coordination with a boundary cost; if capturable, the reading''s low extractiveness understates the extraction and the arrangement is more extraction-heavy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(boundary_cost_classification, conceptual, 'Whether boundary exclusion is coordination cost or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nicene_creed_authority__liturgical_habituation_reading, 325, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nice_tr_t325, nicene_creed_authority__liturgical_habituation_reading, theater_ratio, 325, 0.18).
narrative_ontology:measurement(nice_tr_t381, nicene_creed_authority__liturgical_habituation_reading, theater_ratio, 381, 0.25).
narrative_ontology:measurement(nice_tr_t1054, nicene_creed_authority__liturgical_habituation_reading, theater_ratio, 1054, 0.3).
narrative_ontology:measurement(nice_tr_t1545, nicene_creed_authority__liturgical_habituation_reading, theater_ratio, 1545, 0.38).
narrative_ontology:measurement(nice_tr_t1965, nicene_creed_authority__liturgical_habituation_reading, theater_ratio, 1965, 0.3).
narrative_ontology:measurement(nice_tr_t2025, nicene_creed_authority__liturgical_habituation_reading, theater_ratio, 2025, 0.28).

% Extraction over time
narrative_ontology:measurement(nice_be_t325, nicene_creed_authority__liturgical_habituation_reading, base_extractiveness, 325, 0.03).
narrative_ontology:measurement(nice_be_t381, nicene_creed_authority__liturgical_habituation_reading, base_extractiveness, 381, 0.1).
narrative_ontology:measurement(nice_be_t1054, nicene_creed_authority__liturgical_habituation_reading, base_extractiveness, 1054, 0.08).
narrative_ontology:measurement(nice_be_t1545, nicene_creed_authority__liturgical_habituation_reading, base_extractiveness, 1545, 0.12).
narrative_ontology:measurement(nice_be_t1965, nicene_creed_authority__liturgical_habituation_reading, base_extractiveness, 1965, 0.07).
narrative_ontology:measurement(nice_be_t2025, nicene_creed_authority__liturgical_habituation_reading, base_extractiveness, 2025, 0.07).

% Suppression requirement over time
narrative_ontology:measurement(nice_su_t325, nicene_creed_authority__liturgical_habituation_reading, suppression_requirement, 325, 0.2).
narrative_ontology:measurement(nice_su_t381, nicene_creed_authority__liturgical_habituation_reading, suppression_requirement, 381, 0.65).
narrative_ontology:measurement(nice_su_t1054, nicene_creed_authority__liturgical_habituation_reading, suppression_requirement, 1054, 0.7).
narrative_ontology:measurement(nice_su_t1545, nicene_creed_authority__liturgical_habituation_reading, suppression_requirement, 1545, 0.8).
narrative_ontology:measurement(nice_su_t1965, nicene_creed_authority__liturgical_habituation_reading, suppression_requirement, 1965, 0.25).
narrative_ontology:measurement(nice_su_t2025, nicene_creed_authority__liturgical_habituation_reading, suppression_requirement, 2025, 0.2).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nicene_creed_authority__liturgical_habituation_reading, identity_coordination).
narrative_ontology:affects_constraint(nicene_creed_authority__liturgical_habituation_reading, nicene_creed_authority__strict_orthodox_reading).
narrative_ontology:affects_constraint(nicene_creed_authority__liturgical_habituation_reading, nicene_creed_authority__symbolic_confessional_reading).

% DUAL FORMULATION NOTE:
% The kernel nicene_creed_authority decomposes into three linked readings. The liturgical habituation reading models the social substrate - repeated liturgical performance, identity boundary, habituation without assent - that both the strict orthodox reading (the creed binds to one metaphysical ontology) and the symbolic confessional reading (the creed is contingent witness, authority from community discernment) presuppose or contest. All three readings assess the same standing arrangement; their extractiveness values are reading-indexed and differ, with this reading at the low end because it finds coordination rather than collection.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
