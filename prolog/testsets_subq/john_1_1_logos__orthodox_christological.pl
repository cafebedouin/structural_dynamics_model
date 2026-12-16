% ============================================================================
% CONSTRAINT STORY: john_1_1_logos__orthodox_christological
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_john_1_1_logos__orthodox_christological, []).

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
 *   constraint_id: john_1_1_logos__orthodox_christological
 *   human_readable: Nicene-Chalcedonian Reading of the Johannine Logos
 *   domain: theology/biblical_hermeneutics/christology
 *
 * SUMMARY:
 *   John 1:1-14 is a fixed text that different communities read as different
 *   claims. This story is the Nicene-Chalcedonian reading: the Logos is the
 *   second person of the Trinity, coeternal and consubstantial with the
 *   Father, who became flesh in 1:14. The constraint is the settlement that
 *   administers the reading: creedal subscription, ordination and sacramental
 *   authority, and the communion boundary. It coordinates a global
 *   worshipping community around a shared account of God, and it extracts
 *   through the same structure: homoian churches were anathematized and,
 *   after 381, suppressed with imperial power; Jewish communities were placed
 *   outside the covenant narrative; modern non-Trinitarian churches remain
 *   outside the communion boundary. The interval 325-2025 is measured in
 *   years. base_properties are the 2025 end state; the measurements trace the
 *   trajectory from imperial establishment through Christendom to the
 *   post-Enlightenment present.
 *
 * KEY AGENTS:
 *   - nicene_chalcedonian_magisterium: primary agenda-setter and beneficiary (institutional/constrained) â defines, administers, and enforces the christological boundary
 *   - christian_confessional_state_authorities: co-agenda-setter and secondary beneficiary, fourth century to early modern period (institutional/mobile) â enforced the settlement with law
 *   - trinitarian_communicants: coordinated beneficiary and cost-bearer (moderate/constrained) â receive liturgy and community, submit to doctrine
 *   - confessional_theology_guild: beneficiary (organized/constrained) â credentialed by creedal conformity
 *   - homoian_arian_churches: primary target, fourth to sixth century (organized/trapped) â anathematized and dispossessed
 *   - modern_nontrinitarian_churches: target (moderate/constrained) â excluded from communion and creedal standing
 *   - rabbinic_jewish_communities: target of supersessionist pressure (organized/constrained)
 *   - historical_critical_johannine_scholarship: analytical observer (analytical/analytical) â reconstructs the text's composition and community history
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(john_1_1_logos__orthodox_christological, 0.55).
domain_priors:suppression_score(john_1_1_logos__orthodox_christological, 0.42).
domain_priors:theater_ratio(john_1_1_logos__orthodox_christological, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(john_1_1_logos__orthodox_christological, extractiveness, 0.55).
narrative_ontology:constraint_metric(john_1_1_logos__orthodox_christological, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(john_1_1_logos__orthodox_christological, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(john_1_1_logos__orthodox_christological, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(john_1_1_logos__orthodox_christological, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(john_1_1_logos__orthodox_christological, tangled_rope).
narrative_ontology:human_readable(john_1_1_logos__orthodox_christological, "Nicene-Chalcedonian Reading of the Johannine Logos").
narrative_ontology:topic_domain(john_1_1_logos__orthodox_christological, "theology/biblical_hermeneutics/christology").

domain_priors:requires_active_enforcement(john_1_1_logos__orthodox_christological).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(john_1_1_logos__orthodox_christological, '3e478d00-b3f5-4055-89c8-3b7bcc542b10').
narrative_ontology:cs_kernel_codification('3e478d00-b3f5-4055-89c8-3b7bcc542b10', fixed_text).
narrative_ontology:cs_authority_grounding('3e478d00-b3f5-4055-89c8-3b7bcc542b10', extraction).
narrative_ontology:cs_interpretation_layer_present('3e478d00-b3f5-4055-89c8-3b7bcc542b10').
narrative_ontology:cs_reading_relation('3e478d00-b3f5-4055-89c8-3b7bcc542b10', john_1_1_logos__subordinationist, forecloses).
narrative_ontology:cs_reading_relation('3e478d00-b3f5-4055-89c8-3b7bcc542b10', john_1_1_logos__non_incarnational_monotheist, forecloses).
narrative_ontology:cs_axiom('3e478d00-b3f5-4055-89c8-3b7bcc542b10', foundational, logos_is_homoousios_with_the_father).
narrative_ontology:cs_axiom_status(logos_is_homoousios_with_the_father, holdable).
narrative_ontology:cs_axiom_grounding('3e478d00-b3f5-4055-89c8-3b7bcc542b10', logos_is_homoousios_with_the_father, theological).
narrative_ontology:cs_axiom('3e478d00-b3f5-4055-89c8-3b7bcc542b10', secondary, incarnate_son_is_rightly_worshipped_as_god).
narrative_ontology:cs_axiom_status(incarnate_son_is_rightly_worshipped_as_god, holdable).
narrative_ontology:cs_axiom_grounding('3e478d00-b3f5-4055-89c8-3b7bcc542b10', incarnate_son_is_rightly_worshipped_as_god, conventional).
narrative_ontology:cs_reference_frame('3e478d00-b3f5-4055-89c8-3b7bcc542b10', nicene_chalcedonian_settlement).
narrative_ontology:cs_drift_state('3e478d00-b3f5-4055-89c8-3b7bcc542b10', contemporary_historical_critical_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('3e478d00-b3f5-4055-89c8-3b7bcc542b10', '').
narrative_ontology:cs_kernel_id(john_1_1_logos__orthodox_christological, john_1_1_logos).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(john_1_1_logos__orthodox_christological, nicene_chalcedonian_magisterium).
narrative_ontology:constraint_beneficiary(john_1_1_logos__orthodox_christological, trinitarian_communicants).
narrative_ontology:constraint_beneficiary(john_1_1_logos__orthodox_christological, confessional_theology_guild).
narrative_ontology:constraint_victim(john_1_1_logos__orthodox_christological, homoian_arian_churches).
narrative_ontology:constraint_victim(john_1_1_logos__orthodox_christological, modern_nontrinitarian_churches).
narrative_ontology:constraint_victim(john_1_1_logos__orthodox_christological, rabbinic_jewish_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(john_1_1_logos__orthodox_christological, christian_confessional_state_authorities).
narrative_ontology:constraint_victim(john_1_1_logos__orthodox_christological, trinitarian_communicants).
narrative_ontology:constraint_vindicates(john_1_1_logos__orthodox_christological, nicene_homoousion).
narrative_ontology:constraint_vindicates(john_1_1_logos__orthodox_christological, chalcedonian_hypostatic_union).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the teaching office that defines the christological boundary: it formulates the creeds, ordains clergy, authorizes the sacraments, and adjudicates what counts as orthodox belief. Its authority is bound up with the settlement it administers, so it cannot revise the doctrine without dissolving the basis of its own office; it receives the material and moral support of the communion it governs.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, nicene_chalcedonian_magisterium, agenda_setter,
    institutional, generational, constrained, global).

% Secular rulers from the fourth century to the early modern period who enforced the settlement with law: heresy penalties, property seizures, and confessional establishment. They drew legitimacy and unified jurisdiction from the doctrinal boundary, and because their interests could be served by another policy they could and eventually did disestablish, which the ecclesiastical offices could not do.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, christian_confessional_state_authorities, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(john_1_1_logos__orthodox_christological, christian_confessional_state_authorities, beneficiary).

% Ordinary worshipping members who receive a coherent liturgy, a shared account of God, and a community that holds their grief and celebration. They also bear costs: intellectual submission to defined doctrine, material support of the institution, and diminished standing or exclusion if they dissent. Leaving would mean losing ritual and communal life, not merely changing an opinion.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, trinitarian_communicants, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(john_1_1_logos__orthodox_christological, trinitarian_communicants, payer).

% Seminary faculties, theological academies, and clergy credentialing bodies. Employment, publishing standing, and clerical office depend on conformity to the creedal parameters; the guild reproduces the reading in education and defends it in scholarship. Individual scholars can be dismissed or marginalized for arguing a sibling reading, so their exit is costly even where their own conclusions drift.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, confessional_theology_guild, beneficiary,
    organized, biographical, constrained, national).

% Fourth- to sixth-century Christian communities holding that the Son is subordinate to the Father. They had bishops, congregations, and at times imperial favor; after the 381 settlement they lost legal standing, their churches were transferred, and their clergy were removed. To accept the settlement would be to cease being who they were, so their remaining options were submission, exile, or survival in other Christian bodies.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, homoian_arian_churches, payer,
    organized, generational, trapped, national).

% Unitarians, Jehovah's Witnesses, Latter-day Saints, Oneness Pentecostals, and others who reject the coequal Trinity. They stand formally outside the communion boundary: their baptisms may be questioned, their members barred from the sacraments, their doctrines publicly named heresy. In plural societies they can build their own institutions, which gives them more room than pre-modern dissenters, but the boundary still shapes how their beliefs are named and received.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, modern_nontrinitarian_churches, payer,
    moderate, generational, constrained, national).

% Are cast by the reading's exclusivist soteriology as outside the covenant's fulfillment: the Logos came to his own and his own did not receive him. Historically this has supported conversionary pressure, legal disabilities in Christian states, and expulsion; today it sustains supersessionist preaching that Jewish communities continue to contest. They cannot exit the relationship, because the Christian majority's self-understanding refers to them whether they wish it or not.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, rabbinic_jewish_communities, payer,
    organized, generational, constrained, national).

% Scholars who reconstruct the Gospel's composition and its community's history. They argue that the prologue's Logos language developed within a first-century Jewish-Hellenistic matrix and that the incarnation phrase is a Johannine theological claim rather than a metaphysical report. They neither administer nor are excluded from the communion boundary, but their findings are cited by both its defenders and its critics.
narrative_ontology:constraint_stakeholder(john_1_1_logos__orthodox_christological, historical_critical_johannine_scholarship, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(john_1_1_logos__orthodox_christological, nicene_chalcedonian_magisterium).
narrative_ontology:fixing_cost_class(john_1_1_logos__orthodox_christological, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared account of God and of salvation that lets a global community worship together, read the same scripture, celebrate the same sacraments, and transmit its faith across generations; it settles disputes about who Jesus is and what his death accomplishes.
% TRANSFER_FUNCTION: Moves authority and legitimacy (the power to define belief, to forgive, and to admit to communion) from local and dissenting communities to the magisterial offices, together with material support in tithes, endowments, buildings, and clerical livings; it also moves standing from non-Trinitarian groups to orthodox ones and confers status on credentialed theologians.
% ABSENT_VOICES: Non-Trinitarian Christians, Jewish communities, and unitarian voices are not in the room where the doctrine is defined, and they would dispute both its necessity and its consequences. They are outside the communion boundary, in separate institutions, or in the historical record of suppression. Lay dissenters inside the church are also largely absent from the definition process.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the creeds would lose their center, the sacraments would lose their incarnational rationale, the magisterium would lose its dogmatic basis, seminaries would reorganize, and the dissenting communities would find themselves inside a boundary that no longer exists. The rearrangement would be global and generational rather than local.
% FOUNDING_PROBLEM: How to account for the community's worship of Jesus within monotheism: the prologue's Logos language named him as divine wisdom and word, and the question was whether that naming referred to a person, an attribute, or a creature.
% FOUNDING_PROBLEM_CORROBORATION: The magisterium attests that the problem is still live and that the settlement is its answer, but it does so from inside the benefiting seat. Historical-critical scholarship and non-Trinitarian communities attest a different genealogy: that the settlement answered a fourth-century institutional crisis and that the exegetical question remains open. No source outside the Christian institutions can attest the doctrinal answer itself.
narrative_ontology:disappearance_verdict(john_1_1_logos__orthodox_christological, world_rearranges).
narrative_ontology:founding_problem_status(john_1_1_logos__orthodox_christological, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(john_1_1_logos__orthodox_christological, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(john_1_1_logos__orthodox_christological, 'none', 1).
narrative_ontology:epsilon_provenance(john_1_1_logos__orthodox_christological, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(john_1_1_logos__orthodox_christological_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(john_1_1_logos__orthodox_christological, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(john_1_1_logos__orthodox_christological_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high through the medieval period (0.85 at 1225) because the settlement controlled sacramental access, property, and legal standing at once, and declines to 0.55 by 2025 as disestablishment and toleration removed the coercive layer while the communion boundary remained. Suppression is authored separately and peaks at 1225 (0.85): heresy law and inquisition required active force. The theater ratio is moderate (0.4 at 2025): creedal recitation and doctrinal administration continue with attenuated consequences in secular societies, so a larger share of the activity sustains the institution's identity rather than enforcing a boundary. accessibility_collapse (0.55) reflects that exits exist (other churches, secular life) but are costly within the community; resistance (0.35) reflects active dissent from excluded groups and critics, not mass revolt. The claimed type records the judgment that the constraint does real coordination work and carries asymmetric extraction through the same structure; the metrics are authored independently of that claim and the engine may compute a different type from them.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterial seat the arrangement is a service: it protects the faithful from error and mediates salvation. From the homoian or unitarian seat the same arrangement is a boundary backed by law and social exclusion. From the lay seat it is both: a real ritual and communal good, and a demand for intellectual submission. The engine computes these divergences; the story does not adjudicate which is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the magisterium (institutional authority, revenues, doctrinal control), the theology guild (employment and status), and the laity (liturgy, community, meaning). Victims: the homoian churches (legal suppression and property loss after 381), modern non-Trinitarian churches (exclusion from communion and creedal standing), and rabbinic Jewish communities (supersessionist pressure). The magisterium sits near the beneficiary end despite being the administrator, because the constraint's persistence serves its office; the Arian churches sit near the target end because their exit was identity-dissolving; the laity sit nearer the middle because they receive coordination benefits and bear submission costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (how a community that worships Jesus can remain monotheist) is contested rather than dead: the tradition holds it live, while critics hold that the settlement answered a fourth-century institutional crisis and that the exegetical question is open. If the problem were dead while the arrangement persisted, the mismatch would flag a captured institution; 'contested' records that the parties genuinely disagree rather than that the question is settled. The claim/metric gap is where mandatrophy detection operates: a claimed tangled rope whose metrics drift toward pure extraction would show the coordination function atrophying while the boundary machinery continues.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the kernel john_1_1_logos; where does the disagreement with the sibling readings actually lie?',
    'Compare the axioms of the three readings: the orthodox reading locates the disagreement at the Logos''s ontological status and at the reality of the incarnation; the subordinationist reading locates it at the Son''s derivation from the Father; the non-incarnational reading locates it at whether the Logos is a hypostasis at all.',
    'If the readings disagree at different structural points, the kernel is a cluster of separable questions and each reading should be assessed separately; if they disagree at one point, the kernel is a single contested claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the inter-reading disagreement within the john_1_1_logos kernel.').

omega_variable(
    logos_source_tradition,
    'Is the Johannine Logos a Hellenistic-Jewish (Philonic/Wisdom) concept, a Hebrew davar/memra concept, or a local Johannine synthesis, and does the answer decide the incarnation claim?',
    'Second-Temple comparative analysis and redaction history, testing whether any source tradition entails a personal, incarnate Logos or only a divine attribute or agent.',
    'If no source tradition entails incarnation, the orthodox reading is a dogmatic development rather than an exegesis of the text, which increases the weight of the institutional settlement relative to the text; if the Wisdom tradition already carries a hypostatic figure, the non-incarnational reading weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(logos_source_tradition, empirical, 'Source-tradition determination of the Johannine Logos.').

omega_variable(
    supersessionism_attribution,
    'Is the pressure on Jewish communities a property of this christological constraint or of a broader supersessionist complex that would persist under a different reading?',
    'Compare the operation of the sibling readings and of other New Testament constraints (passion narratives, covenant language) against the same communities; if the pressure is invariant across readings, attribute it to the broader complex.',
    'If invariant, rabbinic_jewish_communities should be removed from this story''s victims and the story decomposed; if specific to this reading, they stay.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(supersessionism_attribution, conceptual, 'Attribution of supersessionist pressure to this constraint versus a broader complex.').

omega_variable(
    homoousion_determinacy,
    'Is the homoousion a determinate metaphysical claim, or a grammatical rule for how the community may speak and worship?',
    'Analysis of Nicene semantics (ousia and hypostasis) and of whether the council intended a metaphysical description or a boundary on permissible formulations, compared with the worship-practice argument.',
    'If it is a grammatical rule, the orthodox reading is closer to a coordination constraint with a bounded doctrinal vocabulary; if it is a metaphysical claim, it competes directly with the sibling readings'' metaphysical claims and its truth status becomes a separate, non-empirical question.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(homoousion_determinacy, conceptual, 'Metaphysical versus grammatical determination of the homoousion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(john_1_1_logos__orthodox_christological, 325, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(john_tr_t325, john_1_1_logos__orthodox_christological, theater_ratio, 325, 0.18).
narrative_ontology:measurement(john_tr_t625, john_1_1_logos__orthodox_christological, theater_ratio, 625, 0.22).
narrative_ontology:measurement(john_tr_t925, john_1_1_logos__orthodox_christological, theater_ratio, 925, 0.26).
narrative_ontology:measurement(john_tr_t1225, john_1_1_logos__orthodox_christological, theater_ratio, 1225, 0.32).
narrative_ontology:measurement(john_tr_t1525, john_1_1_logos__orthodox_christological, theater_ratio, 1525, 0.36).
narrative_ontology:measurement(john_tr_t1825, john_1_1_logos__orthodox_christological, theater_ratio, 1825, 0.34).
narrative_ontology:measurement(john_tr_t2025, john_1_1_logos__orthodox_christological, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(john_be_t325, john_1_1_logos__orthodox_christological, base_extractiveness, 325, 0.6).
narrative_ontology:measurement(john_be_t625, john_1_1_logos__orthodox_christological, base_extractiveness, 625, 0.75).
narrative_ontology:measurement(john_be_t925, john_1_1_logos__orthodox_christological, base_extractiveness, 925, 0.82).
narrative_ontology:measurement(john_be_t1225, john_1_1_logos__orthodox_christological, base_extractiveness, 1225, 0.85).
narrative_ontology:measurement(john_be_t1525, john_1_1_logos__orthodox_christological, base_extractiveness, 1525, 0.74).
narrative_ontology:measurement(john_be_t1825, john_1_1_logos__orthodox_christological, base_extractiveness, 1825, 0.6).
narrative_ontology:measurement(john_be_t2025, john_1_1_logos__orthodox_christological, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(john_su_t325, john_1_1_logos__orthodox_christological, suppression_requirement, 325, 0.5).
narrative_ontology:measurement(john_su_t625, john_1_1_logos__orthodox_christological, suppression_requirement, 625, 0.64).
narrative_ontology:measurement(john_su_t925, john_1_1_logos__orthodox_christological, suppression_requirement, 925, 0.8).
narrative_ontology:measurement(john_su_t1225, john_1_1_logos__orthodox_christological, suppression_requirement, 1225, 0.85).
narrative_ontology:measurement(john_su_t1525, john_1_1_logos__orthodox_christological, suppression_requirement, 1525, 0.75).
narrative_ontology:measurement(john_su_t1825, john_1_1_logos__orthodox_christological, suppression_requirement, 1825, 0.46).
narrative_ontology:measurement(john_su_t2025, john_1_1_logos__orthodox_christological, suppression_requirement, 2025, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(john_1_1_logos__orthodox_christological, identity_coordination).
narrative_ontology:affects_constraint(john_1_1_logos__orthodox_christological, john_1_1_logos__subordinationist).
narrative_ontology:affects_constraint(john_1_1_logos__orthodox_christological, john_1_1_logos__non_incarnational_monotheist).

% DUAL FORMULATION NOTE:
% john_1_1_logos decomposes into three readings because the single label 'the Logos' conflates separable claims: the Logos's ontological relation to the Father (orthodox vs subordinationist), the Logos's personhood (orthodox vs non-incarnational), and the reality of the incarnation. Each reading has its own extractiveness, its own victim set, and its own stakeholders; the family is linked through network.affects_constraints.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
