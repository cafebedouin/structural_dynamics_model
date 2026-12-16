% ============================================================================
% CONSTRAINT STORY: decalogue_image_prohibition__iconodule_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_decalogue_image_prohibition__iconodule_reading, []).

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
 *   constraint_id: decalogue_image_prohibition__iconodule_reading
 *   human_readable: Dulia Through Images to the Prototype (Iconodule Reading of the Decalogue Image Prohibition)
 *   domain: theology/religious authority/visual culture
 *
 * SUMMARY:
 *   A community that holds an invisible God must decide how visible things
 *   may be used in worship. The Decalogue's image prohibition is a fixed
 *   kernel that different parties read differently. This story instantiates
 *   the iconodule reading: the prohibition forbids worship (latria) directed
 *   at the image, but permits honor (dulia) that passes through the image to
 *   its prototype, and the Incarnation is taken to establish that matter can
 *   carry the divine to embodied worshippers. The iconoclast reading holds
 *   the same text to ban all religious imagery; the moderate iconoclast
 *   reading bans three-dimensional statuary while regulating two-dimensional
 *   images. The interval (726-843) covers the Byzantine controversy in which
 *   the readings were enforced against each other in turn.
 *
 * KEY AGENTS:
 *   - episcopal_interpretive_authority: agenda setter and beneficiary (institutional/constrained) - adjudicates the latria/dulia boundary, collects legitimacy and material support from administering it
 *   - imperial_authority: agenda setter (institutional/constrained) - convenes councils and enforces settlements, gains revenue and unity, is bounded by the church's doctrinal claim
 *   - icon_venerating_laity: primary beneficiary and secondary payer (moderate/constrained) - receives mediated access and the shared visual grammar, funds it, bears clerical judgment of intent
 *   - monastic_iconophile_communities: payer and secondary beneficiary (organized/identity_locked) - persecuted under iconoclast enforcement, ascendant after the restoration
 *   - iconoclast_clergy_and_monks: payer (organized/constrained) - administer during iconoclast periods, displaced at 787 and 843
 *   - icon_painters_and_workshops: payer (powerless/constrained) - produce the images, have no voice in defining orthodoxy, lose their livelihood when images are condemned
 *   - lay_women_venerators: excluded (powerless/constrained) - carry everyday devotion, hold no conciliar seat
 *   - non_christian_monotheist_critics: excluded (moderate/constrained) - their objection shapes the argument, they have no seat in it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(decalogue_image_prohibition__iconodule_reading, 0.38).
domain_priors:suppression_score(decalogue_image_prohibition__iconodule_reading, 0.46).
domain_priors:theater_ratio(decalogue_image_prohibition__iconodule_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconodule_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconodule_reading, suppression_requirement, 0.46).
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconodule_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconodule_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconodule_reading, resistance, 0.44).

% --- Constraint claim ---
narrative_ontology:constraint_claim(decalogue_image_prohibition__iconodule_reading, rope).
narrative_ontology:human_readable(decalogue_image_prohibition__iconodule_reading, "Dulia Through Images to the Prototype (Iconodule Reading of the Decalogue Image Prohibition)").
narrative_ontology:topic_domain(decalogue_image_prohibition__iconodule_reading, "theology/religious authority/visual culture").

domain_priors:requires_active_enforcement(decalogue_image_prohibition__iconodule_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(decalogue_image_prohibition__iconodule_reading, '7ebecff7-645b-4b14-84bf-7c9f3e48fe14').
narrative_ontology:cs_kernel_codification('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', fixed_text).
narrative_ontology:cs_authority_grounding('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', lineage).
narrative_ontology:cs_interpretation_layer_present('7ebecff7-645b-4b14-84bf-7c9f3e48fe14').
narrative_ontology:cs_reading_relation('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', decalogue_image_prohibition__iconoclast_reading, forecloses).
narrative_ontology:cs_reading_relation('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', decalogue_image_prohibition__moderate_iconoclast_reading, influences).
narrative_ontology:cs_axiom('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', foundational, incarnation_renders_matter_depictable).
narrative_ontology:cs_axiom_status(incarnation_renders_matter_depictable, holdable).
narrative_ontology:cs_axiom_grounding('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', incarnation_renders_matter_depictable, theological).
narrative_ontology:cs_axiom('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', foundational, relative_honor_terminates_in_the_prototype).
narrative_ontology:cs_axiom_status(relative_honor_terminates_in_the_prototype, holdable).
narrative_ontology:cs_axiom_grounding('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', relative_honor_terminates_in_the_prototype, deontological).
narrative_ontology:cs_axiom('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', secondary, conciliar_custody_of_orthodox_depiction).
narrative_ontology:cs_axiom_status(conciliar_custody_of_orthodox_depiction, holdable).
narrative_ontology:cs_axiom_grounding('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', conciliar_custody_of_orthodox_depiction, conventional).
narrative_ontology:cs_reference_frame('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', incarnational_iconic_theology).
narrative_ontology:cs_drift_state('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', contemporary_pluralist_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7ebecff7-645b-4b14-84bf-7c9f3e48fe14', '').
narrative_ontology:cs_kernel_id(decalogue_image_prohibition__iconodule_reading, decalogue_image_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__iconodule_reading, episcopal_interpretive_authority).
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__iconodule_reading, icon_venerating_laity).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconodule_reading, monastic_iconophile_communities).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconodule_reading, iconoclast_clergy_and_monks).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconodule_reading, icon_painters_and_workshops).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__iconodule_reading, monastic_iconophile_communities).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconodule_reading, icon_venerating_laity).
narrative_ontology:constraint_vindicates(decalogue_image_prohibition__iconodule_reading, incarnational_material_mediation).
narrative_ontology:constraint_vindicates(decalogue_image_prohibition__iconodule_reading, relative_veneration_passes_to_the_prototype).
narrative_ontology:constraint_vindicates(decalogue_image_prohibition__iconodule_reading, episcopal_custody_of_the_latria_dulia_boundary).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The bishops and patriarchs who decide what counts as an orthodox depiction and whether a given act of veneration is worship or honor. Their standing rests on a chain of patristic transmission and conciliar decision; they collect legitimacy, offerings, and institutional wealth by administering the boundary, and they cannot set the boundary aside without dissolving the office that makes them authorities. Under iconoclast emperors they were deposed and replaced; at Nicaea II (787) and the restoration (843) they presided over the reversal.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, episcopal_interpretive_authority, agenda_setter,
    institutional, civilizational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__iconodule_reading, episcopal_interpretive_authority, beneficiary).

% The emperors who convened the councils, issued the edicts, and enforced the settlements, confiscating monastic property and treating doctrinal uniformity as an instrument of political unity. They draw legitimacy and revenue from administering whichever settlement holds, but their reach into doctrine is bounded by the church's claim to define the faith; the iconodule position asserts that limit, and the imperial seat reversed itself twice as dynasties changed.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, imperial_authority, agenda_setter,
    institutional, generational, constrained, continental).

% Ordinary Christians who approach the divine through images, lamps, and shrines and who fund the churches and workshops that produce them. They receive a shared visual language, consolation, and a liturgy that does not require letters; they pay in donations, in deference to clerical judgment of their intentions, and, when enforcement turns against veneration, in fines, exile, or bodily punishment. To leave the practice is largely to leave the community.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, icon_venerating_laity, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__iconodule_reading, icon_venerating_laity, payer).

% Monks for whom veneration is woven into the ascetic and liturgical life. Under iconoclast enforcement they were the most visible resisters, subject to forced marriage, mutilation, and exile; compliance would mean ceasing to be what they are. When the restoration succeeded they moved to the center of church leadership and became beneficiaries of the settlement they had borne the cost of defending.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, monastic_iconophile_communities, payer,
    organized, biographical, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__iconodule_reading, monastic_iconophile_communities, beneficiary).

% Clergy and monastics who hold that veneration of images is idolatry. They administered the church during the iconoclast periods and were deposed or displaced at 787 and 843. Their objections shaped the iconodule argument even as they lost their offices; whether they recanted or withdrew determined what happened to them.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, iconoclast_clergy_and_monks, payer,
    organized, biographical, constrained, regional).

% Artisans who make the images from inherited models and canonical guides. They have no voice in defining orthodoxy, yet their work is judged orthodox or heretical by the hierarchy, and their livelihood collapses when images are destroyed and commissions stop. They carry the economic risk of a doctrinal judgment they cannot influence.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, icon_painters_and_workshops, payer,
    powerless, biographical, constrained, regional).

% Women who carry much of the everyday devotion around images and shrines and who appear prominently in resistance to iconoclast enforcement, but who hold no seat in the councils that decide what their practice means. Were they consulted they would contest both the prohibition and the restriction of their devotion to an inferior grade of honor; the definition is made without them.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, lay_women_venerators, excluded,
    powerless, immediate, constrained, local).

% Jewish and Muslim communities whose objection to Christian images shaped the terms of the eighth-century argument (the iconoclast case borrowed from it, the iconodule defense was written in its shadow), but who have no standing in the Christian councils and no stake in which Christian party prevails. Their critique is answered in the theology and never in the room.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconodule_reading, non_christian_monotheist_critics, excluded,
    moderate, generational, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(decalogue_image_prohibition__iconodule_reading, episcopal_interpretive_authority).
narrative_ontology:fixing_cost_class(decalogue_image_prohibition__iconodule_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared, cross-lingual visual grammar through which a dispersed worshipping community represents an invisible God without collapsing the creator-creature distinction: images are honored as relatives to their prototypes while worship is reserved to God alone, so that literate and illiterate participants share one liturgy.
% TRANSFER_FUNCTION: Moves honor, attention, and wealth. The laity's honor offered to an image is said to pass to the prototype in heaven; offerings, labor, and land flow from laity and treasury to churches, monasteries, and workshops; under enforcement, property, offices, and bodily safety flow between the parties according to which reading holds power.
% ABSENT_VOICES: Women devotees who carry the practice, painters who make the images, iconoclast monks after 843, and non-Christian monotheist critics: all would have something to say about the boundary and none holds a seat. The laity generally are catechized but not consulted.
% DISAPPEARANCE_RATIONALE: If the prohibition-with-permission vanished overnight, the liturgical and artistic order of the church (the icon screen, processions, saints' cults, pilgrimage economy, workshops) would reorganize, and the idolatry worry would lose its institutional answer, pushing practice toward either unrestricted image-worship or spontaneous aniconism.
% FOUNDING_PROBLEM: How may an embodied community whose God is invisible approach him through visible things without making the creature into the creator, and without severing the material means by which embodied worshippers approach the divine at all?
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties: the iconoclast tradition and later Reformation iconoclasm attest the idolatry problem is real; Jewish and Muslim critiques attest it from further outside; secular art historians document the community's material dependence on images. The iconodule hierarchy naturally attests it too, which is why its attestation alone would not settle the matter.
narrative_ontology:disappearance_verdict(decalogue_image_prohibition__iconodule_reading, world_rearranges).
narrative_ontology:founding_problem_status(decalogue_image_prohibition__iconodule_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(decalogue_image_prohibition__iconodule_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(decalogue_image_prohibition__iconodule_reading, 'none', 1).
narrative_ontology:epsilon_provenance(decalogue_image_prohibition__iconodule_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(decalogue_image_prohibition__iconodule_reading_tests).
:- end_tests(decalogue_image_prohibition__iconodule_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.38 at interval end): the arrangement imposes real costs on identifiable parties (interpretive dependency, material levy, persecution when enforcement turns) but is not primarily a rent-extraction structure; the mediation it provides is genuinely valued by those it governs. Suppression is 0.46: the latria/dulia boundary is canonically enforced rather than self-enforcing, and the enforcement capacity of the governing settlement is what the temporal series tracks. Theater is 0.22: the liturgical and catechetical function of images is real, with a smaller performative overlay in the conciliar claim-making (the 754 council claimed ecumenicity without the Roman see or the Eastern patriarchates; Nicaea II's formulas needed later glossing in the West). Accessibility collapse is 0.35: alternatives to images (word-based devotion, aniconic worship) remained available, which is why the prohibition could be enforced in both directions. Resistance is 0.44: each settlement met real resistance from the party it displaced. All three temporal series share one time grid (726, 740, 754, 767, 787, 815, 830, 843) so no metric is silently backfilled. The series is cyclical rather than monotonic, describing two enforcement cycles driven by dynastic succession; the oscillation itself imposed costs on the population regardless of direction, which is part of why the extractiveness series is high at the peaks rather than smoothly declining. Coordination type is declared as identity_coordination because the boundary between orthodox and heretic, and the community's sense of what it is, is the function whose failure would most directly break the arrangement (a secondary attachment function, binding the faithful to the saints, is real but subordinate).
 *
 * PERSPECTIVAL GAP:
 *   Seats at the same nominal power diverge by structural position. The episcopal and imperial authorities are both institutional, but the bishop's authority is constituted by custody of the boundary (exit is constrained because leaving the kernel dissolves the office), while the emperor's is bounded by the church's doctrinal claim and is reversible by a successor, as it was in 787 and 843. Among the organized seats, monastic communities are bound by identity to the practice, which makes their resistance non-negotiable, while iconoclast clergy are bound by office, which makes their position negotiable. The powerless seats (painters, women) carry the highest exposure with the least voice: painters bear the economic risk of doctrinal judgments, women bear the devotional labor without conciliar standing.
 *
 * DIRECTIONALITY LOGIC:
 *   The episcopal authority and the laity are declared beneficiaries: the boundary custodians because they collect legitimacy and material support from administering the distinction, the laity because the mediated access is real and valued. Both also pay: the laity funds the system and submits its intentions to clerical judgment; the hierarchy is bound by the kernel it administers. The declared victims are those who bear the prohibition's costs: monastic communities (identity-bound, persecuted when enforcement turns), iconoclast clergy (administratively displaced when the settlement reverses), and painters (economically destroyed when images are condemned). The imperial authority is declared on neither side because its position genuinely alternates with the settlement's direction: it enforces both and gains from both. Women and non-Christian critics are excluded: their practice or objection shapes the arrangement while they hold no seat in it.
 *
 * MANDATROPHY ANALYSIS:
 *   mandatrophy_resolved is not declared. The R5 interview records the founding problem as live: the idolatry question that generated the prohibition is still active across traditions, and the mediation question is still active inside the community that keeps the images. Declaring resolution would assert the kernel no longer constrains anything, and the interval's oscillation (enforcement in both directions with real costs) is evidence that it constrains a great deal. If the latria/dulia distinction were purely a post-hoc rationalization of a profitable cult, the arrangement would be extraction rather than the coordination the iconodule reading claims; the kernel_reading_location omega names that fork so the classification does not silently settle it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_latria_dulia,
    'This constraint is one reading of kernel decalogue_image_prohibition: where exactly do the readings disagree, and does the latria/dulia distinction genuinely bound the prohibition or only relocate it?',
    'Structural comparison with the sibling readings (iconoclast, moderate iconoclast) authored on the same referent, each with its own epsilon, beneficiary and victim sets, plus the historical record of how each reading''s enforcement distributed costs.',
    'If the iconoclast reading is correct, this constraint''s epsilon is high (material mediation is idolatry), its victims are the image-venerators, and the coordination claim is a cover story. If the iconodule reading is correct, epsilon stays moderate and the laity is a net beneficiary of the mediation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_latria_dulia, conceptual, 'Kernel disagreement: scope of the prohibition (all imagery vs. worship of imagery).').

omega_variable(
    incarnational_licence_scope,
    'Does the Incarnation''s sanctification of matter license only depictions of the incarnate Christ, or also images of saints, angels, and the Theotokos, and three-dimensional statues?',
    'Internal coherence of the reading''s argument from circumscriptibility (only what is circumscribed in the flesh is depictable), checked against how the saints are depicted and against the separate canonical question of statuary.',
    'If confined to Christ''s humanity, the honor directed to saint-images loses its prototype argument and extraction rises for the saints'' cult; if extended, the reading needs an additional principle (relational honor) to cover non-incarnate subjects, which weakens its distinctiveness from the moderate iconoclast reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(incarnational_licence_scope, conceptual, 'How far the incarnational argument extends.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression borne by image-venerators structural (imperial and conciliar coercion) or internalized (conscience formed by iconoclast teaching)?',
    'Post-restoration practice: whether venerators who regained legal freedom resumed the practice fully, or whether an internalized anxiety persisted as diminished, instruction-oriented devotion.',
    'If internalized, effective suppression is higher than the structural measure suggests and persists past 843, making the restoration''s theater ratio higher and the constraint''s extractiveness understated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized suppression of the practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(decalogue_image_prohibition__iconodule_reading, 726, 843).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(deca_tr_t726, decalogue_image_prohibition__iconodule_reading, theater_ratio, 726, 0.16).
narrative_ontology:measurement(deca_tr_t740, decalogue_image_prohibition__iconodule_reading, theater_ratio, 740, 0.2).
narrative_ontology:measurement(deca_tr_t754, decalogue_image_prohibition__iconodule_reading, theater_ratio, 754, 0.3).
narrative_ontology:measurement(deca_tr_t767, decalogue_image_prohibition__iconodule_reading, theater_ratio, 767, 0.26).
narrative_ontology:measurement(deca_tr_t787, decalogue_image_prohibition__iconodule_reading, theater_ratio, 787, 0.28).
narrative_ontology:measurement(deca_tr_t815, decalogue_image_prohibition__iconodule_reading, theater_ratio, 815, 0.22).
narrative_ontology:measurement(deca_tr_t830, decalogue_image_prohibition__iconodule_reading, theater_ratio, 830, 0.24).
narrative_ontology:measurement(deca_tr_t843, decalogue_image_prohibition__iconodule_reading, theater_ratio, 843, 0.22).

% Extraction over time
narrative_ontology:measurement(deca_be_t726, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 726, 0.3).
narrative_ontology:measurement(deca_be_t740, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 740, 0.44).
narrative_ontology:measurement(deca_be_t754, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 754, 0.56).
narrative_ontology:measurement(deca_be_t767, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 767, 0.72).
narrative_ontology:measurement(deca_be_t787, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 787, 0.26).
narrative_ontology:measurement(deca_be_t815, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 815, 0.52).
narrative_ontology:measurement(deca_be_t830, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 830, 0.62).
narrative_ontology:measurement(deca_be_t843, decalogue_image_prohibition__iconodule_reading, base_extractiveness, 843, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(deca_su_t726, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 726, 0.34).
narrative_ontology:measurement(deca_su_t740, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 740, 0.48).
narrative_ontology:measurement(deca_su_t754, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 754, 0.6).
narrative_ontology:measurement(deca_su_t767, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 767, 0.78).
narrative_ontology:measurement(deca_su_t787, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 787, 0.3).
narrative_ontology:measurement(deca_su_t815, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 815, 0.56).
narrative_ontology:measurement(deca_su_t830, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 830, 0.66).
narrative_ontology:measurement(deca_su_t843, decalogue_image_prohibition__iconodule_reading, suppression_requirement, 843, 0.46).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(decalogue_image_prohibition__iconodule_reading, identity_coordination).
narrative_ontology:affects_constraint(decalogue_image_prohibition__iconodule_reading, decalogue_image_prohibition__iconoclast_reading).
narrative_ontology:affects_constraint(decalogue_image_prohibition__iconodule_reading, decalogue_image_prohibition__moderate_iconoclast_reading).

% DUAL FORMULATION NOTE:
% The Decalogue image prohibition is a constraint family: this iconodule reading (material mediation permitted under the latria/dulia distinction), the iconoclast reading (all religious imagery banned), and the moderate iconoclast reading (statuary banned, 2D images regulated). The readings share a kernel and a referent but differ in epsilon: the iconoclast reading authors high extraction for image-venerators, while this reading authors moderate extraction with the laity as a net beneficiary.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
