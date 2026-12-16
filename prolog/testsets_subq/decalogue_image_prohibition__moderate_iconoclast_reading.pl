% ============================================================================
% CONSTRAINT STORY: decalogue_image_prohibition__moderate_iconoclast_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_decalogue_image_prohibition__moderate_iconoclast_reading, []).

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
 *   constraint_id: decalogue_image_prohibition__moderate_iconoclast_reading
 *   human_readable: Regulated Flat-Image Permission under a Statuary Ban
 *   domain: theology/religious authority/visual culture
 *
 * SUMMARY:
 *   A religious authority administers the image prohibition by a graded rule:
 *   three-dimensional devotional figures are banned outright, while
 *   two-dimensional images are permitted under a licensing and inspection
 *   regime. The rule is presented as a calibrated compromise between the
 *   danger of idolatry and the needs of devotional life. Structurally the
 *   calibration is where the extraction lives: every permitted category must
 *   be defined, every workshop licensed, every image inspected, every abuse
 *   adjudicated, and the jurisdiction that performs these tasks is the seat
 *   that collects their fees and the confiscated goods. The coordination
 *   story is real; the authored metrics describe what the apparatus actually
 *   does.
 *
 * KEY AGENTS:
 *   - image_regulatory_consistory: primary administrator and beneficiary (institutional/arbitrage) â sets the permitted-media boundary and collects licensing fees
 *   - civil_magistracy: coercive enforcer (powerful/mobile) â supplies seizure, fines, and closure
 *   - approved_icon_workshops: licensed beneficiary (organized/constrained) â holds the permitted production monopoly
 *   - devotional_sculptors: primary target (organized/trapped) â categorical prohibition with no licensed path
 *   - itinerant_image_makers: target (powerless/trapped) â unlicensed production, whole livelihood seizable
 *   - lay_faithful: mixed seat (moderate/constrained) â receives permitted images, pays passed-through costs, is audited
 *   - monastic_image_devotion_communities: identity-locked target (organized/identity_locked) â bears deposition and exile rather than comply
 *   - art_historian_observer: analytical observer (analytical/analytical) â reconstructs the regime from tribunal and material records
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(decalogue_image_prohibition__moderate_iconoclast_reading, 0.62).
domain_priors:suppression_score(decalogue_image_prohibition__moderate_iconoclast_reading, 0.68).
domain_priors:theater_ratio(decalogue_image_prohibition__moderate_iconoclast_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(decalogue_image_prohibition__moderate_iconoclast_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(decalogue_image_prohibition__moderate_iconoclast_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(decalogue_image_prohibition__moderate_iconoclast_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(decalogue_image_prohibition__moderate_iconoclast_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(decalogue_image_prohibition__moderate_iconoclast_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(decalogue_image_prohibition__moderate_iconoclast_reading, snare).
narrative_ontology:human_readable(decalogue_image_prohibition__moderate_iconoclast_reading, "Regulated Flat-Image Permission under a Statuary Ban").
narrative_ontology:topic_domain(decalogue_image_prohibition__moderate_iconoclast_reading, "theology/religious authority/visual culture").

domain_priors:requires_active_enforcement(decalogue_image_prohibition__moderate_iconoclast_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(decalogue_image_prohibition__moderate_iconoclast_reading, '7b310480-af3f-44b3-acaa-b751224460b6').
narrative_ontology:cs_kernel_codification('7b310480-af3f-44b3-acaa-b751224460b6', fixed_text).
narrative_ontology:cs_authority_grounding('7b310480-af3f-44b3-acaa-b751224460b6', extraction).
narrative_ontology:cs_interpretation_layer_present('7b310480-af3f-44b3-acaa-b751224460b6').
narrative_ontology:cs_reading_relation('7b310480-af3f-44b3-acaa-b751224460b6', decalogue_image_prohibition__iconoclast_reading, forecloses).
narrative_ontology:cs_reading_relation('7b310480-af3f-44b3-acaa-b751224460b6', decalogue_image_prohibition__iconodule_reading, influences).
narrative_ontology:cs_axiom('7b310480-af3f-44b3-acaa-b751224460b6', foundational, medium_dimensionality_tracks_idolatry_risk).
narrative_ontology:cs_axiom_status(medium_dimensionality_tracks_idolatry_risk, holdable).
narrative_ontology:cs_axiom_grounding('7b310480-af3f-44b3-acaa-b751224460b6', medium_dimensionality_tracks_idolatry_risk, empirically_contingent).
narrative_ontology:cs_axiom('7b310480-af3f-44b3-acaa-b751224460b6', foundational, regulated_flat_image_permitted).
narrative_ontology:cs_axiom_status(regulated_flat_image_permitted, holdable).
narrative_ontology:cs_axiom_grounding('7b310480-af3f-44b3-acaa-b751224460b6', regulated_flat_image_permitted, instrumental).
narrative_ontology:cs_reference_frame('7b310480-af3f-44b3-acaa-b751224460b6', graded_prohibition_with_regulatory_oversight).
narrative_ontology:cs_drift_state('7b310480-af3f-44b3-acaa-b751224460b6', contemporary_pluralist_image_culture, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7b310480-af3f-44b3-acaa-b751224460b6', '').
narrative_ontology:cs_kernel_id(decalogue_image_prohibition__moderate_iconoclast_reading, decalogue_image_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__moderate_iconoclast_reading, image_regulatory_consistory).
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__moderate_iconoclast_reading, approved_icon_workshops).
narrative_ontology:constraint_victim(decalogue_image_prohibition__moderate_iconoclast_reading, devotional_sculptors).
narrative_ontology:constraint_victim(decalogue_image_prohibition__moderate_iconoclast_reading, itinerant_image_makers).
narrative_ontology:constraint_victim(decalogue_image_prohibition__moderate_iconoclast_reading, lay_faithful).
narrative_ontology:constraint_victim(decalogue_image_prohibition__moderate_iconoclast_reading, monastic_image_devotion_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__moderate_iconoclast_reading, lay_faithful).
narrative_ontology:constraint_vindicates(decalogue_image_prohibition__moderate_iconoclast_reading, second_commandment_binding_force).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the prohibition: rules on which media are permitted, licenses workshops, inspects finished works, and adjudicates abuse complaints. It collects licensing fees and the proceeds of confiscated stock, and its jurisdiction grows with every new permitted category it must define and police. It could relax or tighten the line at will, which is why the exact boundary of the rule is never finally settled.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, image_regulatory_consistory, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__moderate_iconoclast_reading, image_regulatory_consistory, beneficiary).

% Supplies the coercive arm: seizure of prohibited statuary, fines, forced closure of workshops, and the policing of private possession. It enforces for doctrinal order and political loyalty rather than revenue; seized goods and penalties flow to the consistory's tribunal. It can decline to enforce, so its zeal is a variable the consistory must continually negotiate.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, civil_magistracy, agenda_setter,
    powerful, generational, mobile, national).

% Hold licenses to produce two-dimensional devotional images. The statuary ban removes their principal competitor and the licensing barrier excludes unlicensed makers, so the surviving commissions come to them. The benefit is conditional and precarious: a license can be suspended for iconographic deviation, and they absorb the inspection costs that come with permission.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, approved_icon_workshops, beneficiary,
    organized, biographical, constrained, regional).

% Guild producers of three-dimensional devotional figures. Their product is categorically prohibited: stock is seized, commissions are voided, guild privileges are revoked, and molds and tools are treated as evidence of intent. They can shift to secular work or to clandestine production, both of which forfeit the guild standing that made the craft viable. There is no licensed path to continue.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, devotional_sculptors, payer,
    organized, biographical, trapped, regional).

% Unlicensed painters and carvers working for rural parishes and households. They cannot afford the licensing process, their work is judged against standards they had no part in setting, and seizure of their output is their entire livelihood. Compliance would require capital, patronage, and fluency in an iconographic manual none of them can obtain.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, itinerant_image_makers, payer,
    powerless, immediate, trapped, regional).

% Receive approved two-dimensional images and are denied three-dimensional ones, including for domestic devotion. They pay the licensing costs passed through into prices, and their devotion is auditable: possessing an unapproved image is grounds for penance. They can move to a compliant parish or keep unapproved objects privately, but neither option escapes the rule.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, lay_faithful, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__moderate_iconoclast_reading, lay_faithful, beneficiary).

% Hold that images are a legitimate medium of devotion and continue producing and venerating them, including three-dimensional figures. They bear deposition, seizure, exile, and the closure of their houses. Exit would mean abandoning the practice that constitutes their communal identity, so they stay and are punished rather than comply.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, monastic_image_devotion_communities, payer,
    organized, generational, identity_locked, continental).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__moderate_iconoclast_reading, monastic_image_devotion_communities, excluded).

% Reconstructs the regime from surviving inventories, tribunal records, and the material record of what was destroyed. Takes no part in the dispute, and can see that the permitted corpus expanded steadily while the stated rationale for the prohibition stayed fixed.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__moderate_iconoclast_reading, art_historian_observer, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(decalogue_image_prohibition__moderate_iconoclast_reading, image_regulatory_consistory).
narrative_ontology:fixing_cost_class(decalogue_image_prohibition__moderate_iconoclast_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines a shared, legible grammar for devotional images so that a community can worship with visual media while bounding the risk of treating the artifact as divine. It also coordinates production: one censored corpus instead of a chaotic market of competing sacred objects.
% TRANSFER_FUNCTION: Moves labor, licensing fees, and confiscated stock from sculptors, unlicensed painters, and the laity to the consistory and its licensed workshops. It also moves devotional access: the faithful surrender three-dimensional devotion in exchange for supervised flat images.
% ABSENT_VOICES: Sculptors and the monastic communities who defend image devotion are excluded from the tribunal's deliberations even though they are its objects; the laity have no seat at all. If present they would argue that the dimensionality line tracks administrative convenience rather than idolatry risk, and that the licensing regime manufactures the categories of abuse it then polices. Their absence is what allows the rule to be described as a compromise.
% DISAPPEARANCE_RATIONALE: If the prohibition and its licensing apparatus vanished overnight, three-dimensional devotional production would resume within a season, the consistory would lose its jurisdiction and fee base, the licensed workshops would lose their protected market, monastic houses would re-emerge as centers of image devotion, and the iconographic manual would lose its authority. The visual culture of the community, not merely its legal code, would reorganize.
% FOUNDING_PROBLEM: How can a community that reads its foundational text as forbidding images maintain a visual devotional culture without sliding into the worship of artifacts?
% FOUNDING_PROBLEM_CORROBORATION: The consistory attests that the idolatry risk is still live and cites abuse cases from its own tribunal. Outside the beneficiary set, the monastic communities attest that the risk is already bounded by iconographic convention and that the dimensionality line is arbitrary, and the art historian's reconstruction of a steadily expanding permitted corpus supports the view that the regulation now serves jurisdiction rather than protection. No sculptors' guild testimony survives; it was never recorded.
narrative_ontology:disappearance_verdict(decalogue_image_prohibition__moderate_iconoclast_reading, world_rearranges).
narrative_ontology:founding_problem_status(decalogue_image_prohibition__moderate_iconoclast_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(decalogue_image_prohibition__moderate_iconoclast_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(decalogue_image_prohibition__moderate_iconoclast_reading, 'none', 1).
narrative_ontology:epsilon_provenance(decalogue_image_prohibition__moderate_iconoclast_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(decalogue_image_prohibition__moderate_iconoclast_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(decalogue_image_prohibition__moderate_iconoclast_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(decalogue_image_prohibition__moderate_iconoclast_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 because the compliance cost is real and recurring (licensing, inspection, iconographic conformity) but not total: two-dimensional production continues and is substantial. Suppression is 0.68, higher than extractiveness, because the statuary ban is categorical and enforced by seizure rather than by price. Theater is 0.42 and rising: a growing share of inspection effort goes to procedural conformity (approved materials, canonical proportions) whose connection to idolatry risk is asserted rather than demonstrated. Accessibility collapse is 0.45: alternatives survive (flat images, domestic aniconic devotion, compliant parishes, clandestine production), so the option set is constrained rather than closed. Resistance is 0.55: monastic communities and sculptors actively contest the rule while the laity mostly comply. All three tracked metrics are authored on one shared six-point grid so every metric has a value at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the consistory's seat the rule is a prudent boundary protecting the community from the degradation of worship, and it must be maintained by continuous adjudication. From the sculptors' seat the same rule is expropriation: their craft is redefined as a crime and their guild standing is voided with no permitted path. From the lay seat it is at once a service (images remain available) and a tax (prices carry licensing costs, possession is auditable). The engine computes these divergences from power, exit, and role data; the story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The consistory is declared a beneficiary because it collects fees and jurisdiction, and it holds the agenda_setter role because it administers the rule, so its d should sit near the beneficiary end despite being the enforcer. The approved workshops are beneficiaries of the permission but constrained ones, since a license is revocable and inspected; their d should sit above the consistory's. Sculptors and itinerant makers are targets: categorical prohibition, trapped exit, no licensed path, so their d sits near the full-target end. The lay faithful are mixed: they receive permitted images but pay for them and are audited, so their d sits near the middle. Monastic communities are identity-locked targets: exit would mean abandoning the practice that constitutes them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the regulatory apparatus still serves the problem it was built for. If the anti-idolatry function is genuine and the burden is its price, the constraint is a hybrid of coordination and extraction. If the burden has become the function, the same structure is extraction with a theological cover story. The story records both sides honestly: the coordination is real (a shared iconographic grammar does let a community worship with images), and the extraction is asymmetric (the beneficiaries are also the enforcers, and the payers cannot exit). That question is left to the omega regulatory_burden_proportionality rather than settled by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel decalogue_image_prohibition (the moderate_iconoclast_reading). Where is the disagreement located, and what would a sibling reading change structurally?',
    'Compare this story against the sibling readings of the same kernel: the iconoclast_reading (all religious imagery prohibited) and the iconodule_reading (honor through images to their prototypes permitted; the Incarnation sanctifies matter).',
    'If the disagreement is located in the dimensionality criterion rather than in the legitimacy of images as such, the extraction measured here is attributable to the regulatory apparatus rather than to the prohibition itself; if sibling readings carry the same regulatory burden, the burden is a property of the kernel, not of this reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading provenance: the structural location of the disagreement among readings.').

omega_variable(
    regulatory_burden_proportionality,
    'Does the licensing and inspection apparatus actually reduce idolatry abuse, or does it mostly produce the categories of abuse it then polices?',
    'Compare abuse-case rates in the consistory''s tribunal records against the density of approved images, and against periods of lax enforcement at comparable image density.',
    'If the apparatus does not reduce abuse, the extraction measured here is pure gatekeeping and the constraint is extraction on the reading''s own terms; if it does, part of the measured extraction is the price of the coordination the reading claims.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regulatory_burden_proportionality, empirical, 'Whether the regulatory burden tracks idolatry risk or institutional self-perpetuation.').

omega_variable(
    dimensionality_criterion_grounding,
    'Is the two-dimensional/three-dimensional line grounded in a difference in idolatry risk, or in the administrative tractability of the medium?',
    'Examine the tribunal''s recorded grounds of condemnation: if three-dimensional works are condemned for their ritual treatment (kissing, crowning, clothing, procession) rather than for their dimensionality, the criterion is a proxy for ritual engagement rather than for the medium.',
    'If the criterion is administrative rather than risk-based, the statuary ban selects its victims by the medium''s capacity for ritual treatment rather than by any distinctive danger, which strengthens the extraction reading of the whole regime.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dimensionality_criterion_grounding, conceptual, 'Whether the medium distinction tracks risk or administrability.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(decalogue_image_prohibition__moderate_iconoclast_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(decalogue_image_moderate_tr_t0, decalogue_image_prohibition__moderate_iconoclast_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(decalogue_image_moderate_tr_t6, decalogue_image_prohibition__moderate_iconoclast_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(decalogue_image_moderate_tr_t12, decalogue_image_prohibition__moderate_iconoclast_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(decalogue_image_moderate_tr_t18, decalogue_image_prohibition__moderate_iconoclast_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(decalogue_image_moderate_tr_t24, decalogue_image_prohibition__moderate_iconoclast_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(decalogue_image_moderate_tr_t30, decalogue_image_prohibition__moderate_iconoclast_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(decalogue_image_moderate_be_t0, decalogue_image_prohibition__moderate_iconoclast_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(decalogue_image_moderate_be_t6, decalogue_image_prohibition__moderate_iconoclast_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(decalogue_image_moderate_be_t12, decalogue_image_prohibition__moderate_iconoclast_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(decalogue_image_moderate_be_t18, decalogue_image_prohibition__moderate_iconoclast_reading, base_extractiveness, 18, 0.58).
narrative_ontology:measurement(decalogue_image_moderate_be_t24, decalogue_image_prohibition__moderate_iconoclast_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(decalogue_image_moderate_be_t30, decalogue_image_prohibition__moderate_iconoclast_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(decalogue_image_moderate_su_t0, decalogue_image_prohibition__moderate_iconoclast_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(decalogue_image_moderate_su_t6, decalogue_image_prohibition__moderate_iconoclast_reading, suppression_requirement, 6, 0.55).
narrative_ontology:measurement(decalogue_image_moderate_su_t12, decalogue_image_prohibition__moderate_iconoclast_reading, suppression_requirement, 12, 0.59).
narrative_ontology:measurement(decalogue_image_moderate_su_t18, decalogue_image_prohibition__moderate_iconoclast_reading, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(decalogue_image_moderate_su_t24, decalogue_image_prohibition__moderate_iconoclast_reading, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(decalogue_image_moderate_su_t30, decalogue_image_prohibition__moderate_iconoclast_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(decalogue_image_prohibition__moderate_iconoclast_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(decalogue_image_prohibition__moderate_iconoclast_reading, decalogue_image_prohibition__iconoclast_reading).
narrative_ontology:affects_constraint(decalogue_image_prohibition__moderate_iconoclast_reading, decalogue_image_prohibition__iconodule_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the decalogue_image_prohibition constraint family. The kernel is a single persisting commitment (the binding force of the image prohibition); each reading instantiates a different constraint with its own extractiveness, beneficiary structure, and victim set. This reading's distinctive structure is the regulatory clause: it does not settle the legitimacy of images in principle but instead administers a graded permission, which is what makes the consistory's jurisdiction the central seat of the arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
