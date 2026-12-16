% ============================================================================
% CONSTRAINT STORY: animal_moral_status__property_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_moral_status__property_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: animal_moral_status__property_reading
 *   human_readable: Animal Property Status (Interests Subordinate by Definition)
 *   domain: applied_ethics/animal_studies/legal_philosophy
 *
 * SUMMARY:
 *   This story is one reading of the animal_moral_status kernel: the property
 *   reading, which holds that animals are resources with no independent moral
 *   standing and that their interests count only as they serve human
 *   interests. The reading is codified in property law and in the
 *   anti-cruelty tradition that runs through owners. The declared
 *   beneficiaries are the seats that collect from the arrangement; no victims
 *   are declared, because this reading's own structure does not admit animals
 *   as moral patients (the welfare and abolitionist readings of the same
 *   kernel instantiate different victim sets and different extractiveness
 *   over the same referent). The claimed type records the reading's assertion
 *   that subordination is definitional rather than chosen; the metrics are
 *   authored independently and describe the arrangement's actual operation as
 *   an enforced, drifting institution.
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - - animal_agriculture_industry: Primary beneficiary (institutional/mobile) - converts animal bodies into commodities under secure title
 *   - - animal_keepers_and_owners: Beneficiary (moderate/constrained) - hold title, carry care duties and liability
 *   - - biomedical_research_institutions: Beneficiary (institutional/constrained) - use animals as research resources under property title
 *   - - animals_held_as_property: Excluded (powerless/trapped) - the beings the arrangement governs but does not seat
 *   - - animal_welfare_authorities: Agenda setter (institutional/constrained) - administer welfare within property categories
 *   - - courts_and_legislatures: Agenda setter (institutional/analytical) - define property status, standing, and welfare law
 *   - - animal_advocacy_organizations: Excluded from standing (organized/constrained) - contest the standing premise without party status
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_moral_status__property_reading, 0.18).
domain_priors:suppression_score(animal_moral_status__property_reading, 0.4).
domain_priors:theater_ratio(animal_moral_status__property_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_moral_status__property_reading, extractiveness, 0.18).
narrative_ontology:constraint_metric(animal_moral_status__property_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(animal_moral_status__property_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_moral_status__property_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(animal_moral_status__property_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_moral_status__property_reading, mountain).
narrative_ontology:human_readable(animal_moral_status__property_reading, "Animal Property Status (Interests Subordinate by Definition)").
narrative_ontology:topic_domain(animal_moral_status__property_reading, "applied_ethics/animal_studies/legal_philosophy").

domain_priors:requires_active_enforcement(animal_moral_status__property_reading).
domain_priors:emerges_naturally(animal_moral_status__property_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_moral_status__property_reading, '10061719-cefc-42d5-ae9f-d847b18a5920').
narrative_ontology:cs_kernel_codification('10061719-cefc-42d5-ae9f-d847b18a5920', formalized).
narrative_ontology:cs_authority_grounding('10061719-cefc-42d5-ae9f-d847b18a5920', lineage).
narrative_ontology:cs_interpretation_layer_present('10061719-cefc-42d5-ae9f-d847b18a5920').
narrative_ontology:cs_reading_relation('10061719-cefc-42d5-ae9f-d847b18a5920', animal_moral_status__abolitionist_reading, forecloses).
narrative_ontology:cs_reading_relation('10061719-cefc-42d5-ae9f-d847b18a5920', animal_moral_status__welfare_reading, influences).
narrative_ontology:cs_axiom('10061719-cefc-42d5-ae9f-d847b18a5920', foundational, animals_lack_independent_moral_standing).
narrative_ontology:cs_axiom_status(animals_lack_independent_moral_standing, holdable).
narrative_ontology:cs_axiom_grounding('10061719-cefc-42d5-ae9f-d847b18a5920', animals_lack_independent_moral_standing, deontological).
narrative_ontology:cs_axiom('10061719-cefc-42d5-ae9f-d847b18a5920', secondary, duties_regarding_animals_are_owner_mediated).
narrative_ontology:cs_axiom_status(duties_regarding_animals_are_owner_mediated, holdable).
narrative_ontology:cs_axiom_grounding('10061719-cefc-42d5-ae9f-d847b18a5920', duties_regarding_animals_are_owner_mediated, conventional).
narrative_ontology:cs_reference_frame('10061719-cefc-42d5-ae9f-d847b18a5920', dominion_property_framework).
narrative_ontology:cs_drift_state('10061719-cefc-42d5-ae9f-d847b18a5920', contemporary_sentience_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('10061719-cefc-42d5-ae9f-d847b18a5920', '').
narrative_ontology:cs_kernel_id(animal_moral_status__property_reading, animal_moral_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_moral_status__property_reading, animal_agriculture_industry).
narrative_ontology:constraint_beneficiary(animal_moral_status__property_reading, animal_keepers_and_owners).
narrative_ontology:constraint_beneficiary(animal_moral_status__property_reading, biomedical_research_institutions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Raises, confines, transports, and slaughters animals as productive assets. Title gives it secure control of breeding and housing, a liability framework in which welfare duties run through owners, and immunity from suits brought on the animals' behalf. It can move operations between jurisdictions, and it defends the position that animals are resources.
narrative_ontology:constraint_stakeholder(animal_moral_status__property_reading, animal_agriculture_industry, beneficiary,
    institutional, generational, mobile, global).

% Farmers, companion-animal owners, and hunters who hold title. They gain use, income, or companionship and carry duties of care, confinement obligations, and liability for damage. Keeping an animal at all runs through ownership; giving it up means giving the animal up.
narrative_ontology:constraint_stakeholder(animal_moral_status__property_reading, animal_keepers_and_owners, beneficiary,
    moderate, biographical, constrained, local).

% Use animals as research subjects under institutional oversight. Title is the legal basis for acquiring, housing, and using them, and it shields the institution from third-party suits. Alternatives are constrained by regulatory approval pathways and by the entrenched infrastructure of animal models.
narrative_ontology:constraint_stakeholder(animal_moral_status__property_reading, biomedical_research_institutions, beneficiary,
    institutional, generational, constrained, national).

% Bred, confined, transported, and killed as resources. They cannot object legally, cannot exit the relation, and in most jurisdictions have no party who can litigate on their behalf. Their suffering enters law only through owner-directed cruelty statutes or welfare standards, and under this reading their interests carry no independent weight.
narrative_ontology:constraint_stakeholder(animal_moral_status__property_reading, animals_held_as_property, excluded,
    powerless, immediate, trapped, global).

% Administer anti-cruelty statutes, licensing, and welfare standards. Their authority runs through owners: they inspect premises, prosecute neglect, and interpret 'unnecessary suffering,' typically within accepted husbandry practice and with agricultural carve-outs.
narrative_ontology:constraint_stakeholder(animal_moral_status__property_reading, animal_welfare_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Define animals as property, decide who may bring suit, and write welfare law. They have modified the arrangement at the margins (sentience clauses, welfare statutes, a few constitutional recognitions) while retaining property status and mostly denying animal standing. They hold the authority to change it.
narrative_ontology:constraint_stakeholder(animal_moral_status__property_reading, courts_and_legislatures, agenda_setter,
    institutional, generational, analytical, national).

% Litigate, campaign, rescue, and document. Courts have generally denied them standing to represent animals, and some jurisdictions restrict undercover investigation and rescue. They argue that animals' interests should count independently; the arrangement admits their claims mainly as claims about owner conduct or public morals.
narrative_ontology:constraint_stakeholder(animal_moral_status__property_reading, animal_advocacy_organizations, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_moral_status__property_reading, animal_agriculture_industry).
narrative_ontology:fixing_cost_class(animal_moral_status__property_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates responsibility for animals: title determines who feeds, shelters, confines, insures, and answers for damage; it resolves disputes over possession and use; and it channels anti-cruelty enforcement through identifiable owners. It also supplies the legal basis for food, fiber, research, and companionship uses.
% TRANSFER_FUNCTION: Moves animal bodies, labor, and lives into the food, fiber, research, and companionship economies; converts them into commodities held under title; transfers care and liability obligations to owners; passes value to consumers as low-cost animal products and to industries as margin.
% ABSENT_VOICES: Animals cannot appear: they have no standing, no party status, and in most jurisdictions no available guardian to litigate on their behalf. Animal advocacy organizations are heard in public discourse but are generally excluded as parties. The animals would contest the premise that their interests count for nothing.
% DISAPPEARANCE_RATIONALE: Title, custody, liability, and control of animals would become indeterminate overnight. Meat, dairy, egg, and research supply chains; veterinary practice; shelters; livestock insurance; and companion-animal keeping all rest on property categories. Some alternative allocation of responsibility would have to be constructed immediately, and the legal treatment of animals would be reopened in every jurisdiction at once.
% FOUNDING_PROBLEM: Animals are live, mobile, and capable of causing damage; humans need determinate rules for who controls, cares for, bears liability for, and can use them for food, labor, fiber, and research. Roman law and the common-law tradition built property categories (owned domestic animals, unowned wildlife) to answer that allocative problem, and the anti-cruelty tradition later added a public-morals overlay enforced through owners.
% FOUNDING_PROBLEM_CORROBORATION: The allocative problem is corroborated outside the beneficiary set: legal historians, property scholars, veterinary and shelter professionals, and even the advocacy organizations agree that title answers real custody and liability questions. The moral premise is not: the animal-use industries attest that subordination remains natural, while welfare scientists, legislatures and courts in several jurisdictions that have written sentience recognition into law, and animal advocacy organizations outside the beneficiary set attest that the standing premise no longer describes animals' capacities. No party outside the benefiting set attests the 'no independent moral standing' doctrine in its strong form.
narrative_ontology:disappearance_verdict(animal_moral_status__property_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_moral_status__property_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_moral_status__property_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_moral_status__property_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_moral_status__property_reading, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_moral_status__property_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(animal_moral_status__property_reading, ExtMetricName, E),
    domain_priors:suppression_score(animal_moral_status__property_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(animal_moral_status__property_reading),
    narrative_ontology:constraint_metric(animal_moral_status__property_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(animal_moral_status__property_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(animal_moral_status__property_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.18) because from this reading's seat the arrangement is primarily allocative: title assigns care, liability, and control, and the costs borne by owners and consumers are the ordinary costs of using a resource. That value is authored for the standing arrangement under contest as this reading sees it; the sibling readings of the same referent would author substantially higher values because they count costs this reading does not. Suppression (0.40) is the enforcement apparatus that maintains property categories: licensing, inspection, ownership registration, standing doctrine, and restrictions on investigation and rescue. Accessibility collapse (0.55) and resistance (0.55) record that alternatives to the no-standing doctrine are not foreclosed: welfare statutes, sentience clauses, and rights litigation exist and are contested, and the doctrine meets active opposition. Theater ratio (0.42) rises across the interval because the doctrine's substantive work is increasingly done by suffering-based welfare standards while the no-standing claim is maintained ritually. The claimed type (mountain) is the reading's assertion that subordination is definitional; the metrics do not corroborate mountain status, and that divergence is the measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. Animal agriculture and research institutions hold institutional power with mobile or constrained exits and collect the gains: from their seats the arrangement is a stable legal framework. Keepers hold moderate power with constrained exits: they collect use and companionship but carry duties and liability. Animals hold no power and no exit and are not seated as parties: under this reading that is because they have no standing; under its siblings the same fact is the core violation. Welfare authorities and courts hold institutional power to modify the arrangement at the margins, and advocacy organizations hold organized power but no standing. The engine computes each seat's type from this structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations drive directionality: animal agriculture, keepers, and research institutions are beneficiaries, so they sit toward the beneficiary end. No victim group is declared under this reading, because its structure does not admit animals as moral patients whose interests are set back; animals are listed on the agent surface as excluded, not as payers. The sibling readings declare animals as bearers of interests and would derive high directionality for them. Advocacy organizations are excluded from standing rather than extracted from, so no override is authored: the derivation from beneficiary declarations and exit options already captures the structure.
 *
 * MANDATROPHY ANALYSIS:
 *   A mandatrophy reading asks whether the no-standing doctrine has outlived its function. Its coordination function (title, custody, liability) is live: if the arrangement vanished, allocation would have to be reconstructed. Its standing denial is weaker: enforcement increasingly turns on animal suffering, and the doctrine is defended largely by the seats that collect from it. The classification must not read persistence as coordination. Because the gains are captured by a concentrated seat and the cost of fixing is prohibitive for whoever could fix it, persistence here is consistent with capture as much as with genuine coordination; the naturality omega records the unresolved part.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    naturality_of_property_status,
    'Is animal property status with no independent moral standing an unchangeable feature of the natural order, or a constructed legal-moral arrangement maintained by identifiable beneficiaries?',
    'Comparative legal history of jurisdictions that moved from pure property toward sentience recognition, the documented distribution of gains to animal-use industries, and the empirical question of animal sentience.',
    'If constructed, the naturality claim fails (false-summit signature) and the arrangement classifies as an enforced, beneficiary-capturing structure; if natural, the declared beneficiaries are incidental and the claim stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(naturality_of_property_status, conceptual, 'Whether the no-standing doctrine is natural bedrock or a maintained construction.').

omega_variable(
    kernel_reading_contest,
    'This file is the property_reading of the animal_moral_status kernel; what would the sibling readings change structurally?',
    'Compare against the welfare_reading and abolitionist_reading stories on the same kernel. The disagreement is located in the standing premise (moral status requires agency vs sentience vs intrinsic individuality), which changes the victim set (none here; animals as welfare-bearers there; animals as rights-bearers there), extractiveness (very low here; moderate and high there), and whether use is constrained at all.',
    'If the standing premise turns out to be sentience-based, this reading''s zero-standing structure classifies as extraction; if agency-based, it remains allocative coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Committer structure: property reading of the animal_moral_status kernel, siblings welfare and abolitionist.').

omega_variable(
    waste_or_suffering_basis,
    'Does the operative cruelty constraint regulate only waste and owner interest, or animal suffering itself?',
    'Statutory and prosecutorial history of anti-cruelty enforcement: whether prosecutions require economic loss or owner interest, or whether animal suffering alone suffices.',
    'If suffering alone suffices in practice, the welfare reading is already partly instantiated inside the property regime''s enforcement machinery, and theater_ratio should be read as high: the no-standing doctrine performs less real work than it claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(waste_or_suffering_basis, empirical, 'Whether anti-cruelty enforcement tracks owner interest or animal suffering.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_moral_status__property_reading, 1900, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t1900, animal_moral_status__property_reading, theater_ratio, 1900, 0.15).
narrative_ontology:measurement(anim_tr_t1950, animal_moral_status__property_reading, theater_ratio, 1950, 0.25).
narrative_ontology:measurement(anim_tr_t1975, animal_moral_status__property_reading, theater_ratio, 1975, 0.32).
narrative_ontology:measurement(anim_tr_t2000, animal_moral_status__property_reading, theater_ratio, 2000, 0.38).
narrative_ontology:measurement(anim_tr_t2026, animal_moral_status__property_reading, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(anim_be_t1900, animal_moral_status__property_reading, base_extractiveness, 1900, 0.1).
narrative_ontology:measurement(anim_be_t1950, animal_moral_status__property_reading, base_extractiveness, 1950, 0.13).
narrative_ontology:measurement(anim_be_t1975, animal_moral_status__property_reading, base_extractiveness, 1975, 0.15).
narrative_ontology:measurement(anim_be_t2000, animal_moral_status__property_reading, base_extractiveness, 2000, 0.17).
narrative_ontology:measurement(anim_be_t2026, animal_moral_status__property_reading, base_extractiveness, 2026, 0.18).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t1900, animal_moral_status__property_reading, suppression_requirement, 1900, 0.15).
narrative_ontology:measurement(anim_su_t1950, animal_moral_status__property_reading, suppression_requirement, 1950, 0.22).
narrative_ontology:measurement(anim_su_t1975, animal_moral_status__property_reading, suppression_requirement, 1975, 0.3).
narrative_ontology:measurement(anim_su_t2000, animal_moral_status__property_reading, suppression_requirement, 2000, 0.36).
narrative_ontology:measurement(anim_su_t2026, animal_moral_status__property_reading, suppression_requirement, 2026, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_moral_status__property_reading, resource_allocation).
narrative_ontology:affects_constraint(animal_moral_status__property_reading, animal_moral_status__welfare_reading).
narrative_ontology:affects_constraint(animal_moral_status__property_reading, animal_moral_status__abolitionist_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the animal_moral_status kernel: the same standing referent read three ways. This story is the property reading; the welfare and abolitionist readings share the referent but author different extractiveness (very low here; moderate and high there), different victim sets (none here; animals as welfare-bearers and as rights-bearers there), and different treatment of use (unconstrained except for waste here; regulated use and no use there).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
