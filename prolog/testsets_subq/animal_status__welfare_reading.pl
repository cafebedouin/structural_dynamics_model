% ============================================================================
% CONSTRAINT STORY: animal_status__welfare_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_status__welfare_reading, []).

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
 *   constraint_id: animal_status__welfare_reading
 *   human_readable: Welfare-Constrained Animal Use Regime
 *   domain: ethics/legal/political_economy
 *
 * SUMMARY:
 *   This constraint is the welfare reading of the animal_status kernel:
 *   animals are sentient beings whose interests constrain human use without
 *   prohibiting it. The arrangement it describes is the welfare-governed use
 *   regime, from the Animal Welfare Act and slaughter statutes through the
 *   agencies that inspect and prosecute, the industries that hold animals as
 *   property, and the reform organizations that lobby and litigate inside the
 *   framework. Base extractiveness is authored for the standing arrangement
 *   as this reading assesses it: because instrumental use is permitted, the
 *   costs it imposes are not counted as wrongful extraction, while gratuitous
 *   harm and harms outside the protective floor are. The reading's own
 *   account is that it is a moral advance over pure property status; the
 *   critics' account is that the exemption structure keeps the operative
 *   floor at or below existing practice, so the framework's principal product
 *   is legitimation. The sibling readings are separate constraints in the
 *   same family, linked through network.affects_constraints; they share the
 *   referent and assess it differently.
 *
 * KEY AGENTS:
 *   - farmed_animals: Primary target (powerless/trapped) - bear the material costs of use; most are outside enforceable welfare standards.
 *   - animals_in_cruelty_cases: Target (powerless/trapped) - the class the framework explicitly protects and prosecutes on behalf of.
 *   - animal_agribusiness: Primary beneficiary (organized/mobile) - collects the value animals produce and benefits from a floor set at or below practice.
 *   - slaughterhouse_workers: Target (moderate/constrained) - bear injury and trauma costs, largely unrepresented in standard-setting.
 *   - animal_welfare_authorities: Agenda setter (institutional/constrained) - administer the statutory floor; constrained by exemptions and inspection capacity.
 *   - welfare_reform_organizations: Agenda setter (organized/constrained) - work inside the framework and draw standing and funding from it.
 *   - animal_consumers: Beneficiary, secondary payer (moderate/mobile) - receive cheap goods and moral comfort from labels.
 *   - abolitionist_advocates: Excluded (organized/constrained) - reject the framework's premise; kept outside standard-setting.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_status__welfare_reading, 0.45).
domain_priors:suppression_score(animal_status__welfare_reading, 0.6).
domain_priors:theater_ratio(animal_status__welfare_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_status__welfare_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(animal_status__welfare_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(animal_status__welfare_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_status__welfare_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(animal_status__welfare_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_status__welfare_reading, tangled_rope).
narrative_ontology:human_readable(animal_status__welfare_reading, "Welfare-Constrained Animal Use Regime").
narrative_ontology:topic_domain(animal_status__welfare_reading, "ethics/legal/political_economy").

domain_priors:requires_active_enforcement(animal_status__welfare_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_status__welfare_reading, '5281b084-0252-4d49-a264-e6ce3cffda68').
narrative_ontology:cs_kernel_codification('5281b084-0252-4d49-a264-e6ce3cffda68', formalized).
narrative_ontology:cs_authority_grounding('5281b084-0252-4d49-a264-e6ce3cffda68', practice).
narrative_ontology:cs_interpretation_layer_present('5281b084-0252-4d49-a264-e6ce3cffda68').
narrative_ontology:cs_reading_relation('5281b084-0252-4d49-a264-e6ce3cffda68', animal_status__abolitionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('5281b084-0252-4d49-a264-e6ce3cffda68', animal_status__property_reading, influences).
narrative_ontology:cs_axiom('5281b084-0252-4d49-a264-e6ce3cffda68', foundational, sentient_animals_have_independent_moral_standing).
narrative_ontology:cs_axiom_status(sentient_animals_have_independent_moral_standing, holdable).
narrative_ontology:cs_axiom_grounding('5281b084-0252-4d49-a264-e6ce3cffda68', sentient_animals_have_independent_moral_standing, deontological).
narrative_ontology:cs_axiom('5281b084-0252-4d49-a264-e6ce3cffda68', foundational, instrumental_use_permissible_under_welfare_protection).
narrative_ontology:cs_axiom_status(instrumental_use_permissible_under_welfare_protection, holdable).
narrative_ontology:cs_axiom_grounding('5281b084-0252-4d49-a264-e6ce3cffda68', instrumental_use_permissible_under_welfare_protection, instrumental).
narrative_ontology:cs_axiom('5281b084-0252-4d49-a264-e6ce3cffda68', secondary, unnecessary_suffering_as_operative_limit).
narrative_ontology:cs_axiom_status(unnecessary_suffering_as_operative_limit, holdable).
narrative_ontology:cs_axiom_grounding('5281b084-0252-4d49-a264-e6ce3cffda68', unnecessary_suffering_as_operative_limit, conventional).
narrative_ontology:cs_reference_frame('5281b084-0252-4d49-a264-e6ce3cffda68', sentient_interest_as_use_limit).
narrative_ontology:cs_drift_state('5281b084-0252-4d49-a264-e6ce3cffda68', contemporary_industrial_animal_agriculture, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5281b084-0252-4d49-a264-e6ce3cffda68', '').
narrative_ontology:cs_kernel_id(animal_status__welfare_reading, animal_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_status__welfare_reading, animal_agribusiness).
narrative_ontology:constraint_beneficiary(animal_status__welfare_reading, animal_consumers).
narrative_ontology:constraint_victim(animal_status__welfare_reading, farmed_animals).
narrative_ontology:constraint_victim(animal_status__welfare_reading, animals_in_cruelty_cases).
narrative_ontology:constraint_victim(animal_status__welfare_reading, slaughterhouse_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(animal_status__welfare_reading, animal_consumers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Raised, confined, transported, and killed as agricultural inputs. They bear crowding, mutilation without anesthesia, long transport, and slaughter; the statutory floor covers only some species and some practices, and 'accepted husbandry practices' define most routine treatment as lawful. They cannot exit, testify, organize, or vote; their interests enter the process only through human proxies. From where they stand the arrangement is a closed trap whose terms are set entirely by others.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, farmed_animals, payer,
    powerless, immediate, trapped, national).

% Companion and stray animals taken up in cruelty investigations. They are the class the framework explicitly recognizes: prosecutors, shelters, and veterinarians act on their behalf, and their harm is the kind the reading counts as gratuitous. Outcomes still depend on local resources; many are killed in shelters for want of placement, and those kept for hoarding or fighting are held as evidence. They have no voice and no exit; the enforcement machinery is their only representative.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, animals_in_cruelty_cases, payer,
    powerless, immediate, trapped, local).

% Owns and manages the animals as production inputs. Collects the value the animals produce and the market access a welfare-certified system confers, while compliance costs are bounded by a floor written at or below current practice. Participates in standard-setting through trade associations, comment processes, and political access. If a jurisdiction tightens, capital can restructure or relocate; if a jurisdiction loosens, margins widen.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, animal_agribusiness, beneficiary,
    organized, generational, mobile, global).

% Perform the killing and dismemberment. Bear elevated injury rates, repetitive strain, and psychological harm; wages are low and turnover high. Welfare rules focus on the animal's pain at slaughter and rarely treat the worker's experience as part of the standard. They can change jobs in principle but are constrained by labor markets, immigration status, and the geography of the industry.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, slaughterhouse_workers, payer,
    moderate, biographical, constrained, local).

% Legislatures and agencies that write welfare standards, license and inspect facilities, and prosecute cruelty cases. Their mandate and budget depend on the framework's legitimacy; their discretion is bounded by statutory exemptions, mandatory industry consultation, and inspection capacity that covers a small fraction of animals used. They can raise or lower the operative floor within limits set politically, and they decide where enforcement effort goes.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, animal_welfare_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Lobby for tighter standards, publicize cruelty cases, negotiate with industry and agencies, and often sit on advisory bodies. They work inside the premise that use may continue, which grants them standing, access, and donor support; it also ties their institutional identity to the framework they criticize. Exit into pure abolitionism costs them access and donors, so they stay and push at the margin.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, welfare_reform_organizations, agenda_setter,
    organized, biographical, constrained, national).

% Buy animal products at prices that do not include the animals' costs. They receive cheap protein and the moral comfort of welfare labels, and they pay indirectly in prices and in the diffuse moral cost of the arrangement. Individually they can shift purchases, but food infrastructure, habit, and price constrain how far; collective exit is coordinated only weakly.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, animal_consumers, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(animal_status__welfare_reading, animal_consumers, payer).

% Hold that instrumental use is impermissible regardless of welfare and are kept outside the standard-setting conversation, which presumes use. They would argue that the welfare floor legitimates what it claims to constrain and that the exemptions reveal the framework's real function. They can protest, publicize, and litigate, but they cannot set the terms; trespass and farm-protection statutes further constrain their activity.
narrative_ontology:constraint_stakeholder(animal_status__welfare_reading, abolitionist_advocates, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_status__welfare_reading, animal_agribusiness).
narrative_ontology:fixing_cost_class(animal_status__welfare_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, enforceable standard for human-animal interaction: it coordinates what counts as acceptable harm across producers, consumers, regulators, and advocates, lets a market in animal products proceed with moral warrant, and gives moral concern a bureaucratic mechanism for incremental revision.
% TRANSFER_FUNCTION: Moves animal-derived goods (meat, dairy, eggs, labor, research data) from animals to human consumers and agribusiness; moves the moral cost of use from the industry onto animals and onto the regulatory framework that certifies the practice; moves compliance costs onto producers, bounded by practice-defined standards.
% ABSENT_VOICES: The animals themselves, who cannot testify, litigate, or vote, and abolitionist advocates, who would argue that the framework legitimates what it claims to constrain. Also under-represented: slaughterhouse workers, whose interests are treated as an input cost rather than a welfare concern.
% DISAPPEARANCE_RATIONALE: Remove the welfare framework overnight and the regulated food system loses its certification layer: producers face no statutory floor, consumers no labels, regulators no mandate, and reform organizations no platform. Industry market access depends on the framework's legitimacy, and the animals' situation would change for better or worse depending on the seat. Abolitionists argue the net would be better; the industry argues worse. Either way the arrangement reorganizes rather than dissolving as a fact of nature.
% FOUNDING_PROBLEM: Traditional and industrial animal use caused suffering that a growing moral public found intolerable, and there was no shared standard distinguishing acceptable from unacceptable harm, nor any enforcement mechanism for even the minimal standard.
% FOUNDING_PROBLEM_CORROBORATION: Industry and regulators attest that the problem is live and managed (hence the framework must continue). Animal welfare scientists, veterinary pathologists, and inspection records outside the benefiting set document persistent welfare harms within legally compliant practice. Abolitionist advocates attest that the problem is unsolved and that the framework itself perpetuates it. No party outside the animal-use economy attests that the problem is fully solved.
narrative_ontology:disappearance_verdict(animal_status__welfare_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_status__welfare_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_status__welfare_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_status__welfare_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_status__welfare_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_status__welfare_reading_tests).
:- end_tests(animal_status__welfare_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Epsilon = 0.45, moderate-high: the reading licenses instrumental use, so much of what an abolitionist counts as extraction is excluded by construction, but the reading's own criterion still captures substantial extraction - gratuitous harm, harms outside the floor, and the worker harms the arrangement generates. It is not lower because the sentience premise is a real constraint that binds some practices; it is not higher because permitted use is not counted as wrongful. Suppression = 0.60: exit is closed for animals by confinement and property status, costly for consumers by the shape of the food system, and constrained for advocates by standing doctrines and farm-protection statutes. Theater = 0.52: standards track accepted practice, inspection covers a small fraction of animals, and labeling does marketing work alongside information work. Accessibility collapse = 0.45: alternatives (plant-based diets, cultivated products, abolition) remain visible and partly practical. Resistance = 0.60: industry resists tightening, abolitionists resist the framework, consumers resist price and habit change. Measurements run on one shared six-point grid over the interval so every metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   The same structure reads differently from each seat. From agribusiness it is coordination: a food system with defensible standards and real compliance costs. From the regulator it is a mandate with inadequate tools and statutory blind spots. From the farmed animal it is a closed trap with no voice. From the reform organization it is a slow lever that occasionally works. From the abolitionist it is a legitimation machine that converts dissent into procedural input. The engine computes these divergences from the authored power and exit data; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: animal_agribusiness collects the value animals produce and is mobile, so its effective extraction is damped; animal_consumers also benefit, receiving cheap goods and moral comfort from labels, though they pay prices and carry diffuse moral cost. Targets sit near the target end: farmed_animals and animals_in_cruelty_cases are powerless, trapped, and voiceless, so their effective extraction is amplified toward the full-target end; slaughterhouse_workers are targets without being the objects of the framework's stated concern. The regulator is mixed: institutional power but constrained exit, since mandate and budget depend on the arrangement continuing. Reform organizations are mixed too: they gain standing from the framework while being constrained by it. Abolitionist advocates are excluded rather than coordinated; the framework's presupposition that use is permissible is what keeps them outside.
 *
 * MANDATROPHY ANALYSIS:
 *   The open question is whether the welfare framework is a live coordination mechanism or an inertial one whose mandate has outlived its function. For coordination: enforceable standards, prosecutions, and some practices genuinely reduced. For mandatrophy: the operative floor is defined by accepted practice, exemptions cover the majority of animals used, and the framework's legitimacy depends on not resolving the question it claims to address. The R5 genealogy is authored as contested rather than live or dead, because the narrow founding problem (no standard at all) is solved while the broad one (suffering under use) is not, and the parties dispute which problem the arrangement was for. If a later analysis finds the founding problem dead while the world would rearrange on disappearance, the mismatch surfaces as a capture flag rather than being absorbed into prose.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Where is the disagreement among the animal_status readings actually located: in the fact of animal sentience, in the moral standing that follows from it, or in the bridge from standing to permissible treatment?',
    'Lay the three readings'' premises side by side on the same kernel: welfare and abolition agree on sentience and standing and split on use-permissibility; welfare and property split on standing. Locate each reading''s load-bearing premise and test which one does the work.',
    'If the split is at the bridge (standing to treatment), welfare is a stable intermediate position; if treatment permissibility follows from standing, welfare is an unstable reading that collapses toward abolition or property.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This constraint is the welfare_reading of the animal_status kernel; siblings are abolitionist_reading and property_reading. The omega records the committer structure: one kernel, three readings, disagreement located at different premises.').

omega_variable(
    exemption_structure_scope,
    'Do the statutory exemptions and practice-defined standards express the welfare reading''s own criterion, or do they defeat it?',
    'Count the animals and practices outside any enforceable standard (farm animals under the Animal Welfare Act, poultry under slaughter statutes, ''accepted husbandry practices'') and compare that coverage against the reading''s stated limit that sentient interests constrain use.',
    'If the exemptions defeat the criterion, the arrangement''s extractiveness is closer to the abolitionist reading''s assessment and the welfare reading''s epsilon is too low; if they are defensible line-drawing, epsilon holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exemption_structure_scope, empirical, 'Whether the protective floor realizes or merely cites the reading''s limit on use.').

omega_variable(
    sentience_boundary,
    'Which animals count as sentient for the reading''s purposes: mammals and birds only, or also fish, cephalopods, decapods, and insects?',
    'Welfare science on nociception and affective states, plus legislative recognition (for example the inclusion of cephalopods and decapods in some sentience statutes).',
    'Widening the sentient set widens the victim set and raises extractiveness, since aquaculture and invertebrate use are largely unregulated; narrowing it lowers both.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sentience_boundary, empirical, 'The boundary of the class whose interests the reading says constrain use.').

omega_variable(
    coordination_legitimation_separability,
    'Is the welfare floor''s coordination function (a shared, enforceable standard) separable from its legitimation function (making animal use publicly acceptable)?',
    'Compare jurisdictions with stronger and weaker floors against levels and intensity of use, and look for cases where welfare regulation rose while use also rose; separation would show up as independent variation.',
    'If legitimation dominates, the coordination story is cover and the arrangement computes closer to a snare; if coordination dominates, the extraction is the price of a real standard.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_legitimation_separability, conceptual, 'Whether the welfare framework''s coordination and extraction components are structurally separable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_status__welfare_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t0, animal_status__welfare_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(anim_tr_t12, animal_status__welfare_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(anim_tr_t24, animal_status__welfare_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(anim_tr_t36, animal_status__welfare_reading, theater_ratio, 36, 0.38).
narrative_ontology:measurement(anim_tr_t48, animal_status__welfare_reading, theater_ratio, 48, 0.45).
narrative_ontology:measurement(anim_tr_t60, animal_status__welfare_reading, theater_ratio, 60, 0.52).

% Extraction over time
narrative_ontology:measurement(anim_be_t0, animal_status__welfare_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(anim_be_t12, animal_status__welfare_reading, base_extractiveness, 12, 0.32).
narrative_ontology:measurement(anim_be_t24, animal_status__welfare_reading, base_extractiveness, 24, 0.35).
narrative_ontology:measurement(anim_be_t36, animal_status__welfare_reading, base_extractiveness, 36, 0.39).
narrative_ontology:measurement(anim_be_t48, animal_status__welfare_reading, base_extractiveness, 48, 0.42).
narrative_ontology:measurement(anim_be_t60, animal_status__welfare_reading, base_extractiveness, 60, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t0, animal_status__welfare_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(anim_su_t12, animal_status__welfare_reading, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(anim_su_t24, animal_status__welfare_reading, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(anim_su_t36, animal_status__welfare_reading, suppression_requirement, 36, 0.52).
narrative_ontology:measurement(anim_su_t48, animal_status__welfare_reading, suppression_requirement, 48, 0.56).
narrative_ontology:measurement(anim_su_t60, animal_status__welfare_reading, suppression_requirement, 60, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_status__welfare_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(animal_status__welfare_reading, animal_status__abolitionist_reading).
narrative_ontology:affects_constraint(animal_status__welfare_reading, animal_status__property_reading).

% DUAL FORMULATION NOTE:
% Constraint family: animal_status. This story is the welfare reading; siblings are animal_status__abolitionist_reading and animal_status__property_reading. They share the referent (the standing animal-use arrangement) and differ in assessment: the welfare reading counts permitted use as non-wrongful and unprotected or gratuitous harm as wrongful; the abolitionist reading counts all instrumental use as wrongful; the property reading counts only harms the ownership regime chooses to regulate. Epsilon differs across the three because the victim set differs, not because the arrangement differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
