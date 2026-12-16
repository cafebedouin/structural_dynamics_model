% ============================================================================
% CONSTRAINT STORY: second_amendment_text__individual_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_text__individual_right_reading, []).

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
 *   constraint_id: second_amendment_text__individual_right_reading
 *   human_readable: Second Amendment Individual-Right Reading (operative clause secures a personal right)
 *   domain: constitutional_law/political_theory/firearms_policy
 *
 * SUMMARY:
 *   The Second Amendment's text supports several incompatible readings, and
 *   this constraint is one of them: the reading on which the operative clause
 *   guarantees a personal right to keep and bear arms that does not depend on
 *   militia service, with personal self-defense as the core of the protected
 *   activity. The reading became the Supreme Court's doctrine in District of
 *   Columbia v. Heller (2008), was applied to the states in McDonald (2010),
 *   and was extended to public carry in Bruen (2022). It allocates authority:
 *   legislatures regulate within a boundary, courts define the boundary, and
 *   millions of individuals hold a protected capability. It also allocates
 *   costs: exposure to armed violence concentrates on particular populations
 *   and neighborhoods, and the criminal machinery that defines who is
 *   disarmed falls hardest on people with the least ability to contest it.
 *   This file is one reading of the second_amendment_text kernel; the sibling
 *   readings are separate constraints with their own Îµ and beneficiary
 *   structure, not alternative angles on this one.
 *
 * KEY AGENTS:
 *   - - individual_gun_owners: Primary beneficiary (moderate/constrained) â holds the protected capability; the gains accrue here
 *   - - firearms_violence_victims: Target (powerless/trapped) â bears externalized costs without standing
 *   - - prohibited_persons: Target (powerless/trapped) â disarmed by category and prosecuted
 *   - - state_and_local_regulators: Displaced authority (institutional/constrained) â administers within the boundary and litigates the boundary
 *   - - firearms_manufacturers_and_dealers: Derivative beneficiary (organized/mobile) â serves protected demand
 *   - - gun_rights_advocacy_organizations: Derivative beneficiary (organized/mobile) â converts legal outcomes into organizational resources
 *   - - supreme_court_doctrinal_authority: Agenda setter (institutional/constrained) â defines the boundary
 *   - - general_public: Mixed seat (organized/constrained) â disputed benefit, diffuse and unevenly distributed cost
 *   - - non_gun_owning_residents_of_high_violence_districts: Excluded (powerless/trapped) â affected by every ruling, party to none
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_text__individual_right_reading, 0.58).
domain_priors:suppression_score(second_amendment_text__individual_right_reading, 0.47).
domain_priors:theater_ratio(second_amendment_text__individual_right_reading, 0.31).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_text__individual_right_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(second_amendment_text__individual_right_reading, suppression_requirement, 0.47).
narrative_ontology:constraint_metric(second_amendment_text__individual_right_reading, theater_ratio, 0.31).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_text__individual_right_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(second_amendment_text__individual_right_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_text__individual_right_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_text__individual_right_reading, "Second Amendment Individual-Right Reading (operative clause secures a personal right)").
narrative_ontology:topic_domain(second_amendment_text__individual_right_reading, "constitutional_law/political_theory/firearms_policy").

domain_priors:requires_active_enforcement(second_amendment_text__individual_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_text__individual_right_reading, 'b608c29f-33e4-48ea-a8e7-84cf570c0d4f').
narrative_ontology:cs_kernel_codification('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', fixed_text).
narrative_ontology:cs_authority_grounding('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', lineage).
narrative_ontology:cs_interpretation_layer_present('b608c29f-33e4-48ea-a8e7-84cf570c0d4f').
narrative_ontology:cs_reading_relation('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', second_amendment_text__collective_security_reading, forecloses).
narrative_ontology:cs_reading_relation('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', second_amendment_text__originalist_civic_virtue_reading, influences).
narrative_ontology:cs_axiom('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', foundational, self_defense_is_prepolitical_individual_right).
narrative_ontology:cs_axiom_status(self_defense_is_prepolitical_individual_right, holdable).
narrative_ontology:cs_axiom_grounding('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', self_defense_is_prepolitical_individual_right, deontological).
narrative_ontology:cs_axiom('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', foundational, militia_preface_announces_purpose_without_limiting_operative_guarantee).
narrative_ontology:cs_axiom_status(militia_preface_announces_purpose_without_limiting_operative_guarantee, holdable).
narrative_ontology:cs_axiom_grounding('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', militia_preface_announces_purpose_without_limiting_operative_guarantee, conventional).
narrative_ontology:cs_reference_frame('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', prepolitical_self_defense_right).
narrative_ontology:cs_drift_state('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', contemporary_post_bruen, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b608c29f-33e4-48ea-a8e7-84cf570c0d4f', '').
narrative_ontology:cs_kernel_id(second_amendment_text__individual_right_reading, second_amendment_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_text__individual_right_reading, individual_gun_owners).
narrative_ontology:constraint_beneficiary(second_amendment_text__individual_right_reading, firearms_manufacturers_and_dealers).
narrative_ontology:constraint_beneficiary(second_amendment_text__individual_right_reading, gun_rights_advocacy_organizations).
narrative_ontology:constraint_victim(second_amendment_text__individual_right_reading, firearms_violence_victims).
narrative_ontology:constraint_victim(second_amendment_text__individual_right_reading, prohibited_persons).
narrative_ontology:constraint_victim(second_amendment_text__individual_right_reading, state_and_local_regulators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(second_amendment_text__individual_right_reading, general_public).
narrative_ontology:constraint_victim(second_amendment_text__individual_right_reading, general_public).
narrative_ontology:constraint_vindicates(second_amendment_text__individual_right_reading, individual_self_defense_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the constitutional text and sets the operative rules that lower courts, legislatures, and permitting authorities must follow. It decides which claims about the right are heard and in what framework, and its doctrine moves slowly because it must reconcile the text, founding-era evidence, and its own prior holdings. It is bound by the document it interprets and by the need for its rulings to be accepted as law, which limits how far it can move at once.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, supreme_court_doctrinal_authority, agenda_setter,
    institutional, generational, constrained, national).

% Hold a protected capability to acquire, keep, and carry arms. What flows to them is a legal shield against confiscation and against many licensing conditions, though exercising the capability still varies sharply by state and locality, so their situation depends on where they live and what they can spend on compliance and litigation. They do not seek exit from the arrangement; the boundary of the capability is contested and re-litigated around them.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, individual_gun_owners, beneficiary,
    moderate, biographical, constrained, national).

% Serve demand that the right protects and shapes. Regulatory uncertainty is both a cost and a barrier to entry that favors incumbents, and litigation over the right's scope keeps the compliance environment moving. They can relocate production and move capital across jurisdictions, which leaves them far less exposed than individuals to any single locality's rules.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, firearms_manufacturers_and_dealers, beneficiary,
    organized, biographical, mobile, national).

% Litigate and lobby to define the right's scope; membership, donations, and professional standing follow from how successfully they do so. They are not neutral interpreters: their organizational resources track the expansion or defense of the right, and they convert legal outcomes into institutional capacity.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, gun_rights_advocacy_organizations, beneficiary,
    organized, biographical, mobile, national).

% Lives with both sides of the arrangement. Some members receive a deterrent or defensive benefit that is disputed and hard to measure; all members bear a share of the mortality and morbidity costs of widespread gun availability, and that share is distributed very unevenly. They cannot opt out of the arrangement, only move between jurisdictions that differ in how much they regulate.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, general_public, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_text__individual_right_reading, general_public, payer).

% Bear the physical and economic consequences of armed violence: injury, bereavement, medical debt, and neighborhood disruption. They hold no seat at the litigation table, their interests enter the framework only as a regulatory consideration, and nothing in the arrangement gives their safety the status of a right that could constrain it.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, firearms_violence_victims, payer,
    powerless, biographical, trapped, local).

% Are disarmed by category (people with felony convictions, people under domestic violence protective orders) and are the main defendants in federal and state firearms prosecutions. The same framework that protects the capability for others draws the boundary that excludes them, and the criminal system enforces that boundary through imprisonment. Their ability to contest the category is limited by the resources available to them.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, prohibited_persons, payer,
    powerless, biographical, trapped, national).

% Administer licensing, permitting, background checks, and prohibitions, and defend those regimes in court. They lose discretion whenever the constitutional framework narrows what they may require, yet they remain responsible for the consequences of armed violence in their jurisdictions and for implementing whatever prohibitions remain. Their authority is real but subordinate: they regulate within the boundary and pay to litigate the boundary itself.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, state_and_local_regulators, payer,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(second_amendment_text__individual_right_reading, state_and_local_regulators, agenda_setter).

% Live with the daily consequences of gun violence but have no standing in the doctrinal conversation about what the text means. Their strongest interest is safety, and the operative question in the framework is whether a regulation burdens a protected capability, which gives their interest no independent voice. They are affected by every ruling and party to none.
narrative_ontology:constraint_stakeholder(second_amendment_text__individual_right_reading, non_gun_owning_residents_of_high_violence_districts, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_text__individual_right_reading, individual_gun_owners).
narrative_ontology:fixing_cost_class(second_amendment_text__individual_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates ultimate authority over the means of coercive force between the state and individuals, and provides a baseline entitlement of self-defense for situations in which the state cannot protect anyone. It also settles, for the whole polity, which level of government decides how much regulation applies.
% TRANSFER_FUNCTION: Moves regulatory discretion from legislatures and local permitting authorities to courts, and moves a protected capability to individuals who can lawfully bear arms. Costs move the other way: exposure to armed violence concentrates on victims and on neighborhoods with the least political voice, and criminal liability concentrates on prohibited persons and the communities subject to enforcement.
% ABSENT_VOICES: Residents of high-violence districts and the disarmed by category have the weakest structural voice. Gun-control advocacy organizations are present in the litigation, but their preferred regulatory frame is subordinated by the reading's operative question. Comparative evidence from other constitutional orders is heard mostly in scholarship.
% DISAPPEARANCE_RATIONALE: If the individual-right reading vanished overnight, a large body of constitutional litigation, dozens of state permitting regimes, the compliance posture of manufacturers and dealers, the prosecutorial machinery around prohibited persons, and the organizational economy of both advocacy camps would all shift. The underlying disagreement about arms would not vanish, but the specific allocation of authority among courts, legislatures, and individuals would reorganize.
% FOUNDING_PROBLEM: How a republic secures its defense without a standing army that could disarm the citizenry, and how individuals protect themselves where no police force exists. The individual-right reading adds a further problem articulated in the twentieth century: if the right belongs to the militia as an organized body, it is not a right any individual can assert against the government that commands the militia.
% FOUNDING_PROBLEM_CORROBORATION: No single source attests the status. The Court attests the individual reading as the text's original meaning. Academic historians of the founding era divide: some, following the civic-virtue reading, find the militia to be the operative subject, while others find individual self-defense in the state-constitution antecedents (Pennsylvania 1776, Vermont 1777) and in nineteenth-century treatises and case law (Bliss v. Commonwealth, Nunn v. Georgia). Firearms advocacy organizations fund amicus briefs on one side and public-health researchers supply evidence on the other, so both camps are interested; the least interested evidence, the ratifying-era newspaper corpus, is genuinely mixed.
narrative_ontology:disappearance_verdict(second_amendment_text__individual_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_text__individual_right_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_text__individual_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_text__individual_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_text__individual_right_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_text__individual_right_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_text__individual_right_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_text__individual_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the arrangement does two things at once and neither description alone is honest: it coordinates a real allocation problem (who holds the means of force, who decides, how a person defends themselves where no one else will) and it distributes the costs of that allocation asymmetrically. Extractiveness is authored at 0.58: the constraint is a shield for some seats and a disability or an externalized cost for others, and the average conceals that spread; the engine's per-seat computation is where the spread shows. Suppression is 0.47: the reading suppresses the regulatory alternative by displacing legislative choice, is enforced through the criminal system against prohibited persons, and is itself resisted. Theater is 0.31: the self-defense formulation does real work, but a substantial share of doctrinal and advocacy activity is ritual recitation of founding-era history whose evidentiary yield is contested. Resistance 0.62 reflects organized opposition from states, municipalities, and public-health coalitions. Accessibility collapse 0.55: alternatives do not fully collapse, since other jurisdictions and other readings remain available and the doctrine is still moving. The measurement series runs on one shared grid (0, 6, 12, 18, 24, 27, 30) so every tracked metric is authored at every examined time point; the arc maps roughly from 1939 (United States v. Miller) through 2022 (Bruen). Suppression rises through the twentieth century as the regulatory state builds licensing and prohibition machinery, peaks in the pre-Heller period, and falls somewhat afterward as judicial review forecloses permit regimes; extractiveness keeps rising because the prohibition machinery expands even as the licensing regimes contract.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute very differently from the same structural facts. From the Supreme Court's seat the arrangement is an interpretation problem constrained by text, history, and its own precedent. From an individual owner's seat it is a protected capability with residual local friction. From a violence victim's seat the same arrangement is an externalized cost with no standing. From a prohibited person's seat it is the boundary that defines exclusion, enforced by imprisonment. From a state regulator's seat it is a loss of discretion combined with continued responsibility for consequences. The engine computes per-seat types from power and exit; this story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   individual_gun_owners are declared beneficiaries: the capability is vested in them and they are the seat the gains demonstrably accrue to, which is why gain_flow names them. firearms_manufacturers_and_dealers and gun_rights_advocacy_organizations are beneficiaries in a derivative sense: they collect market demand and organizational resources that the right protects or generates. firearms_violence_victims and prohibited_persons are declared victims: one bears the physical and economic costs of armed violence, the other bears the legal disability and the carceral enforcement that draws the right's boundary. state_and_local_regulators are declared victims in the structural sense only: what is extracted from them is discretion, not a protected interest, and they remain agenda setters inside whatever boundary survives. The general public sits near symmetric (disputed benefit, diffuse cost) and is declared on neither side.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the founding problem (popular defense against a standing army, and self-defense where no police exist) still justifies the present arrangement. The militia function is plausibly dead: there is a professional military and no serious prospect of an armed citizenry checking it. The self-defense function is plausibly live but does not require constitutional entrenchment to exist, since it survived for decades under a weaker reading. That combination makes the constraint easy to mislabel in both directions: reading it as pure coordination would miss the asymmetric distribution of costs and the commercial and organizational capture; reading it as pure extraction would miss that a genuine individual interest is protected and that alternative arrangements impose their own costs and their own distribution. The tangled_rope claim holds both. If the mandate analysis resolves toward dead-plus-world-rearranges, the engine's piton/theater path should be checked against the authored theater ratio rather than assumed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which reading of the second_amendment_text kernel does this constraint instantiate, and where is the disagreement with its siblings located?',
    'Hold the kernel fixed and compare this file''s structural data against the sibling constraints (second_amendment_text__collective_security_reading and second_amendment_text__originalist_civic_virtue_reading): the disagreement sits in the subject of the guarantee (individual versus organized collective) and in whether the prefatory militia clause limits the operative guarantee or only announces a purpose.',
    'Under the collective-security reading the beneficiary set moves from individual owners to state-organized defense institutions and the victim set changes shape; under the civic-virtue reading the protected object is citizen-soldier capacity rather than personal self-defense. Îµ, directionality, and the computed type would differ for each.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'One reading of the Second Amendment kernel; sibling readings would change the subject of the right and the role of the prefatory clause.').

omega_variable(
    defensive_use_efficacy,
    'Does lawful civilian possession produce a net safety benefit, a net cost, or neither at the population level?',
    'Quasi-experimental policy variation across jurisdictions plus better measurement of defensive gun use; the current literature is contested on both the frequency and the direction of the effect.',
    'If net benefit, the coordination function is live and the extraction borne by victims is partly offset; if net cost, the coordination story is largely cover for the distribution of arms and the extractive reading is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(defensive_use_efficacy, empirical, 'Whether civilian possession nets safety or harm.').

omega_variable(
    prohibited_persons_boundary,
    'Is the disarmed category (felons, persons under protective orders) a narrowly targeted disability or a broad status class that this framework produces and the criminal system then enforces?',
    'Compare the category''s actual membership and prosecution patterns against its stated rationale, and test whether equally dangerous persons without a conviction are treated alike.',
    'A broad status class would raise the extraction borne by this seat and strengthen the case that costs are distributed by status rather than conduct; a narrow class would support the reading''s internal claim that the right is bounded by dangerousness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(prohibited_persons_boundary, empirical, 'Whether the disarmament categories track dangerousness or status.').

omega_variable(
    militia_function_obsolescence,
    'Is the popular-defense function that motivated the clause still live under a professional standing military, or has the arrangement outlived its founding problem?',
    'Assess whether an armed citizenry still performs any defensive function against the state or external threat, and whether the self-defense function is separable from it.',
    'If the militia function is dead and self-defense is separable, the coordination story narrows to personal defense and the extraction analysis dominates; if the two are inseparable, part of the measured extraction is the price of a still-live coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(militia_function_obsolescence, conceptual, 'Whether the collective-defense function survives the standing-army era.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_text__individual_right_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t0, second_amendment_text__individual_right_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(seco_tr_t6, second_amendment_text__individual_right_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(seco_tr_t12, second_amendment_text__individual_right_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(seco_tr_t18, second_amendment_text__individual_right_reading, theater_ratio, 18, 0.27).
narrative_ontology:measurement(seco_tr_t24, second_amendment_text__individual_right_reading, theater_ratio, 24, 0.29).
narrative_ontology:measurement(seco_tr_t27, second_amendment_text__individual_right_reading, theater_ratio, 27, 0.32).
narrative_ontology:measurement(seco_tr_t30, second_amendment_text__individual_right_reading, theater_ratio, 30, 0.31).

% Extraction over time
narrative_ontology:measurement(seco_be_t0, second_amendment_text__individual_right_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(seco_be_t6, second_amendment_text__individual_right_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(seco_be_t12, second_amendment_text__individual_right_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(seco_be_t18, second_amendment_text__individual_right_reading, base_extractiveness, 18, 0.49).
narrative_ontology:measurement(seco_be_t24, second_amendment_text__individual_right_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(seco_be_t27, second_amendment_text__individual_right_reading, base_extractiveness, 27, 0.56).
narrative_ontology:measurement(seco_be_t30, second_amendment_text__individual_right_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t0, second_amendment_text__individual_right_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(seco_su_t6, second_amendment_text__individual_right_reading, suppression_requirement, 6, 0.4).
narrative_ontology:measurement(seco_su_t12, second_amendment_text__individual_right_reading, suppression_requirement, 12, 0.46).
narrative_ontology:measurement(seco_su_t18, second_amendment_text__individual_right_reading, suppression_requirement, 18, 0.52).
narrative_ontology:measurement(seco_su_t24, second_amendment_text__individual_right_reading, suppression_requirement, 24, 0.54).
narrative_ontology:measurement(seco_su_t27, second_amendment_text__individual_right_reading, suppression_requirement, 27, 0.5).
narrative_ontology:measurement(seco_su_t30, second_amendment_text__individual_right_reading, suppression_requirement, 30, 0.47).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_text__individual_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_text__individual_right_reading, second_amendment_text__collective_security_reading).
narrative_ontology:affects_constraint(second_amendment_text__individual_right_reading, second_amendment_text__originalist_civic_virtue_reading).

% DUAL FORMULATION NOTE:
% The second_amendment_text kernel decomposes into three readings, each a separate constraint with its own Îµ and beneficiary structure, linked as a family. This file is the individual-right reading; the collective-security and civic-virtue readings are siblings, not alternative measurements of the same claim.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
