% ============================================================================
% CONSTRAINT STORY: second_amendment_boundary__militia_conditioned_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_boundary__militia_conditioned_reading, []).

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
 *   constraint_id: second_amendment_boundary__militia_conditioned_reading
 *   human_readable: Militia-Conditioned Second Amendment Boundary
 *   domain: constitutional_law/firearms_policy
 *
 * SUMMARY:
 *   The Second Amendment is a contested kernel: one text, several
 *   incompatible readings, each instantiating a different constraint on what
 *   the state may do about civilian arms. This story is the
 *   militia_conditioned_reading. On it the prefatory clause ('A well
 *   regulated Militia, being necessary to the security of a free State')
 *   defines the operative clause's scope, so 'keep and bear Arms' protects
 *   the people's arms-bearing in collective defense rather than a private
 *   right of armed self-defense. Structural consequences follow: state
 *   regulatory authority is presumed legitimate, private possession falls
 *   under ordinary means-end scrutiny, and the firearms market is exposed to
 *   democratic restriction like any other regulated commerce. The constraint
 *   modeled here is that boundary - constitutional authority over civilian
 *   arms located in the regulatory state and bounded by a collective-defense
 *   right. Its extraction runs toward private arms-bearers (collectors,
 *   dealers, people who want a weapon for self-defense); its beneficiaries
 *   are the regulatory apparatus and those who gain from reduced gun
 *   availability. Assessed by this reading's own lights, the standing
 *   arrangement under contest is the boundary as currently drawn; the
 *   individual_right_reading would instantiate a different constraint with
 *   far lower extraction on arms-bearers and higher exposure for the public,
 *   and the epsilon values differ because the constraint differs, not because
 *   the measurement changed.
 *
 * KEY AGENTS:
 *   - state_firearms_regulators: agenda setter (institutional / arbitrage) - administers the regime and receives its authority
 *   - federal_appellate_courts: boundary setter and observer (institutional / analytical) - interprets without bearing costs
 *   - firearm_collectors: primary target (moderate / constrained) - bears bans, registration and fees
 *   - self_defense_claimants: primary target (powerless / trapped) - bears the burden with no route out
 *   - firearms_dealers_and_manufacturers: market target (organized / constrained)
 *   - gun_control_advocacy_organizations: beneficiary (organized / mobile) - gains legitimacy and resources
 *   - urban_residents_exposed_to_gun_violence: diffuse beneficiary (powerless / constrained)
 *   - domestic_violence_survivors: excluded voice (powerless / trapped) - spoken for, not seated
 *   - constitutional_historians: analytical observer
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_boundary__militia_conditioned_reading, 0.58).
domain_priors:suppression_score(second_amendment_boundary__militia_conditioned_reading, 0.55).
domain_priors:theater_ratio(second_amendment_boundary__militia_conditioned_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_boundary__militia_conditioned_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(second_amendment_boundary__militia_conditioned_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_boundary__militia_conditioned_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(second_amendment_boundary__militia_conditioned_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_boundary__militia_conditioned_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_boundary__militia_conditioned_reading, "Militia-Conditioned Second Amendment Boundary").
narrative_ontology:topic_domain(second_amendment_boundary__militia_conditioned_reading, "constitutional_law/firearms_policy").

domain_priors:requires_active_enforcement(second_amendment_boundary__militia_conditioned_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_boundary__militia_conditioned_reading, '66e00b1f-2b17-41a5-88fc-2fe5c20d20d5').
narrative_ontology:cs_kernel_codification('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', fixed_text).
narrative_ontology:cs_authority_grounding('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', lineage).
narrative_ontology:cs_interpretation_layer_present('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5').
narrative_ontology:cs_reading_relation('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', second_amendment_boundary__individual_right_reading, forecloses).
narrative_ontology:cs_reading_relation('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', second_amendment_boundary__insurrectionist_reading, influences).
narrative_ontology:cs_axiom('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', foundational, prefatory_clause_defines_operative_scope).
narrative_ontology:cs_axiom_status(prefatory_clause_defines_operative_scope, holdable).
narrative_ontology:cs_axiom_grounding('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', prefatory_clause_defines_operative_scope, conventional).
narrative_ontology:cs_axiom('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', foundational, arms_bearing_is_civic_duty_not_private_license).
narrative_ontology:cs_axiom_status(arms_bearing_is_civic_duty_not_private_license, holdable).
narrative_ontology:cs_axiom_grounding('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', arms_bearing_is_civic_duty_not_private_license, deontological).
narrative_ontology:cs_reference_frame('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', militia_primacy_framework).
narrative_ontology:cs_drift_state('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', post_heller_bruen_individual_right_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('66e00b1f-2b17-41a5-88fc-2fe5c20d20d5', '').
narrative_ontology:cs_kernel_id(second_amendment_boundary__militia_conditioned_reading, second_amendment_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_boundary__militia_conditioned_reading, state_firearms_regulators).
narrative_ontology:constraint_beneficiary(second_amendment_boundary__militia_conditioned_reading, gun_control_advocacy_organizations).
narrative_ontology:constraint_beneficiary(second_amendment_boundary__militia_conditioned_reading, urban_residents_exposed_to_gun_violence).
narrative_ontology:constraint_victim(second_amendment_boundary__militia_conditioned_reading, firearm_collectors).
narrative_ontology:constraint_victim(second_amendment_boundary__militia_conditioned_reading, self_defense_claimants).
narrative_ontology:constraint_victim(second_amendment_boundary__militia_conditioned_reading, firearms_dealers_and_manufacturers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the licensing, permitting, registration and prohibition machinery for civilian arms in a jurisdiction that presumes its own authority legitimate. Under a militia-conditioned boundary it need only show that a restriction serves public safety or collective defense. It collects the fees, exercises the discretion, and sets the terms on which every other seat in this story possesses or trades; it can tune its regime to local politics and can point at neighboring states when defending the results.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, state_firearms_regulators, agenda_setter,
    institutional, generational, arbitrage, regional).

% Interprets the boundary and thereby sets it. Under this reading it would uphold comprehensive regulation and ask only whether a measure is reasonably related to public safety; under the individual-right doctrine now in force it asks whether a restriction is grounded in historical tradition. It hears the other seats as parties and amici, and its members bear none of the consequences of possession either way.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, federal_appellate_courts, agenda_setter,
    institutional, generational, analytical, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_boundary__militia_conditioned_reading, federal_appellate_courts, observer).

% Owns and curates firearms, many of no military or militia relevance: historical pieces, target arms, inherited guns. Bears registration lists, class bans, storage mandates and the fees attached to each. Can move to a permissive state or litigate, both at real cost, and cannot leave the regulatory field while remaining a collector.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, firearm_collectors, payer,
    moderate, biographical, constrained, national).

% Seeks a weapon for personal protection, often in a high-crime neighborhood, often a woman with a documented abuser. Under a militia-conditioned boundary her need for self-defense is not the right's object: she must show good cause or good moral character to a licensing officer, pay the fees, and wait. She cannot relocate to safety and cannot afford the litigation that others can, so the restriction lands on her with no route out.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, self_defense_claimants, payer,
    powerless, biographical, trapped, local).

% Makes and sells the goods the boundary governs. Exposed to class bans, dealer licensing, liability regimes and import restrictions; relocates plants, shifts product lines and litigates continuously. Its market exists only inside what the boundary permits, so every doctrinal shift is a business shock it must absorb.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, firearms_dealers_and_manufacturers, payer,
    organized, generational, constrained, national).

% Advocates and litigates for the regulatory authority this reading would establish, and gains legitimacy, donations and staff from every expansion of that authority. It does not administer the regime and bears none of its costs, but it is the organized constituency that defends it in courts, legislatures and campaigns, and it can operate in any forum the boundary opens.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, gun_control_advocacy_organizations, beneficiary,
    organized, generational, mobile, national).

% Lives where firearms injury is common and police response is slow. Would gain from the restrictions this reading permits, if those restrictions reduce availability. Has no seat in the litigation and no counsel, and cannot move away. The benefit arrives diffusely and conditionally, and this population supplies both the victims of crime and many of the people punished for possession.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, urban_residents_exposed_to_gun_violence, beneficiary,
    powerless, biographical, constrained, local).

% Has much at stake in a licensing regime that is supposed to protect her but often leaves her abuser armed through lax enforcement or lawful purchase while delaying or denying her own protection permit. She is spoken for by advocacy organizations but seated nowhere in the constitutional litigation, where the parties are organizations, attorneys general and professional counsel. Her interest cuts against both simple positions.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, domestic_violence_survivors, excluded,
    powerless, biographical, trapped, local).

% Reconstructs founding-era militia practice, ratification debates and antebellum regulation. Attests or contests the historical premises of every reading while bearing no cost from where the boundary lands. All sides cite them and none is bound by them.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__militia_conditioned_reading, constitutional_historians, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_boundary__militia_conditioned_reading, state_firearms_regulators).
narrative_ontology:fixing_cost_class(second_amendment_boundary__militia_conditioned_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Bounds a contested liberty with a rule instead of an armed contest: it fixes one public answer to how far the state may go in deciding who may hold arms, so legislatures, courts, dealers and possessors can act without each dispute becoming a test of force. On this reading the coordination is also substantive - it aligns private arms-bearing with the collective-defence purpose that justifies a citizenry being armed at all.
% TRANSFER_FUNCTION: Moves regulatory authority over civilian arms to the states and the courts that review them, and moves the cost of that authority onto private arms-bearers - collectors, dealers, manufacturers and people seeking a weapon for self-defence - as fees, prohibitions, delays, registration and criminal exposure. Some resulting safety is transferred to residents exposed to gun violence, diffusely and conditionally.
% ABSENT_VOICES: Domestic-violence survivors bear the double edge of the regime and are spoken for but not seated anywhere in the litigation. Poor residents of high-crime neighborhoods, who rely on self-defence because police response is slow, appear only as statistics. People with felony convictions are permanently disarmed with no voice in the constitutional conversation. The argument is conducted by organizations, attorneys general and professional counsel.
% DISAPPEARANCE_RATIONALE: If the boundary disappeared overnight the licensing and permitting apparatus built on it would lose its constitutional footing at once: the regimes in California, New York, Massachusetts, New Jersey, Maryland and Hawaii would face immediate challenge, the federal background-check system would become a policy without a constitutional frame, the firearms industry would reorganize its markets and product lines, and the litigation economy around the amendment would collapse into a new equilibrium. Whatever one thinks of the rights involved, the arrangements of many people and institutions depend on where this line is drawn.
% FOUNDING_PROBLEM: A new republic needed a secure commons without a standing army. The militia was to be the armed citizenry, and the amendment was meant to prevent the new federal government from disarming it - the anti-federalist fear that Congress could destroy the state militias by disarming the people. The problem was how to keep the militia well armed without creating an armed private sovereignty the government could not regulate.
% FOUNDING_PROBLEM_CORROBORATION: Military and constitutional historians attest that the militia has been absorbed into the National Guard and a professionalized federal military; state regulators attest that collective security remains a live governmental interest; gun-rights litigants attest the reverse. No source outside the benefiting parties attests that the founding problem is settled. The reading's adherents and its opponents agree that the institution the amendment named no longer exists in its founding form, and disagree about what follows.
narrative_ontology:disappearance_verdict(second_amendment_boundary__militia_conditioned_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_boundary__militia_conditioned_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_boundary__militia_conditioned_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_boundary__militia_conditioned_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_boundary__militia_conditioned_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_boundary__militia_conditioned_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_boundary__militia_conditioned_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_boundary__militia_conditioned_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope: the boundary performs genuine coordination (it settles a security question by rule) and it extracts asymmetrically (arms-bearers pay while the safety benefit is diffuse). Extractiveness 0.58: comprehensive regulation imposes real costs - licensing, fees, class bans, criminal exposure - on a minority that bears them while the benefit spreads across everyone. Suppression 0.55: it is a legal regime with criminal enforcement, but political, litigative and geographic alternatives remain, so alternatives are constrained rather than collapsed. Theater 0.30: the enforcement core (background checks, prohibited persons) is functional, but a growing share of regulatory activity is symbolic maintenance while the constitutional footing erodes. Accessibility collapse 0.60 and resistance 0.70 follow from a mobilized opposing constituency and an unresolved doctrine. The claim and the metrics are authored independently: tangled_rope is the structural claim, the numbers are what I believe is descriptively true, and if the engine computes snare at the payer seats - where exit is trapped and the burden is concentrated - that divergence is the measurement the corpus exists to take. The measurement series run on one shared grid (1939 Miller, 1968 GCA, 1986 FOPA, 1994 AWB/Brady, 2008 Heller, 2010 McDonald, 2022 Bruen, present): the suppression series tracks the enforcement-capacity cycle explicitly - expansion from Miller through the 1994 statutes, contraction after Heller and Bruen - which is why it is authored rather than left to the scalar. Receipt surface: the gains of the regulatory authority land on the state regulators (fees, discretion, agenda control) while the safety benefit stays diffuse; the fixing cost is prohibitive because the only durable fix is constitutional amendment and the doctrinal route has oscillated twice in fourteen years without settlement.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat this is a coordination problem - who should have guns, and how to keep them from the wrong hands - solved by administration. From the collector's seat it is expropriation in slow motion, conducted through paperwork. From the self-defense claimant's seat it is a right said to belong to 'the people' that is unavailable to her exactly when she needs it. From the urban resident's seat the benefits arrive conditionally and late, if at all. From the historian's seat the text is genuinely under-determined. The engine computes these divergences from power, exit and role; the prose does not classify them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: state regulators (institutional, arbitrage exit), gun-control advocacy (organized, mobile), and urban residents (powerless, constrained). Victims: collectors (moderate, constrained), self-defense claimants (powerless, trapped), and dealers and manufacturers (organized, constrained). The trapped powerless claimant sits nearest the full-target end - she cannot move, cannot litigate, and needs the thing that is being withheld. The mobile advocacy organization sits nearest the beneficiary end - it gains from the boundary without bearing its costs. The courts sit at the analytical pole: they set d for everyone else while bearing none of it. One honest complication: the organized power atom contains both a beneficiary and a payer. If the engine resolves per seat from role declarations they separate cleanly; if it aggregates per atom it will average, and that average is itself accurate, because the organized sector really is split.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding institution - the militia - has been absorbed into the National Guard and a professionalized military, so the mandate to keep the militia armed no longer names a live institution. Under this reading that attenuation is what converts the right into a vestige and its regulation into ordinary administration. The counter is that the collective-security problem is transformed rather than dead: private arsenals and mass shootings are a security question the founders would have recognized in kind. The tangled_rope classification rather than snare turns on whether the coordination function is genuine. If the militia rationale is truly dead, the regulation is extraction wearing a security story and the payer seats would compute nearer snare; if the security function is genuine, the extraction is the price of coordination. That is what the militia-obsolescence omega tracks, and the metrics do not settle it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_scope_disagreement,
    'Where is the disagreement among the readings of this kernel located: in the scope of one right, or in the identity of different rights?',
    'Compare the three readings'' structural outputs - scope-limited collective right, pre-existing individual right, resistance-oriented individual right - and ask whether they describe one right with different boundaries or three different rights.',
    'If the readings share one right and differ only on its boundary, this reading forecloses the individual-right reading on a scope question; if they describe different rights, the foreclosure is at the level of the right''s identity and the constraints are more deeply separated than a scope dispute.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_scope_disagreement, conceptual, 'Locating the kernel disagreement for the militia-conditioned reading.').

omega_variable(
    sibling_delta_individual_right,
    'What would change structurally under the individual_right_reading?',
    'Read the sibling story second_amendment_boundary__individual_right_reading; its beneficiary and victim sets should invert this one''s.',
    'Under the sibling, extraction borne by arms-bearers falls sharply and exposure borne by the public rises, and the firearms market becomes the beneficiary rather than the payer. The two stories must not be averaged into a single epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_delta_individual_right, conceptual, 'Structural delta to a sibling reading of the same kernel.').

omega_variable(
    militia_obsolescence,
    'Is the ''well regulated Militia'' still a functioning institution, or has it been replaced by the National Guard and professional policing?',
    'Institutional history of the militia system, the Dick Act and the National Defense Act, plus contemporary federal and state statutes defining the organized and unorganized militia.',
    'If the militia is obsolete, this reading''s rationale is attenuated: the collective-defense right protects an institution that no longer conducts collective defense, and the case for comprehensive regulation strengthens by default. If the militia remains live in the unorganized militia or state defense forces, the reading supports an armed citizen body with a genuine constitutional function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(militia_obsolescence, empirical, 'Whether the institution the prefatory clause names still exists.').

omega_variable(
    founding_era_scope_evidence,
    'Does founding-era and antebellum practice support the militia-conditioned or the individual-right reading of the text?',
    'Archival legal history: militia laws requiring private arms, state ratification debates, the Second Militia Act, antebellum southern statutes disarming free Black people, and Reconstruction-era enforcement.',
    'Evidence that individuals kept arms outside militia service supports the individual-right reading; evidence that the duty to keep arms was tied to militia service supports this one. Both kinds of evidence exist, which is why the kernel is contested and why neither reading can claim the historical record cleanly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_era_scope_evidence, empirical, 'The historical record underdetermining the kernel.').

omega_variable(
    self_defense_residual,
    'If the militia-conditioned reading is correct, is any individual protection for armed self-defense left through due process, the Ninth Amendment, or state constitutions?',
    'Analysis of state constitutional arms provisions - almost all of which are individual-right provisions - and of substantive due process cases.',
    'If residual protection exists, the declared victim set (self-defense claimants) is only partially exposed and the constraint''s effective extraction is lower than the federal boundary alone suggests; if not, the exposure is complete.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(self_defense_residual, conceptual, 'Whether any individual self-defense protection survives outside the Second Amendment.').

omega_variable(
    epsilon_referent_under_contest,
    'Is the arrangement under contest the individual-right regime now in force (cost-bearers: those exposed to gun violence) or the militia-conditioned regulatory regime this reading would constitute (cost-bearers: arms-bearers)?',
    'Apply the fixed referent rule: epsilon is authored for the standing arrangement the story is about, assessed by this reading''s own lights. This story measures the regulatory-authority arrangement; a companion story would be required to measure the private-arms arrangement under the same reading.',
    'If the referent were the private-arms regime, the victim set would invert and the constraint would be a different story with a different type. The two cannot be averaged into one epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(epsilon_referent_under_contest, conceptual, 'Which arrangement this reading''s epsilon measures.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_boundary__militia_conditioned_reading, 1939, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t1939, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 1939, 0.15).
narrative_ontology:measurement(seco_tr_t1968, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 1968, 0.18).
narrative_ontology:measurement(seco_tr_t1986, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 1986, 0.22).
narrative_ontology:measurement(seco_tr_t1994, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 1994, 0.28).
narrative_ontology:measurement(seco_tr_t2008, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 2008, 0.3).
narrative_ontology:measurement(seco_tr_t2010, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 2010, 0.3).
narrative_ontology:measurement(seco_tr_t2022, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 2022, 0.32).
narrative_ontology:measurement(seco_tr_t2026, second_amendment_boundary__militia_conditioned_reading, theater_ratio, 2026, 0.3).

% Extraction over time
narrative_ontology:measurement(seco_be_t1939, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 1939, 0.7).
narrative_ontology:measurement(seco_be_t1968, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 1968, 0.76).
narrative_ontology:measurement(seco_be_t1986, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 1986, 0.78).
narrative_ontology:measurement(seco_be_t1994, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 1994, 0.8).
narrative_ontology:measurement(seco_be_t2008, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 2008, 0.72).
narrative_ontology:measurement(seco_be_t2010, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 2010, 0.7).
narrative_ontology:measurement(seco_be_t2022, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 2022, 0.62).
narrative_ontology:measurement(seco_be_t2026, second_amendment_boundary__militia_conditioned_reading, base_extractiveness, 2026, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t1939, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 1939, 0.45).
narrative_ontology:measurement(seco_su_t1968, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 1968, 0.65).
narrative_ontology:measurement(seco_su_t1986, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 1986, 0.7).
narrative_ontology:measurement(seco_su_t1994, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 1994, 0.78).
narrative_ontology:measurement(seco_su_t2008, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 2008, 0.66).
narrative_ontology:measurement(seco_su_t2010, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 2010, 0.65).
narrative_ontology:measurement(seco_su_t2022, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 2022, 0.58).
narrative_ontology:measurement(seco_su_t2026, second_amendment_boundary__militia_conditioned_reading, suppression_requirement, 2026, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_boundary__militia_conditioned_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_boundary__militia_conditioned_reading, second_amendment_boundary__individual_right_reading).
narrative_ontology:affects_constraint(second_amendment_boundary__militia_conditioned_reading, second_amendment_boundary__insurrectionist_reading).

% DUAL FORMULATION NOTE:
% The second_amendment_boundary kernel decomposes into three readings, each a separate constraint with its own epsilon: militia_conditioned (this story), individual_right, and insurrectionist. They share one text but differ in the right's subject, scope, and beneficiary/victim structure, so they are linked for propagation and never averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
