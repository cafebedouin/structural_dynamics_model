% ============================================================================
% CONSTRAINT STORY: second_amendment_text__collective_security_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_text__collective_security_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: second_amendment_text__collective_security_reading
 *   human_readable: Second Amendment Collective-Security Reading (Militia-Conditioned Right to Arms)
 *   domain: legal/constitutional/political
 *
 * SUMMARY:
 *   The Second Amendment's text is a single commitment read three ways. This
 *   story instantiates the collective-security reading: the militia clause
 *   ('A well regulated Militia, being necessary to the security of a free
 *   State') states the purpose that conditions the right, and the right to
 *   keep and bear arms belongs to the organized civic defense of the polity
 *   rather than to individuals apart from it. On this reading the state
 *   regulatory apparatus is the structural beneficiary: licensing,
 *   registration, prohibited-person rules, and permit regimes are permissible
 *   instruments of collective security. Individual arms holders are a
 *   constrained class bearing compliance costs, criminal exposure, and the
 *   discretion of issuing authorities. The reading does not claim regulation
 *   is costless or benign: a genuine coordination function (organizing the
 *   common defense, distributing the costs of security) and asymmetric
 *   extraction (a professional regulatory apparatus sustained by the same
 *   structure) run through the same arrangement, which is why the claimed
 *   type is tangled_rope rather than rope. Because this is one reading of a
 *   contested kernel, committer structure is recorded in omega variables and
 *   kernel_context rather than in the standard fields.
 *
 * KEY AGENTS:
 *   - state_arms_regulatory_apparatus: primary beneficiary (institutional/arbitrage) â administers and enforces arms rules; collects fees, budget, and jurisdiction
 *   - organized_militia_establishment: beneficiary (institutional/constrained) â the 'well regulated Militia' of the text; the institution the clause names
 *   - gun_violence_affected_communities: beneficiary (moderate/constrained) â intended security recipient with no rulemaking seat
 *   - individual_firearm_owners: primary target class (moderate/constrained) â bears compliance costs and criminal exposure
 *   - discretionary_permit_applicants: primary target (powerless/trapped) â bears issuing-authority discretion; historically disarmed by it
 *   - licensed_firearms_dealers: dual-positioned target (organized/constrained) â compliance burden plus barrier-to-entry protection
 *   - second_amendment_advocacy_organizations: organized contending payer (organized/mobile) â litigates against the arrangement, forum-shops
 *   - constitutional_courts: authoritative observer (institutional/analytical) â adjudicates the kernel
 *   - formerly_incarcerated_persons: excluded (powerless/trapped) â categorically outside the right, bearing its heaviest penalties
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_text__collective_security_reading, 0.58).
domain_priors:suppression_score(second_amendment_text__collective_security_reading, 0.62).
domain_priors:theater_ratio(second_amendment_text__collective_security_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_text__collective_security_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(second_amendment_text__collective_security_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(second_amendment_text__collective_security_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_text__collective_security_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(second_amendment_text__collective_security_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_text__collective_security_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_text__collective_security_reading, "Second Amendment Collective-Security Reading (Militia-Conditioned Right to Arms)").
narrative_ontology:topic_domain(second_amendment_text__collective_security_reading, "legal/constitutional/political").

domain_priors:requires_active_enforcement(second_amendment_text__collective_security_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_text__collective_security_reading, '9d842064-d128-43a5-8691-5cddba67cbe6').
narrative_ontology:cs_kernel_codification('9d842064-d128-43a5-8691-5cddba67cbe6', fixed_text).
narrative_ontology:cs_authority_grounding('9d842064-d128-43a5-8691-5cddba67cbe6', lineage).
narrative_ontology:cs_interpretation_layer_present('9d842064-d128-43a5-8691-5cddba67cbe6').
narrative_ontology:cs_reading_relation('9d842064-d128-43a5-8691-5cddba67cbe6', second_amendment_text__individual_right_reading, forecloses).
narrative_ontology:cs_reading_relation('9d842064-d128-43a5-8691-5cddba67cbe6', second_amendment_text__originalist_civic_virtue_reading, influences).
narrative_ontology:cs_axiom('9d842064-d128-43a5-8691-5cddba67cbe6', foundational, militia_clause_conditions_the_right).
narrative_ontology:cs_axiom_status(militia_clause_conditions_the_right, holdable).
narrative_ontology:cs_axiom_grounding('9d842064-d128-43a5-8691-5cddba67cbe6', militia_clause_conditions_the_right, conventional).
narrative_ontology:cs_axiom('9d842064-d128-43a5-8691-5cddba67cbe6', foundational, collective_security_permits_regulation_of_individual_arms).
narrative_ontology:cs_axiom_status(collective_security_permits_regulation_of_individual_arms, holdable).
narrative_ontology:cs_axiom_grounding('9d842064-d128-43a5-8691-5cddba67cbe6', collective_security_permits_regulation_of_individual_arms, instrumental).
narrative_ontology:cs_reference_frame('9d842064-d128-43a5-8691-5cddba67cbe6', well_regulated_militia_framework).
narrative_ontology:cs_drift_state('9d842064-d128-43a5-8691-5cddba67cbe6', post_heller_individual_right_settlement, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('9d842064-d128-43a5-8691-5cddba67cbe6', '').
narrative_ontology:cs_kernel_id(second_amendment_text__collective_security_reading, second_amendment_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_text__collective_security_reading, state_arms_regulatory_apparatus).
narrative_ontology:constraint_beneficiary(second_amendment_text__collective_security_reading, organized_militia_establishment).
narrative_ontology:constraint_beneficiary(second_amendment_text__collective_security_reading, gun_violence_affected_communities).
narrative_ontology:constraint_victim(second_amendment_text__collective_security_reading, individual_firearm_owners).
narrative_ontology:constraint_victim(second_amendment_text__collective_security_reading, discretionary_permit_applicants).
narrative_ontology:constraint_victim(second_amendment_text__collective_security_reading, licensed_firearms_dealers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(second_amendment_text__collective_security_reading, licensed_firearms_dealers).
narrative_ontology:constraint_victim(second_amendment_text__collective_security_reading, second_amendment_advocacy_organizations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces the rules governing who may possess, carry, sell, and transfer arms: licensing standards, prohibited-person categories, registration and record-keeping, and the criminal penalties attached to noncompliance. It collects permit fees, appropriations, and jurisdiction from the arrangement, and it is the seat that a collective-security reading supplies with constitutional warrant. Its own exposure is small: adverse rulings change the scope of its authority, not its existence.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, state_arms_regulatory_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).

% The institution the text names: state National Guard and state defense forces, federally recognized, trained, and equipped. It receives standing, equipment, and arms from the arrangement and is the direct object of the coordination function. Its autonomy is constrained because Congress may federalize it, and it has little independent say over how the militia clause is interpreted.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, organized_militia_establishment, beneficiary,
    institutional, generational, constrained, national).

% They receive the security output that justifies the arrangement: screening of prohibited persons, regulation of transfer, and enforcement. They have no seat at the rulemaking table, their benefit is indirect and contested in magnitude, and they also bear residual costs when regulation fails or when enforcement falls on them unevenly.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, gun_violence_affected_communities, beneficiary,
    moderate, generational, constrained, local).

% They bear the transfer: licensing and registration fees, waiting periods, training mandates, storage requirements, and criminal liability for technical violations. They cannot exit the arrangement without leaving the jurisdiction or the activity, and under this reading their constitutional claim runs only to arms held in a manner the state recognizes as civic defense. Their burden is not proportionally tied to any measured safety outcome they can point to.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, individual_firearm_owners, payer,
    moderate, biographical, constrained, national).

% They must satisfy an issuing official who decides whether they have good cause or good character, and they bear the full cost of delay, denial, and appeal with no reciprocal check on that official. Historically this discretion was used to disarm Black Southerners, immigrants, and political dissidents, and the arrangement's suppression concentrates here. Their exit sits inside another person's judgment, which is why their effective target status is the highest in the story.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, discretionary_permit_applicants, payer,
    powerless, biographical, trapped, local).

% They absorb inspection, record-keeping, licensing, and revocation risk, and can be prosecuted for clerical errors. They are also protected by the same barrier that burdens them: licensing limits entry and sustains margins. Their position is genuinely dual, so their effective directionality sits nearer symmetric than the owners' or the applicants'.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, licensed_firearms_dealers, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_text__collective_security_reading, licensed_firearms_dealers, beneficiary).

% They litigate against the arrangement, bear adverse rulings and regulatory costs, and can forum-shop among circuits and states to pursue favorable doctrine. They are the organized resistance the constraint meets, and their mobility means the suppression they experience is far lower than their nominal target status would suggest.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, second_amendment_advocacy_organizations, payer,
    organized, biographical, mobile, national).

% They adjudicate the kernel: whether the militia clause conditions the right, what the militia is now, and how far regulation may go. They neither collect the extraction nor bear it, though their rulings determine its scope. Under the collective-security reading they are the authoritative interpreter named by the commitment structure.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% They are categorically outside the right and outside the regulatory conversation, though they bear its heaviest penalties. Felon-disarmament regimes apply to them permanently in most jurisdictions, and they have no seat in the litigation over the clause's meaning. Their exclusion is treated as background rather than as a constitutional question.
narrative_ontology:constraint_stakeholder(second_amendment_text__collective_security_reading, formerly_incarcerated_persons, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_text__collective_security_reading, state_arms_regulatory_apparatus).
narrative_ontology:fixing_cost_class(second_amendment_text__collective_security_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes the common defense: mustering, arming, disciplining, and directing a militia so that a free state can repel invasion and suppress insurrection, and distributing the costs of that security across the polity. It also performs a standing screening function, deciding who may hold arms.
% TRANSFER_FUNCTION: Moves authority over arms from individuals to the state apparatus, and moves the costs of security (equipment, training, liability, criminal exposure) onto arms holders and dealers, while the apparatus collects permit fees, appropriations, and jurisdiction.
% ABSENT_VOICES: Formerly incarcerated persons are categorically outside the right and cannot speak within it, though they bear its heaviest penalties. Individual-rights claimants press an interpretation this reading's framework does not cognize, and the unorganized civilian population the militia clause historically presupposed now has no institutional voice, since the militia is a federally recognized reserve. Historically disarmed minorities were absent from the conversation for generations, and their exclusion is the sharpest charge against the arrangement.
% DISAPPEARANCE_RATIONALE: If the Second Amendment's regulatory arrangement vanished overnight, state licensing and permit regimes would lose their constitutional basis, prohibited-person categories would be litigated within days, the National Guard's charter as the militia would be severed from the text, and both the regulatory apparatus and the arms-rights litigation industry would reorganize around a different equilibrium. The security function would not vanish but would be redistributed to ordinary legislation and policing.
% FOUNDING_PROBLEM: How a republic organizes its common defense without a standing army it distrusts: how arms, training, and command are distributed so that security does not depend on a professional force or a monarch's garrison.
% FOUNDING_PROBLEM_CORROBORATION: Both sides of the founding record attest the problem (Federalist 29, Brutus's militia objections, the Virginia ratifying convention), and modern military historians corroborate that the militia's defense function was substantially superseded by the National Guard's federalization (Dick Act 1903, National Defense Act 1916, Perpich v. DoD 1990). Whether the security problem is still live is contested: the regulatory apparatus and the organized militia attest that it is; gun-rights litigants and independent historians attest that the militia form is obsolete while the underlying security problem persists in a different institutional form. No source outside the benefiting regulatory apparatus attests that the militia clause today solves the problem it was written for.
narrative_ontology:disappearance_verdict(second_amendment_text__collective_security_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_text__collective_security_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_text__collective_security_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_text__collective_security_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_text__collective_security_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_text__collective_security_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_text__collective_security_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_text__collective_security_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is moderate-high rather than predatory: the arrangement administers a genuine security function while transferring real resources (fees, compliance labor, discretion, criminal exposure) from arms holders to the apparatus, and the burden is not demonstrably proportional to safety output. Suppression (0.62) is higher because persistence depends on active enforcement rather than preference: statutory prohibited-person categories, discretionary issuance, and criminal liability for technical violations leave payer seats no lawful alternative but compliance. Theater (0.45) is substantial: the militia the text names was progressively absorbed into the federal reserve establishment (Uniform Militia Act 1792, Dick Act 1903, National Defense Act 1916, Perpich v. DoD 1990), so the collective-security justification performs increasing rhetorical work for an apparatus whose daily function is individual eligibility screening. Accessibility collapse (0.50) is middling: amendment is practically foreclosed and the Supreme Court has repudiated this reading, but interstate variation, state constitutional provisions, and scholarly persistence keep alternatives live. Resistance (0.62) is substantial and organized. The temporal series runs on a single shared grid (1791, 1868, 1903, 1968, 2008, 2024) so every metric is authored at every examined point: extraction climbs with the federal apparatus, dips slightly after Heller's federal constraint, then rises as state regimes expand; theater rises monotonically as the militia's institutional referent recedes. fixing_cost is prohibitive for the payer class because the constraint is constitutional-structural: removal requires amendment or a doctrinal revolution plus fifty-state legislative change; the 2008 reversal of the federal reading shows doctrinal change is possible, which is why the omega reading_viability_post_heller records that uncertainty.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat the arrangement is coordination: it organizes the common defense, screens prohibited persons, sustains a lawful market, and supplies the standing that comes from administering a constitutional right. From the constrained payer seats the identical structure is a discretionary gate: fees, documentation, waiting periods, and prosecution for clerical error, with an official holding the decision. The organized militia experiences it as a charter; the powerless permit applicant experiences it as a trap inside someone else's judgment; the dealer experiences it as both barrier and protection. The engine computes these seat divergences from power and exit data; the authored claim does not adjudicate which seat is right, and the divergence is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary pole: the state regulatory apparatus (low d) because the arrangement supplies fees, budget, jurisdiction, and professional standing; the organized militia establishment because the text names it as the right's subject; communities affected by gun violence because public safety is the coordination function's intended output. Victims sit near the target pole: individual owners, discretionary applicants, and licensed dealers bear the transfer. Applicants carry the highest effective target status because their exit is trapped inside an official's discretion; dealers sit nearer symmetric because the licensing barrier that costs them also protects them from competition; advocacy organizations are organized and mobile, so their target status is damped despite adverse rulings. These are declarations of structural position, not computed values: the engine derives d from them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is rope versus snare. A pure rope reading takes the security function at face value and scores extraction near the coordination floor; a pure snare reading treats the militia clause as pure cover and scores coordination at zero. Neither is honest. Tangled rope holds because both are true of the same structure: the security function is real (a state does organize defense and does screen dangerous persons), and the apparatus collects from the same machinery that delivers it. The R5 genealogy is where mandatrophy would surface: if the founding problem were dead while the arrangement persisted and the world would rearrange without it, the mismatch consumer would flag a capture/zombie arrangement. Here founding_problem_status is contested, not dead, with disappearance_verdict world_rearranges, so no mismatch flag is warranted; that is exactly why the claim is tangled_rope rather than piton or snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_second_amendment_text_reading_divergence,
    'This constraint is one reading (collective_security_reading) of the contested kernel second_amendment_text. Where is the disagreement with sibling readings located, and what would a sibling reading change structurally?',
    'Cross-reading comparison against second_amendment_text__individual_right_reading and second_amendment_text__originalist_civic_virtue_reading: locate the divergence in (a) whether the militia clause is operative-conditioning or prefatory, (b) the beneficiary set (state apparatus vs individual right-holder vs citizen-soldier), and (c) the constraint''s directionality (state-constraining vs individual-constraining).',
    'If the militia clause is merely prefatory, this reading''s beneficiary structure inverts: the state apparatus becomes the engine-computed target rather than the beneficiary, and the claimed tangled_rope collapses toward the individual-right reading''s profile.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_second_amendment_text_reading_divergence, conceptual, 'Kernel-reading divergence: operative militia clause vs individual right vs civic virtue.').

omega_variable(
    modern_militia_identity,
    'Is the organized militia of the text structurally the National Guard and state defense forces, or has the militia been absorbed by the federal military so that the clause''s coordination function is now largely ceremonial?',
    'Institutional history and doctrine: Militia Act 1792, Dick Act 1903, National Defense Act 1916, Perpich v. DoD (1990), plus the current statutory split between organized militia (Guard and naval militia) and unorganized militia.',
    'If absorbed, the coordination function is largely theater: theater_ratio rises toward the substitution range and the arrangement acquires piton contamination at the militia seat, while the regulatory apparatus''s extraction stands on a weaker constitutional footing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(modern_militia_identity, empirical, 'Whether the ''well regulated Militia'' still exists as an institution.').

omega_variable(
    security_function_vs_apparatus_rent,
    'Do licensing, registration, and prohibited-person rules deliver measurable collective-security benefit proportional to their compliance burden, or does the apparatus persist primarily for its own institutional rents?',
    'Outcome-to-burden analysis: firearms homicide and suicide rates across permissive and restrictive regimes, permit-denial data, and regulatory budget and headcount growth independent of safety metrics.',
    'If rent-driven, the tangled_rope degrades toward snare for the payer seats: the coordination story becomes cover and the apparatus moves further toward the beneficiary pole. If benefit-proportional, extraction approaches the coordination floor.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(security_function_vs_apparatus_rent, empirical, 'Whether the regulatory apparatus serves security or itself.').

omega_variable(
    discretionary_licensing_incidence,
    'Is may-issue discretion a safety instrument or a historical mechanism of political and racial disarmament?',
    'Archival record of discretionary denials (post-Reconstruction Black Codes, southern sheriff discretion, pre-1987 California, New York''s Sullivan-era administration) plus modern permit-issuance data disaggregated by race, neighborhood, and political affiliation.',
    'If discretionary, the applicant seat''s effective target status rises toward the maximum and the arrangement reads as snare for that seat, materially changing the suppression and extractiveness profile of the whole story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(discretionary_licensing_incidence, empirical, 'Distributional incidence of discretionary permit authority.').

omega_variable(
    reading_viability_post_heller,
    'Has the collective-security reading been authoritatively repudiated (Heller 2008, Bruen 2022) such that its foundational axiom is no longer holdable, or does it persist as a live minority interpretation?',
    'Doctrinal tracking of lower-court reliance on militia-clause reasoning, scholarly persistence (Cornell, Bogus, Lund, Breyer dissents), and state-court interpretation independent of federal doctrine.',
    'If authoritatively overridden, the axiom''s status changes from holdable to overridden and the drift state''s repudiation pressure is confirmed severe rather than substantial; if live, the current substantial rating stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_viability_post_heller, conceptual, 'Whether the reading survives Heller and Bruen as a live position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_text__collective_security_reading, 1791, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(second_amendment_collective_security_tr_t1791, second_amendment_text__collective_security_reading, theater_ratio, 1791, 0.12).
narrative_ontology:measurement(second_amendment_collective_security_tr_t1868, second_amendment_text__collective_security_reading, theater_ratio, 1868, 0.22).
narrative_ontology:measurement(second_amendment_collective_security_tr_t1903, second_amendment_text__collective_security_reading, theater_ratio, 1903, 0.33).
narrative_ontology:measurement(second_amendment_collective_security_tr_t1968, second_amendment_text__collective_security_reading, theater_ratio, 1968, 0.38).
narrative_ontology:measurement(second_amendment_collective_security_tr_t2008, second_amendment_text__collective_security_reading, theater_ratio, 2008, 0.41).
narrative_ontology:measurement(second_amendment_collective_security_tr_t2024, second_amendment_text__collective_security_reading, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(second_amendment_collective_security_be_t1791, second_amendment_text__collective_security_reading, base_extractiveness, 1791, 0.3).
narrative_ontology:measurement(second_amendment_collective_security_be_t1868, second_amendment_text__collective_security_reading, base_extractiveness, 1868, 0.46).
narrative_ontology:measurement(second_amendment_collective_security_be_t1903, second_amendment_text__collective_security_reading, base_extractiveness, 1903, 0.44).
narrative_ontology:measurement(second_amendment_collective_security_be_t1968, second_amendment_text__collective_security_reading, base_extractiveness, 1968, 0.56).
narrative_ontology:measurement(second_amendment_collective_security_be_t2008, second_amendment_text__collective_security_reading, base_extractiveness, 2008, 0.51).
narrative_ontology:measurement(second_amendment_collective_security_be_t2024, second_amendment_text__collective_security_reading, base_extractiveness, 2024, 0.58).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(second_amendment_text__collective_security_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_text__collective_security_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_text__collective_security_reading, second_amendment_text__individual_right_reading).
narrative_ontology:affects_constraint(second_amendment_text__collective_security_reading, second_amendment_text__originalist_civic_virtue_reading).

% DUAL FORMULATION NOTE:
% The second_amendment_text kernel decomposes into three readings sharing one constitutional text but instantiating structurally distinct constraints: collective_security_reading (this story: militia-conditioned right, state apparatus as beneficiary), individual_right_reading (personal self-defense core, state as constrained target), and originalist_civic_virtue_reading (universal armed citizenry, citizen-soldier as bearer). They are linked as a family because each is cited as evidence for or against the others in the same interpretive dispute, but they do not share an epsilon: each is epsilon-invariant on its own reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
