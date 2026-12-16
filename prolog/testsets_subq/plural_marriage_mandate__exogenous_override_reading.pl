% ============================================================================
% CONSTRAINT STORY: plural_marriage_mandate__exogenous_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_plural_marriage_mandate__exogenous_override_reading, []).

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
 *   constraint_id: plural_marriage_mandate__exogenous_override_reading
 *   human_readable: Federal Anti-Polygamy Coercion and the 1890 Manifesto Settlement
 *   domain: religious/political/legal
 *
 * SUMMARY:
 *   This story is one reading of the plural_marriage_mandate kernel. The
 *   standing arrangement under contest is the federal anti-polygamy regime in
 *   Utah Territory and the settlement it produced between 1862 and 1904:
 *   criminalization of plural marriage (Morrill 1862, Poland 1874, Edmunds
 *   1882, Edmunds-Tucker 1887), imprisonment of cohabitants,
 *   disenfranchisement and the repeal of women's territorial suffrage,
 *   dissolution of the church's corporate entities, and the receivership of
 *   its property, followed by the September 1890 Manifesto and the 1904
 *   Second Manifesto. This reading holds that the Manifesto was coerced
 *   abandonment of a divine requirement rather than legitimate doctrinal
 *   reinterpretation: the practice stopped because Congress and the courts
 *   had made continuation ruinous, and the revelation language supplied a
 *   voluntary form for an involuntary act. Sibling readings of the same
 *   kernel read the Manifesto as prophetic reinterpretation
 *   (endogenous_reinterpretation_reading) or as strategic institutional
 *   adaptation in which the revelation narrative legitimated capitulation
 *   (institutional_pragmatism_reading). Per the kernel-reading rule, the
 *   extractiveness value is assessed over the standing arrangement under
 *   contest as this reading sees it - the coercive regime that obtained the
 *   abandonment - not over the post-1890 settlement that the reading
 *   criticizes.
 *
 * KEY AGENTS:
 *   - federal_government: primary beneficiary (institutional/mobile) - enforces the statutes and receives the compliance and the property
 *   - non_mormon_utah_political_coalition: secondary beneficiary (organized/mobile) - gains territorial political control from disenfranchisement
 *   - latter_day_saint_general_authorities: dual seat (institutional/constrained) - coerced targets who after 1890 administer the coercion
 *   - practicing_polygamists: primary target (moderate/identity_locked) - imprisoned, fined, disenfranchised, then disciplined
 *   - plural_wives_and_children: target and excluded seat (powerless/trapped) - bear household costs with no voice in either decision
 *   - polygamous_families_in_exile_colonies: target (moderate/constrained) - outside federal reach but inside church jurisdiction
 *   - senate_committee_on_privileges_and_elections: analytical observer (institutional/analytical) - assesses whether the abandonment was sincere
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(plural_marriage_mandate__exogenous_override_reading, 0.86).
domain_priors:suppression_score(plural_marriage_mandate__exogenous_override_reading, 0.86).
domain_priors:theater_ratio(plural_marriage_mandate__exogenous_override_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(plural_marriage_mandate__exogenous_override_reading, extractiveness, 0.86).
narrative_ontology:constraint_metric(plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 0.86).
narrative_ontology:constraint_metric(plural_marriage_mandate__exogenous_override_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(plural_marriage_mandate__exogenous_override_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(plural_marriage_mandate__exogenous_override_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(plural_marriage_mandate__exogenous_override_reading, snare).
narrative_ontology:human_readable(plural_marriage_mandate__exogenous_override_reading, "Federal Anti-Polygamy Coercion and the 1890 Manifesto Settlement").
narrative_ontology:topic_domain(plural_marriage_mandate__exogenous_override_reading, "religious/political/legal").

domain_priors:requires_active_enforcement(plural_marriage_mandate__exogenous_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(plural_marriage_mandate__exogenous_override_reading, 'a1d8365f-97f6-445b-b8fc-a348e988927a').
narrative_ontology:cs_kernel_codification('a1d8365f-97f6-445b-b8fc-a348e988927a', fixed_text).
narrative_ontology:cs_authority_grounding('a1d8365f-97f6-445b-b8fc-a348e988927a', lineage).
narrative_ontology:cs_interpretation_layer_present('a1d8365f-97f6-445b-b8fc-a348e988927a').
narrative_ontology:cs_reading_relation('a1d8365f-97f6-445b-b8fc-a348e988927a', plural_marriage_mandate__endogenous_reinterpretation_reading, forecloses).
narrative_ontology:cs_reading_relation('a1d8365f-97f6-445b-b8fc-a348e988927a', plural_marriage_mandate__institutional_pragmatism_reading, coexists_with).
narrative_ontology:cs_axiom('a1d8365f-97f6-445b-b8fc-a348e988927a', foundational, manifesto_bound_by_coercion_not_revelation).
narrative_ontology:cs_axiom_status(manifesto_bound_by_coercion_not_revelation, holdable).
narrative_ontology:cs_axiom_grounding('a1d8365f-97f6-445b-b8fc-a348e988927a', manifesto_bound_by_coercion_not_revelation, empirically_contingent).
narrative_ontology:cs_axiom('a1d8365f-97f6-445b-b8fc-a348e988927a', foundational, plural_marriage_requirement_not_doctrinally_rescinded).
narrative_ontology:cs_axiom_status(plural_marriage_requirement_not_doctrinally_rescinded, holdable).
narrative_ontology:cs_axiom_grounding('a1d8365f-97f6-445b-b8fc-a348e988927a', plural_marriage_requirement_not_doctrinally_rescinded, theological).
narrative_ontology:cs_reference_frame('a1d8365f-97f6-445b-b8fc-a348e988927a', divine_requirement_prior_to_civil_law).
narrative_ontology:cs_drift_state('a1d8365f-97f6-445b-b8fc-a348e988927a', post_second_manifesto_1904, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('a1d8365f-97f6-445b-b8fc-a348e988927a', '').
narrative_ontology:cs_kernel_id(plural_marriage_mandate__exogenous_override_reading, plural_marriage_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(plural_marriage_mandate__exogenous_override_reading, federal_government).
narrative_ontology:constraint_beneficiary(plural_marriage_mandate__exogenous_override_reading, non_mormon_utah_political_coalition).
narrative_ontology:constraint_victim(plural_marriage_mandate__exogenous_override_reading, practicing_polygamists).
narrative_ontology:constraint_victim(plural_marriage_mandate__exogenous_override_reading, plural_wives_and_children).
narrative_ontology:constraint_victim(plural_marriage_mandate__exogenous_override_reading, polygamous_families_in_exile_colonies).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(plural_marriage_mandate__exogenous_override_reading, latter_day_saint_general_authorities).
narrative_ontology:constraint_vindicates(plural_marriage_mandate__exogenous_override_reading, federal_supremacy_over_territories).
narrative_ontology:constraint_vindicates(plural_marriage_mandate__exogenous_override_reading, monogamous_marriage_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Congress and the territorial courts criminalized plural marriage in Utah Territory and then used the Edmunds and Edmunds-Tucker Acts to imprison cohabitants, disenfranchise voters, dissolve the church's corporate charters, and place its property in receivership. Federal appointees governed the territory. The compliance Washington sought was territorial conformity and the end of the church's civil power; the enforcement apparatus could be dismantled once statehood was secured, which is the exit it actually took.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__exogenous_override_reading, federal_government, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(plural_marriage_mandate__exogenous_override_reading, federal_government, beneficiary).

% The territorial Liberal Party, federal officeholders, merchants, and mining interests pressed for disenfranchisement and prosecuted the campaign through the courts. The Edmunds-Tucker test oath handed them political control of Utah, and the receivership opened commercial opportunities. They collected the political gains without bearing the penalties, and their stake dissolved once statehood opened the field to ordinary party competition.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__exogenous_override_reading, non_mormon_utah_political_coalition, beneficiary,
    organized, biographical, mobile, regional).

% The First Presidency and the Quorum of the Twelve administered the church through the campaign: several were imprisoned, many lived in hiding, the presidency itself went underground, and the church's property was seized. In September 1890 Wilford Woodruff issued the Manifesto, and in 1904 the church added the Second Manifesto and began excommunicating those who contracted new plural marriages. Their seat both resisted the coercion and, after 1890, administered it over their own membership; the settlement returned the property and normalized the church's political standing.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__exogenous_override_reading, latter_day_saint_general_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(plural_marriage_mandate__exogenous_override_reading, latter_day_saint_general_authorities, payer).

% Men who entered plural marriages under covenant were prosecuted as cohabitants, fined, imprisoned in the territorial penitentiary, and barred from voting and office. After the Manifesto they faced church discipline if they continued, so their options were to abandon relations they believed eternal, to continue in hiding under both state and church penalties, or to emigrate. Many chose prison terms over abandonment, which is what makes their exit identity-locked rather than merely constrained.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__exogenous_override_reading, practicing_polygamists, payer,
    moderate, biographical, identity_locked, regional).

% Women in plural sealings and their children lost household property to fines and escheat, went without husbands during imprisonment and the underground, and had no seat at either the congressional table or the council that issued the Manifesto. Their economic standing depended on the household and the church, and leaving the community was socially costly. Many defended plural marriage publicly while bearing its material costs privately; women's territorial suffrage, repealed in 1887, was one of the few channels they had and it was closed by the same act.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__exogenous_override_reading, plural_wives_and_children, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(plural_marriage_mandate__exogenous_override_reading, plural_wives_and_children, excluded).

% Families who relocated to settlements in Sonora and Chihuahua and to Alberta to escape federal prosecutors lived outside United States jurisdiction but inside the church's. Plural sealings were performed there after 1890; after 1904 the colonists were caught between the church's discipline and the marriage laws of two states, with distance from Utah making their position both freer and less legible to the authorities who governed their membership.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__exogenous_override_reading, polygamous_families_in_exile_colonies, payer,
    moderate, biographical, constrained, continental).

% During the Reed Smoot hearings (1904-1906) the committee took testimony on post-Manifesto sealings and on the church's influence over Utah politics, assessing whether the declared abandonment was sincere. It neither collected the coercion's gains nor bore its costs; it examined whether the voluntary-compliance story the Manifesto told matched the record.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__exogenous_override_reading, senate_committee_on_privileges_and_elections, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(plural_marriage_mandate__exogenous_override_reading, federal_government).
narrative_ontology:fixing_cost_class(plural_marriage_mandate__exogenous_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Two incompatible legal orders governed one territory: a church polity that recognized plural marriage as a religious duty and a federal government that recognized only monogamous civil marriage. The statutes coordinated the resolution of that conflict by assigning ultimate authority to Congress over the territory and by establishing a single marriage law enforced by courts. After 1890 the church's disciplinary system coordinated community survival by delivering a credible compliance signal to Washington while managing the households that remained plural.
% TRANSFER_FUNCTION: Money, land, liberty, and political rights moved from plural households and the church corporation to the federal government and its receiver through fines, escheated property, and disenfranchisement; after 1890 penalties moved from the church hierarchy onto continuing polygamists as disciplinary sanctions, while the hierarchy's compliance delivered restored property and statehood.
% ABSENT_VOICES: Plural wives and their children had no seat at either table: they were not consulted about the statutes and did not participate in the council that produced the Manifesto. Women who defended plural marriage were not asked about its suspension, and exiled households in Mexico and Canada were outside the negotiation entirely though sealings continued there. Congress, the courts, and the hierarchy would each have heard a different objection if the households had been admitted to the conversation.
% DISAPPEARANCE_RATIONALE: If the federal coercion had vanished in the 1880s, there would have been no Manifesto and no Second Manifesto, no receivership, no underground, and no 1896 statehood on the terms it took; plural marriage would have continued openly and Utah's political structure would have remained theocratic. The households, the church's corporate shape, the property settlements, and the later fundamentalist movements all depend on the coercion having occurred.
% FOUNDING_PROBLEM: Congress needed to govern a territory whose dominant church claimed both civil and religious authority and practiced a marriage form incompatible with the marriage law of every state; the church's temporal power and the courts' weak enforcement made polygamy the central obstacle to Utah's admission.
% FOUNDING_PROBLEM_CORROBORATION: Federal officials and the territorial Liberal Party attest the problem as polygamy and theocratic rule; the church hierarchy attests it as a religious-liberty contest resolved by revelation. Historians outside the benefiting parties (Sarah Barringer Gordon, B. Carmon Hardy, Kathleen Flake) document continued plural sealings after 1890, which the church's own 1904 Second Manifesto indirectly corroborates, and fundamentalist communities attest that the requirement was never lifted. No party outside the dispute has settled whether the problem was polygamy, religious persecution, or federal supremacy.
narrative_ontology:disappearance_verdict(plural_marriage_mandate__exogenous_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(plural_marriage_mandate__exogenous_override_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(plural_marriage_mandate__exogenous_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(plural_marriage_mandate__exogenous_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(plural_marriage_mandate__exogenous_override_reading, 0.86, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(plural_marriage_mandate__exogenous_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(plural_marriage_mandate__exogenous_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(plural_marriage_mandate__exogenous_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base metrics are indexed to the Manifesto moment (time point 28, September 1890): extractiveness 0.86 and suppression 0.86 describe an arrangement at maximum coercive pressure, weeks after the Supreme Court upheld the escheat of church property and with the temples in prospect of loss. Accessibility collapse is 0.62 rather than higher because real alternatives persisted - exile to Mexico and Canada, litigation, underground cohabitation, eventual schism - and resistance is 0.72 because the Saints contested the statutes in court, petitioned Congress, hid households, and went to prison rather than simply dissolving their families. Theater ratio is 0.42 at the Manifesto and rises to 0.66 by 1904: the public declaration of abandonment coexisted with continued sealings performed under hierarchical authority, which the Second Manifesto itself acknowledges by ordering them stopped. The measurement series runs on one shared grid (0, 10, 20, 25, 28, 32, 38, 42) so every metric is authored at every examined time point; the final values do not equal the base values because the base scores describe the act under contest, not the interval's end state. Claim and metrics are authored independently: the claimed type is what the reading holds to be structurally true, and the series is what the record shows.
 *
 * PERSPECTIVAL GAP:
 *   From the federal government's seat the arrangement is the enforcement of a uniform marriage law and of federal authority over a territory governed by a church; the cost falls on others and the benefit is conformity. From the general authorities' seat the same arrangement is duress to be survived: property seizure, imprisoned colleagues, and a choice between institutional destruction and doctrinal capitulation. From a polygamous household's seat it is persecution: a husband in the penitentiary, property lost to fines, a wife with no legal standing, and after 1890 a church court able to impose what the state had imposed. The engine computes these seats separately from the declared roles, powers, and exits; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   federal_government is the structural beneficiary: it collects the compliance and the property, sets the rules, and can exit the enforcement business at will, which places it near the beneficiary end. The non-Mormon territorial coalition is a secondary beneficiary of disenfranchisement and receivership. practicing_polygamists, plural_wives_and_children, and the exile colonies are targets: they pay fines, lose liberty and property, and are held in place by covenant, with the wives and children nearest the full-target end because they are trapped without legal standing. The general authorities sit intermediate and dual: coerced targets who became administrators of the coercion after 1890, with constrained exit. The senate committee sits at the analytical seat with no stake in the outcome.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate's original function - sustaining the covenant community and its household structure - was not displaced by internal decay but by external force, and the arrangement that persisted after 1890 is a different one: a disciplinary apparatus policing the requirement it had publicly withdrawn. Reading this as a rope (a genuine coordination function that evolved) would mislabel the coercion; reading it as pure extraction would miss that the post-1890 disciplinary system did coordinate the community's survival by producing a credible compliance signal. The classification keeps both in view: the coordination is real, and it runs on extraction from the households that continued.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the Manifesto''s authority located in revelatory agency or in externally imposed necessity? This constraint is one reading of kernel plural_marriage_mandate; the sibling readings locate it differently.',
    'Primary-source analysis of Wilford Woodruff''s 1889-1890 deliberations and recorded statements, the timing relative to the May 1890 Supreme Court decision, and the post-Manifesto sealing record.',
    'If the revelatory account is correct, this constraint''s extractiveness falls toward a coordination profile and the beneficiary/victim structure shifts; if coercion is correct, the authored structure stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: revelation versus external necessity.').

omega_variable(
    manifesto_causation,
    'Did federal pressure - the upheld escheat of church property and the prospect of losing the temples - cause the Manifesto''s timing, or was it an independent revelation that would have come anyway?',
    'Comparison of the Manifesto''s date with the legal calendar, Woodruff''s own accounts, and the 1894 restoration of property.',
    'Establishing causation confirms this reading and raises extractiveness; establishing independence supports the endogenous reading and lowers it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(manifesto_causation, empirical, 'Whether federal coercion caused the 1890 Manifesto.').

omega_variable(
    post_manifesto_sealing_authorization,
    'Were the plural marriages sealed after 1890 performed with hierarchical authorization or by rogue actors?',
    'Sealing records from the Mexican and Canadian colonies, the Smoot hearings testimony, and the Second Manifesto''s own declaration that new plural marriages had been solemnized.',
    'Authorized continuation makes the Manifesto a compliance performance and raises theater ratio; rogue practice makes it a genuine rule with ordinary evasion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_manifesto_sealing_authorization, empirical, 'Whether post-1890 plural sealings were church-authorized.').

omega_variable(
    plural_wives_agency,
    'Were women in plural marriages victims of the arrangement, agents who chose it by conviction, or both?',
    'Reading women''s diaries, petitions, and divorce records rather than only the statutes and the hierarchy''s statements.',
    'If wives are agents, the victim set narrows toward the children and the coerced households; if victims, the extraction attributed to the arrangement rises. Either way the federal penalties fell on their households, which is why they remain in the victim set of this reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(plural_wives_agency, conceptual, 'Whether plural wives are victims, agents, or both.').

omega_variable(
    coordination_versus_religious_targeting,
    'Did the anti-polygamy statutes solve a genuine coordination problem - one marriage law in one territory - or target a religious minority for its beliefs?',
    'Comparison with marriage-law enforcement in other territories and with the religious-liberty jurisprudence of Reynolds (1879).',
    'Genuine coordination would move the constraint toward a hybrid coordination/extraction classification; targeted extraction keeps it where it is.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_versus_religious_targeting, conceptual, 'Whether the federal statutes were coordination or religious targeting.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(plural_marriage_mandate__exogenous_override_reading, 0, 42).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(plur_tr_t0, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(plur_tr_t10, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 10, 0.12).
narrative_ontology:measurement(plur_tr_t20, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(plur_tr_t25, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 25, 0.3).
narrative_ontology:measurement(plur_tr_t28, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 28, 0.42).
narrative_ontology:measurement(plur_tr_t32, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 32, 0.55).
narrative_ontology:measurement(plur_tr_t38, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 38, 0.6).
narrative_ontology:measurement(plur_tr_t42, plural_marriage_mandate__exogenous_override_reading, theater_ratio, 42, 0.66).

% Extraction over time
narrative_ontology:measurement(plur_be_t0, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(plur_be_t10, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(plur_be_t20, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(plur_be_t25, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 25, 0.88).
narrative_ontology:measurement(plur_be_t28, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 28, 0.86).
narrative_ontology:measurement(plur_be_t32, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 32, 0.74).
narrative_ontology:measurement(plur_be_t38, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 38, 0.66).
narrative_ontology:measurement(plur_be_t42, plural_marriage_mandate__exogenous_override_reading, base_extractiveness, 42, 0.61).

% Suppression requirement over time
narrative_ontology:measurement(plur_su_t0, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(plur_su_t10, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 10, 0.35).
narrative_ontology:measurement(plur_su_t20, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 20, 0.7).
narrative_ontology:measurement(plur_su_t25, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 25, 0.9).
narrative_ontology:measurement(plur_su_t28, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 28, 0.86).
narrative_ontology:measurement(plur_su_t32, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 32, 0.7).
narrative_ontology:measurement(plur_su_t38, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 38, 0.58).
narrative_ontology:measurement(plur_su_t42, plural_marriage_mandate__exogenous_override_reading, suppression_requirement, 42, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(plural_marriage_mandate__exogenous_override_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(plural_marriage_mandate__exogenous_override_reading, plural_marriage_mandate__endogenous_reinterpretation_reading).
narrative_ontology:affects_constraint(plural_marriage_mandate__exogenous_override_reading, plural_marriage_mandate__institutional_pragmatism_reading).

% DUAL FORMULATION NOTE:
% The plural_marriage_mandate kernel decomposes into three readings with different extractiveness: the endogenous reading (low - a doctrinal clarification received through prophetic authority), the institutional pragmatism reading (moderate - strategic adaptation with an instrumental revelation narrative), and this exogenous reading (high - coercion obtaining the abandonment). They share the same referent - the standing arrangement under contest - but make different structural claims about it, so they are written as separate stories rather than one story with a 'how voluntary' parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
