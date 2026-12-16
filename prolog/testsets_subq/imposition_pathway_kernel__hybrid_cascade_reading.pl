% ============================================================================
% CONSTRAINT STORY: imposition_pathway_kernel__hybrid_cascade_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imposition_pathway_kernel__hybrid_cascade_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: imposition_pathway_kernel__hybrid_cascade_reading
 *   human_readable: Meiji Imposition Pathway: State-Manufactured Fringe and Organic Climb
 *   domain: historical_sociology/state_formation/commitment_systems
 *
 * SUMMARY:
 *   The Meiji settlement is the paradigm case of an imposition pathway. The
 *   restoration government dissolved the domains in 1871, ordered universal
 *   schooling in 1872, conscripted commoners in 1873, commuted samurai
 *   stipends by 1876, and enforced new dress, calendar, and administrative
 *   forms on its own employees and soldiers first. This constraint is one
 *   reading of imposition_pathway_kernel: the hybrid_cascade_reading, which
 *   holds that the decree created a mandatory fringe, officials, teachers,
 *   officers, and conscripts, whose adoption was coerced at the outset and
 *   became the organic climb vector for everyone else. The sibling readings
 *   are separate constraints linked through the network block and the kernel
 *   omega, never folded into this story. The claimed type is tangled_rope:
 *   the arrangement solved a real coordination problem while transferring
 *   labor, revenue, and status asymmetrically. The metrics are authored
 *   independently of the claim.
 *
 * KEY AGENTS:
 *   - meiji_state_ministries: agenda setter (institutional/arbitrage) - issues and enforces the edicts, collects revenue and manpower
 *   - military_officer_corps: beneficiary (organized/constrained) - the armed manufactured fringe
 *   - salaried_officialdom: beneficiary and payer (moderate/constrained) - teachers and prefectural officials required to adopt first
 *   - rural_taxpayer_households: payer (powerless/trapped) - land tax, school fees, sons
 *   - conscripted_young_men: payer (powerless/trapped) - the blood tax, receiving training in exchange
 *   - dispossessed_stipend_samurai: payer (moderate/identity_locked) - estate dissolved, some absorbed into the fringe
 *   - popular_rights_movement: excluded (organized/constrained) - demanded consent, received a narrow Diet
 *   - commoner_women: excluded (powerless/trapped) - nominal inclusion, practical exclusion
 *   - treaty_power_diplomats: observer (institutional/analytical) - external auditors of civilization
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imposition_pathway_kernel__hybrid_cascade_reading, 0.58).
domain_priors:suppression_score(imposition_pathway_kernel__hybrid_cascade_reading, 0.7).
domain_priors:theater_ratio(imposition_pathway_kernel__hybrid_cascade_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imposition_pathway_kernel__hybrid_cascade_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imposition_pathway_kernel__hybrid_cascade_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(imposition_pathway_kernel__hybrid_cascade_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imposition_pathway_kernel__hybrid_cascade_reading, tangled_rope).
narrative_ontology:human_readable(imposition_pathway_kernel__hybrid_cascade_reading, "Meiji Imposition Pathway: State-Manufactured Fringe and Organic Climb").
narrative_ontology:topic_domain(imposition_pathway_kernel__hybrid_cascade_reading, "historical_sociology/state_formation/commitment_systems").

domain_priors:requires_active_enforcement(imposition_pathway_kernel__hybrid_cascade_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imposition_pathway_kernel__hybrid_cascade_reading, 'a09cce25-c43d-45fb-8db5-4d758829425e').
narrative_ontology:cs_kernel_codification('a09cce25-c43d-45fb-8db5-4d758829425e', formalized).
narrative_ontology:cs_authority_grounding('a09cce25-c43d-45fb-8db5-4d758829425e', lineage).
narrative_ontology:cs_interpretation_layer_present('a09cce25-c43d-45fb-8db5-4d758829425e').
narrative_ontology:cs_reading_relation('a09cce25-c43d-45fb-8db5-4d758829425e', imposition_pathway_kernel__endogenous_climb_reading, coexists_with).
narrative_ontology:cs_reading_relation('a09cce25-c43d-45fb-8db5-4d758829425e', imposition_pathway_kernel__exogenous_override_reading, forecloses).
narrative_ontology:cs_axiom('a09cce25-c43d-45fb-8db5-4d758829425e', foundational, manufactured_fringe_precedes_organic_adoption).
narrative_ontology:cs_axiom_status(manufactured_fringe_precedes_organic_adoption, holdable).
narrative_ontology:cs_axiom_grounding('a09cce25-c43d-45fb-8db5-4d758829425e', manufactured_fringe_precedes_organic_adoption, empirically_contingent).
narrative_ontology:cs_axiom('a09cce25-c43d-45fb-8db5-4d758829425e', foundational, override_mechanism_operates_through_fringe_pathway).
narrative_ontology:cs_axiom_status(override_mechanism_operates_through_fringe_pathway, holdable).
narrative_ontology:cs_axiom_grounding('a09cce25-c43d-45fb-8db5-4d758829425e', override_mechanism_operates_through_fringe_pathway, empirically_contingent).
narrative_ontology:cs_created_at('a09cce25-c43d-45fb-8db5-4d758829425e', '').
narrative_ontology:cs_kernel_id(imposition_pathway_kernel__hybrid_cascade_reading, imposition_pathway_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__hybrid_cascade_reading, meiji_state_ministries).
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__hybrid_cascade_reading, military_officer_corps).
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__hybrid_cascade_reading, salaried_officialdom).
narrative_ontology:constraint_victim(imposition_pathway_kernel__hybrid_cascade_reading, rural_taxpayer_households).
narrative_ontology:constraint_victim(imposition_pathway_kernel__hybrid_cascade_reading, conscripted_young_men).
narrative_ontology:constraint_victim(imposition_pathway_kernel__hybrid_cascade_reading, dispossessed_stipend_samurai).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(imposition_pathway_kernel__hybrid_cascade_reading, salaried_officialdom).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the edicts that dissolve the domains in 1871, require schooling in 1872, conscript commoners in 1873, commute samurai stipends by 1876, and codify the land tax. Enforces them through prefectures, police, and the new army, and collects the revenue and manpower. It can revise or abandon any part of the arrangement at will, which is why its exit is unconstrained relative to every seat below it.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, meiji_state_ministries, agenda_setter,
    institutional, generational, arbitrage, national).

% Gains rank, stipends, and the first professionalized military education from the conscription system, and its institution is the state's sharpest enforcement instrument. Individual officers leave only by forfeiting status, and the corps depends on conscript manpower it does not itself supply.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, military_officer_corps, beneficiary,
    organized, generational, constrained, national).

% Teachers and prefectural officials required to adopt the new dress, calendar, and curriculum first, and paid in salary and status for doing so. They are the visible manufactured fringe: adoption is mandatory before it becomes professional identity. Exit means losing employment in a still-narrow economy, so they carry the coercion even while receiving from it.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, salaried_officialdom, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(imposition_pathway_kernel__hybrid_cascade_reading, salaried_officialdom, payer).

% Pay the fixed cash land tax, school fees, and the labor of sons taken by conscription. Their villages had self-governed schooling and dispute resolution under the old order, which the new code replaces. Leaving means abandoning land and kin; ikki resistance was put down and the franchise remains narrow.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, rural_taxpayer_households, payer,
    powerless, biographical, trapped, national).

% Serve terms in the new army, often far from home, under barracks discipline that replaces village status with military rank. Draft evasion carried imprisonment, and the blood tax was among the heaviest costs of the arrangement. They receive literacy and training in exchange, which a minority converts into later mobility.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, conscripted_young_men, payer,
    powerless, biographical, trapped, national).

% Held hereditary stipends and status that the state commuted into bonds and then taxed away by 1876. Their identity was constituted by the estate the state dissolved; armed resistance at Saga in 1874 and Satsuma in 1877 failed, and many drifted into poverty or into the very bureaucracy that dispossessed them. Exit into commoner occupations was formally possible but meant the collapse of self-conception.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, dispossessed_stipend_samurai, payer,
    moderate, biographical, identity_locked, national).

% Rural notables and former samurai who argued that the restored government should be a representative assembly and that new burdens required consent. They were admitted to debate and excluded from policy: press laws, assembly ordinances, and police surveillance narrowed them, and the 1889 constitution gave them a Diet with a narrow franchise and no power over the ministries. They would have renegotiated the tax and conscription burden had they been in the room.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, popular_rights_movement, excluded,
    organized, biographical, constrained, national).

% Nominally included in the 1872 school order, practically routed into domestic instruction; excluded from the franchise, the army, and nearly all offices. They bear household costs of the new system, fees and absent sons, without access to the offices through which the fringe converts adoption into mobility.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, commoner_women, excluded,
    powerless, biographical, trapped, national).

% Hold extraterritorial jurisdiction and tariff control under the unequal treaties, and condition revision on evidence of civilized legal and military institutions. They pay no tax and serve in no army, but their recognition is one of the state's strongest justifications for the imposition, and their archives function as an external audit of the claim.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__hybrid_cascade_reading, treaty_power_diplomats, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imposition_pathway_kernel__hybrid_cascade_reading, meiji_state_ministries).
narrative_ontology:fixing_cost_class(imposition_pathway_kernel__hybrid_cascade_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes law, schooling, currency, weights, and military organization across formerly autonomous domains, creating a common administration and a single chain of command. It also addresses a defensive coordination problem: a fragmented archipelago facing gunboat diplomacy, extraterritoriality, and tariff control.
% TRANSFER_FUNCTION: Moves labor from farm households into barracks and conscript units; money from rural households into the land tax and school fees, and from stipended samurai into the treasury; status from hereditary estate into salaried office; and cultural practice such as dress, calendar, hairstyle, and shrine affiliation from local custom into state standard.
% ABSENT_VOICES: Commoner women, nominally schooled and practically routed into domestic instruction, with no franchise and no office; peasant ikki organizers, imprisoned or killed; the popular rights movement, partly co-opted into a narrow-franchise Diet and partly policed; and Ainu and Ryukyuan populations, incorporated by the same state without representation. None sat where the edicts were issued.
% DISAPPEARANCE_RATIONALE: If the compulsory institutions vanished overnight in 1877, the new army would dissolve into domain-based units, the land-tax rolls would revert to local collection, stipend claims would reassert, and compulsory schooling would fall back to voluntary terakoya-style instruction; the state would lose both the revenue and the manpower needed to resist internal revolt and treaty powers. The arrangements that depend on it are the modern Japanese state, its school system, and its military.
% FOUNDING_PROBLEM: How to consolidate a fragmented Tokugawa order of hereditary domains and statuses into one defensible state under military and commercial encroachment, without an existing popular mandate to authorize the consolidation.
% FOUNDING_PROBLEM_CORROBORATION: The Meiji ministries attest the problem is still live, citing national defense and imperial mission. Treaty-power diplomatic archives attest that legal and military modernization was the price of jurisdiction revision, so the problem was substantially defined by outside recognition. Peasant petitions, ikki demands, popular-rights writings, and postwar historiography attest the burden side and argue the problem was largely solved by 1905 while the machinery continued and turned toward empire. No seat inside the beneficiary set is a sufficient witness on its own.
narrative_ontology:disappearance_verdict(imposition_pathway_kernel__hybrid_cascade_reading, world_rearranges).
narrative_ontology:founding_problem_status(imposition_pathway_kernel__hybrid_cascade_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imposition_pathway_kernel__hybrid_cascade_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imposition_pathway_kernel__hybrid_cascade_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imposition_pathway_kernel__hybrid_cascade_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imposition_pathway_kernel__hybrid_cascade_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(imposition_pathway_kernel__hybrid_cascade_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(imposition_pathway_kernel__hybrid_cascade_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the historical record, not tuned to the claim. Extractiveness peaks in 1877 at 0.70: the land tax had been commuted to cash, conscription was in force, stipends had been commuted, and the state was fighting its own former samurai. It declines afterward as the climb phase converts coercion into accepted practice, with schooling taken up and village elites entering the new assemblies, then rises again around the Russo-Japanese War at 0.63 in 1905 when the same machinery is turned outward and the blood tax repeats. Suppression tracks coercive capacity rather than intention: high through the Satsuma campaign and the press crackdowns of the early 1880s, then plateauing as policing and normalized compliance replace open force. Theater stays moderate, between 0.30 and 0.40, because ritual content such as dress, calendar, imperial ceremony, and rescripts is real but never displaces the functional core of schools, tax offices, and barracks. One shared time grid is used, so every metric is asserted at every examined year.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat computes near the beneficiary pole: the state can change the rules at will and collects revenue and manpower. The payer seats compute near the target pole: rural households and conscripts cannot exit and bear the transfer. The dispossessed samurai compute high despite moderate power because identity-locked exit is the strongest lock in the story, the estate that constituted them having been abolished by the same state that offered them office. The officer corps and salaried officialdom sit mid-low, constrained but receiving. Commoner women and the popular rights movement are authored as excluded rather than payer because their objection was structurally barred from the room rather than priced inside it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the Meiji ministries, the officer corps, and salaried officialdom; victims are rural taxpayers, conscripts, and dispossessed samurai. The derivation runs from those declarations plus exit options: arbitrage exit for the state drives its d toward zero, while trapped or identity-locked exit for the payers drives theirs toward one. No directionality overrides are authored. The moderate power atom holds seats on both sides, salaried officialdom and dispossessed samurai, so its derived d lands near the middle by construction. That is an honest artifact of the Meiji status order, in which the same stratum was simultaneously salaried and dispossessed, not a modeling error to be overridden away.
 *
 * MANDATROPHY ANALYSIS:
 *   The claim is tangled_rope, and classification has to keep it from collapsing into either neighbor. Toward rope: the coordination function is genuine, with legal uniformity, literacy, and a unified command against a real external threat, and the climb phase did deliver broad benefits. Toward snare: the transfer is asymmetric and enforcement-dependent through land tax, conscription, and stipend commutation, and after 1895 the machinery is redirected into imperial expansion, where the coordination story for the Japanese population weakens and the extraction is partly exported. The metrics keep both readings live: extractiveness is well above a coordination floor but far from pure extraction, and suppression stays high throughout. The R5 mismatch consumer should note that founding_problem_status is contested rather than dead: the state attests the problem is live, while critics attest it was solved by 1905 and the machinery persisted for other ends.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_hybrid_cascade,
    'This constraint is one reading of imposition_pathway_kernel: does the Meiji evidence show a real override that manufactures a fringe (hybrid_cascade_reading), an invisible pre-existing fringe whose climb merely looks like an override (endogenous_climb_reading), or an override that bypasses the fringe entirely (exogenous_override_reading)?',
    'Archival comparison of adoption before and after the 1871 to 1873 edicts, among state employees, soldiers, and schoolchildren on one side and non-fringe populations on the other, plus records of who already wore Western dress or attended Western-style schools before the decrees.',
    'If pre-decree adoption already explains the fringe''s practices, the endogenous reading gains and this reading''s manufactured-fringe claim weakens. If post-decree spread among non-fringe groups is independent of the fringe, the exogenous reading gains. This story''s classification would shift accordingly, less extractive if the climb was voluntary and more extractive if the imposition alone did the work.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_hybrid_cascade, conceptual, 'Which reading of the imposition pathway the Meiji case supports; the disagreement is located at the causal status of the decree versus the fringe.').

omega_variable(
    fringe_manufacture_vs_discovery,
    'Was the Meiji fringe genuinely manufactured by decree, or did the decree ratify a segment that was already adopting, the so-called invisible fringe?',
    'Pre-1868 and early-Meiji adoption records: domain schools, rangaku and Western-style units such as the Tokugawa navy, merchant adopters, and samurai who had cut their topknots before 1871.',
    'If substantial prior adoption exists, the manufactured-fringe claim is partly a visibility effect and the extractiveness of the decree is lower than authored. If prior adoption is thin, the manufacture claim holds and the imposition is the operative cause.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fringe_manufacture_vs_discovery, empirical, 'Whether the mandatory fringe was created or merely made visible.').

omega_variable(
    suppression_internalization_split,
    'How much of post-1880 compliance was internalized acceptance rather than continued coercion?',
    'Compare compliance across regions with dense versus light police presence, and examine the postwar trajectory after conscription and the imperial rescript system were abolished in 1945, which removes the coercive mechanism and leaves only whatever internalized norms remain.',
    'If compliance was largely internalized, the authored suppression overstates what was needed to sustain the arrangement and the classification moves toward rope. If compliance tracked police capacity, the tangled_rope reading hardens and the snare component for payer seats is larger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalization_split, empirical, 'Whether late-Meiji compliance was norm internalization or enforced conformity.').

omega_variable(
    net_extraction_vs_coordination_yield,
    'Did the arrangement deliver net coordination gains in literacy, public health, and defense against colonization that offset its extraction?',
    'Compare with non-colonized states facing the same pressure, Siam, the Ottoman Empire, and Qing China, and with the Tokugawa counterfactual trajectory on literacy, military vulnerability, and fiscal capacity.',
    'High net yield supports the tangled_rope claim. Low yield relative to extraction supports a snare reading for the payer seats, since the coordination story would then be cover for state-building rents.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(net_extraction_vs_coordination_yield, empirical, 'Whether the coordination function was worth its extraction or was a cover story.').

omega_variable(
    burden_incidence_by_class,
    'Did the land tax, school fees, and conscription fall disproportionately on smallholders and tenants rather than on the samurai estate that the state dissolved?',
    'Tax registers, conscription rosters, and village records tabulated by class and region, plus comparison of stipend commutation bond values with land tax assessments.',
    'If the burden fell most heavily on the poorest, the authored extractiveness should be higher and the payer seats read closer to pure targets. If the samurai estate bore more of the loss, incidence shifts to the moderate stratum and the identity-locked seat becomes the primary victim.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(burden_incidence_by_class, empirical, 'Who actually paid for the imposition pathway.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imposition_pathway_kernel__hybrid_cascade_reading, 1868, 1912).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(impo_tr_t1868, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1868, 0.4).
narrative_ontology:measurement(impo_tr_t1872, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1872, 0.3).
narrative_ontology:measurement(impo_tr_t1877, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1877, 0.32).
narrative_ontology:measurement(impo_tr_t1883, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1883, 0.35).
narrative_ontology:measurement(impo_tr_t1889, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1889, 0.39).
narrative_ontology:measurement(impo_tr_t1895, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1895, 0.37).
narrative_ontology:measurement(impo_tr_t1905, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1905, 0.38).
narrative_ontology:measurement(impo_tr_t1912, imposition_pathway_kernel__hybrid_cascade_reading, theater_ratio, 1912, 0.36).

% Extraction over time
narrative_ontology:measurement(impo_be_t1868, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1868, 0.45).
narrative_ontology:measurement(impo_be_t1872, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1872, 0.6).
narrative_ontology:measurement(impo_be_t1877, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1877, 0.7).
narrative_ontology:measurement(impo_be_t1883, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1883, 0.64).
narrative_ontology:measurement(impo_be_t1889, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1889, 0.58).
narrative_ontology:measurement(impo_be_t1895, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1895, 0.56).
narrative_ontology:measurement(impo_be_t1905, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1905, 0.63).
narrative_ontology:measurement(impo_be_t1912, imposition_pathway_kernel__hybrid_cascade_reading, base_extractiveness, 1912, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(impo_su_t1868, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1868, 0.55).
narrative_ontology:measurement(impo_su_t1872, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1872, 0.65).
narrative_ontology:measurement(impo_su_t1877, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1877, 0.85).
narrative_ontology:measurement(impo_su_t1883, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1883, 0.82).
narrative_ontology:measurement(impo_su_t1889, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1889, 0.72).
narrative_ontology:measurement(impo_su_t1895, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1895, 0.7).
narrative_ontology:measurement(impo_su_t1905, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1905, 0.72).
narrative_ontology:measurement(impo_su_t1912, imposition_pathway_kernel__hybrid_cascade_reading, suppression_requirement, 1912, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imposition_pathway_kernel__hybrid_cascade_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(imposition_pathway_kernel__hybrid_cascade_reading, imposition_pathway_kernel__endogenous_climb_reading).
narrative_ontology:affects_constraint(imposition_pathway_kernel__hybrid_cascade_reading, imposition_pathway_kernel__exogenous_override_reading).

% DUAL FORMULATION NOTE:
% One kernel (imposition_pathway_kernel), three readings. This story is the hybrid_cascade_reading: the override is real, but its mechanism is the manufacture of a fringe that then climbs. The endogenous reading denies the override's causal force; the exogenous reading denies the fringe pathway. Each reading is a separate constraint with its own epsilon and stakeholder structure; the family is linked here and through the kernel omega, never merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
