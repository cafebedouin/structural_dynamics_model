% ============================================================================
% CONSTRAINT STORY: imperial_mandate__bakufu_delegation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imperial_mandate__bakufu_delegation_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: imperial_mandate__bakufu_delegation_reading
 *   human_readable: Tokugawa Delegation of the Imperial Mandate
 *   domain: political/historical
 *
 * SUMMARY:
 *   The Tokugawa order (1603-1868) settled the government of Japan on a
 *   division of sovereign functions: the emperor in Kyoto held the regalia,
 *   the calendar, and the rites that made rule legitimate, while the shogun
 *   in Edo held the armies, the courts, the mints, and the power to assign
 *   domains. The court ordinances of 1615 and bakufu rank-granting confined
 *   the emperor to ritual, scholarship, and ceremony. This constraint is the
 *   bakufu_delegation_reading of the imperial_mandate kernel: it treats the
 *   division as a legitimate constitutional arrangement in which the mandate
 *   is fully exercised through an installed office. Its sibling, the
 *   loyalist_restoration_reading, treats the same division as usurpation and
 *   holds that the mandate requires the emperor's unmediated exercise. The
 *   readings agree that the throne is the source of legitimacy; they disagree
 *   about whether granting it and governing can be separated.
 *
 * KEY AGENTS:
 *   - tokugawa_shogunate: agenda setter and principal beneficiary of the delegated order (institutional/arbitrage)
 *   - imperial_court: legitimacy source held under regulation (moderate/identity_locked), bearing political suppression while gaining security and ritual primacy
 *   - samurai_estate: hereditary governing stratum collecting stipends (organized/constrained)
 *   - daimyo_domains: territorial lords under investiture (powerful/constrained)
 *   - villager_taxpayers: material base of the order (powerless/trapped)
 *   - townspeople_merchants: urban creditors and licensees (organized/constrained)
 *   - outcast_groups: hereditary communities outside the honored order (powerless/trapped)
 *   - imperial_loyalists: excluded advocates of direct imperial rule (moderate/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imperial_mandate__bakufu_delegation_reading, 0.68).
domain_priors:suppression_score(imperial_mandate__bakufu_delegation_reading, 0.7).
domain_priors:theater_ratio(imperial_mandate__bakufu_delegation_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imperial_mandate__bakufu_delegation_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(imperial_mandate__bakufu_delegation_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(imperial_mandate__bakufu_delegation_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imperial_mandate__bakufu_delegation_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(imperial_mandate__bakufu_delegation_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imperial_mandate__bakufu_delegation_reading, tangled_rope).
narrative_ontology:human_readable(imperial_mandate__bakufu_delegation_reading, "Tokugawa Delegation of the Imperial Mandate").
narrative_ontology:topic_domain(imperial_mandate__bakufu_delegation_reading, "political/historical").

domain_priors:requires_active_enforcement(imperial_mandate__bakufu_delegation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imperial_mandate__bakufu_delegation_reading, '7d9b885d-ff74-49ae-9067-9e9e38746408').
narrative_ontology:cs_kernel_codification('7d9b885d-ff74-49ae-9067-9e9e38746408', formalized).
narrative_ontology:cs_authority_grounding('7d9b885d-ff74-49ae-9067-9e9e38746408', lineage).
narrative_ontology:cs_interpretation_layer_present('7d9b885d-ff74-49ae-9067-9e9e38746408').
narrative_ontology:cs_reading_relation('7d9b885d-ff74-49ae-9067-9e9e38746408', imperial_mandate__loyalist_restoration_reading, coexists_with).
narrative_ontology:cs_axiom('7d9b885d-ff74-49ae-9067-9e9e38746408', foundational, mandate_mediated_through_installed_office).
narrative_ontology:cs_axiom_status(mandate_mediated_through_installed_office, holdable).
narrative_ontology:cs_axiom_grounding('7d9b885d-ff74-49ae-9067-9e9e38746408', mandate_mediated_through_installed_office, conventional).
narrative_ontology:cs_axiom('7d9b885d-ff74-49ae-9067-9e9e38746408', secondary, imperial_political_abstention_secures_the_throne).
narrative_ontology:cs_axiom_status(imperial_political_abstention_secures_the_throne, holdable).
narrative_ontology:cs_axiom_grounding('7d9b885d-ff74-49ae-9067-9e9e38746408', imperial_political_abstention_secures_the_throne, instrumental).
narrative_ontology:cs_reference_frame('7d9b885d-ff74-49ae-9067-9e9e38746408', delegated_mandate_bifurcated_sovereignty).
narrative_ontology:cs_drift_state('7d9b885d-ff74-49ae-9067-9e9e38746408', post_restoration_constitutional_order, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('7d9b885d-ff74-49ae-9067-9e9e38746408', '').
narrative_ontology:cs_kernel_id(imperial_mandate__bakufu_delegation_reading, imperial_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imperial_mandate__bakufu_delegation_reading, tokugawa_shogunate).
narrative_ontology:constraint_beneficiary(imperial_mandate__bakufu_delegation_reading, samurai_estate).
narrative_ontology:constraint_beneficiary(imperial_mandate__bakufu_delegation_reading, daimyo_domains).
narrative_ontology:constraint_victim(imperial_mandate__bakufu_delegation_reading, imperial_court).
narrative_ontology:constraint_victim(imperial_mandate__bakufu_delegation_reading, villager_taxpayers).
narrative_ontology:constraint_victim(imperial_mandate__bakufu_delegation_reading, townspeople_merchants).
narrative_ontology:constraint_victim(imperial_mandate__bakufu_delegation_reading, outcast_groups).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(imperial_mandate__bakufu_delegation_reading, imperial_court).
narrative_ontology:constraint_beneficiary(imperial_mandate__bakufu_delegation_reading, townspeople_merchants).
narrative_ontology:constraint_victim(imperial_mandate__bakufu_delegation_reading, daimyo_domains).
narrative_ontology:constraint_vindicates(imperial_mandate__bakufu_delegation_reading, imperial_line_continuity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the realm from Edo. It holds military command, judicial authority, currency and road regulation, and the power to assign, transfer, or abolish domains; it receives the imperial commission that makes its rule legitimate and regulates the court in Kyoto through the shogun's deputy and the 1615 court ordinances. Revenue flows to it from its own domains and from exactions on commerce, and it dispenses stipends to bannermen. Exit looks like arbitrage: it can take the legitimacy the throne confers while leaving ritual duties with the court.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, tokugawa_shogunate, agenda_setter,
    institutional, generational, arbitrage, national).

% Holds the throne and the regalia in Kyoto and performs the rites, calendar, and investitures from which the shogun's authority is drawn. Its ranks, marriages, abdications, and contacts are regulated by the bakufu and its income is set by bakufu provision; nobles who press for more are watched or moved. It gains dynastic continuity, security, and ritual supremacy; it loses political initiative. Exit is identity-locked: the institution constitutes the person who occupies it, and there is no way to stop being the throne's source of legitimacy while remaining the throne.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, imperial_court, payer,
    moderate, civilizational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(imperial_mandate__bakufu_delegation_reading, imperial_court, beneficiary).

% The hereditary warrior stratum, from bakufu bannermen through domain retainers. It monopolizes arms, office, and honor; it collects stipends in rice and staffs both governments. Ranks differ greatly inside it: upper houses prospered while many lower retainers fell into debt or lost stipend. Exit is constrained: status is hereditary, and leaving means becoming a masterless ronin without land or income.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, samurai_estate, beneficiary,
    organized, generational, constrained, national).

% Territorial lords holding domains under the shogun's investiture. They govern their own lands, keep their own retainers, and rotate residence between domain and Edo under alternate attendance. They get security against rivals and internal order, and they owe military service, public works, and ceremonial expenses. Exit is constrained: domains can be transferred, reduced, or abolished, and defiance invites confiscation.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, daimyo_domains, beneficiary,
    powerful, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(imperial_mandate__bakufu_delegation_reading, daimyo_domains, payer).

% Peasants registered in villages and assessed for rice tribute and labor service; they carry the material base of the whole order. Village headmen bargain over assessments, and petitions or uprisings sometimes win relief, but registration binds people to the land and limits movement. For most, exit is trapped: departure is illegal and the status order fixes their place.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, villager_taxpayers, payer,
    powerless, biographical, trapped, local).

% Urban merchants, shippers, and moneylenders in Edo, Osaka, and Kyoto. They provision rice markets, finance daimyo and bakufu deficits, and hold licensed monopolies; they pay dues, are assessed forced loans, and have debts annulled by decree while the peace economy enriches some of them. Exit is constrained: wealth buys leverage and occasional privilege, not political voice.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, townspeople_merchants, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(imperial_mandate__bakufu_delegation_reading, townspeople_merchants, beneficiary).

% Communities assigned polluting occupations such as butchery, leatherwork, burial, and prison service, and placed outside the honored status order. They perform work the order requires but refuses to honor, live in segregated settlements, and are subject to sumptuary and residence restrictions. Exit is trapped: the status is hereditary and the stigma follows the person, not the occupation.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, outcast_groups, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(imperial_mandate__bakufu_delegation_reading, outcast_groups, excluded).

% Court nobles, kokugaku scholars, and samurai of loyalist domains who hold that the emperor's mandate requires his own rule. They petition, conspire, and are watched, purged, or executed by the bakufu. They are excluded from the settled arrangement: if their claim were admitted, the delegation that governs them would dissolve.
narrative_ontology:constraint_stakeholder(imperial_mandate__bakufu_delegation_reading, imperial_loyalists, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imperial_mandate__bakufu_delegation_reading, tokugawa_shogunate).
narrative_ontology:fixing_cost_class(imperial_mandate__bakufu_delegation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one acknowledged source of legitimate authority, the throne's commission, that lets a single military office arbitrate among domains, standardize obligations, and end a century of inter-domain war; it also fixes a status order that assigns office, land, and duty without open contest.
% TRANSFER_FUNCTION: Moves rice and labor from villages to the samurai stipendiary stratum and the bakufu treasury; moves the credit of legitimacy from the throne to the shogunate; moves political decision from Kyoto to Edo; and redistributes fiefs among lords as the shogunate assigns, transfers, or confiscates them.
% ABSENT_VOICES: The throne's own political voice is absent by statute; loyalist nobles and samurai who would assert direct imperial rule are watched, purged, or driven underground; villagers appear only through petition and uprising; outcast communities and women are outside the conversation entirely. Those excluded would say the delegation has become permanent rather than conditional, and that the peace it buys is paid for by those it silences.
% DISAPPEARANCE_RATIONALE: Without the shogunate's arbitration and the court's grant together, the domains would have no common arbiter: daimyo rivalry, the court's own claims, and the military power of the great domains would reorganize government around whichever coalition could seize Kyoto. The Tokugawa distribution of fiefs, status, and marriage alliances would not survive; some settlement, an imperial government or a new military hegemony, would be rebuilt.
% FOUNDING_PROBLEM: How to give a war-ending military hegemony legitimate authority without displacing an unbroken dynastic line whose ritual authority no rival could manufacture.
% FOUNDING_PROBLEM_CORROBORATION: The bakufu and its Confucian scholars attest that delegation preserved both peace and the throne; loyalist scholars and court nobles attest that the problem was resolved only by restoring the emperor; modern constitutional historians, outside the benefiting stratum, attest that the bakufu solved the coordination problem while statutorily confining the court. No one from the benefiting samurai stratum is a disinterested witness to the arrangement's necessity.
narrative_ontology:disappearance_verdict(imperial_mandate__bakufu_delegation_reading, world_rearranges).
narrative_ontology:founding_problem_status(imperial_mandate__bakufu_delegation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imperial_mandate__bakufu_delegation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imperial_mandate__bakufu_delegation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imperial_mandate__bakufu_delegation_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imperial_mandate__bakufu_delegation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(imperial_mandate__bakufu_delegation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(imperial_mandate__bakufu_delegation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptions of the arrangement's operation, independent of the tangled_rope claim; the engine decides certification, and a divergence between claim and computed type would be the measurement, not an error. Extractiveness at the interval end (0.68) reflects rice tribute plus corvÃ©e and non-rice exactions sustaining a warrior stratum of roughly six to seven percent of the population, with commercialization after 1700 raising the real burden as stipends monetized and bakufu fiscal needs grew. Suppression (0.70) rests on the statutory apparatus: sword hunts, the ban on Christianity, alternate attendance, censorship, and the 1615 court ordinances with rank-granting that set the emperor's occupation and the nobles' income. Accessibility collapse (0.60) is near-total for the court, substantial for domains, and lowest for commoners, who kept petition and flight as costly options; resistance (0.45) reflects frequent peasant uprisings and growing loyalist dissent, contained for most of the interval. The measurement series share one seven-point grid (1603, 1650, 1700, 1750, 1800, 1850, 1868), so no metric is sampled where another is missing, and the endpoint values equal the scalar base properties. The suppression series oscillates with perceived threat rather than tracking the extraction level, peaking after the Shimabara settlement and again during the Bakumatsu purges; the oscillation is documented rather than averaged because intermittent enforcement is part of how the order maintained itself. Theater rises as ceremony and ritual deference grew relative to the bakufu's actual capacity to command.
 *
 * PERSPECTIVAL GAP:
 *   From the Edo seat the arrangement is a working delegation: the shogun administers, the throne blesses, and the realm is at peace. From Kyoto the same arrangement is tutelage: income set by the bakufu, marriages and abdications approved, political contacts watched. From the village it is rice measured in bales and labor on the roads of alternate attendance. The engine should compute different seat types from the same structural data: the shogunate as an administering beneficiary, the court as a constrained legitimacy source whose suppression is real even where its prestige is genuine, the villagers as full targets. The kernel readings disagree about which seat's perspective describes the whole: the bakufu reading takes the delegation as the structure, the loyalist reading takes the court's confinement as the structure.
 *
 * DIRECTIONALITY LOGIC:
 *   The shogunate sits nearest the beneficiary pole: it receives the commission, the revenue, and the deference, and its exit is arbitrage, since it can take the legitimacy the throne confers while leaving ritual duties with the court. The samurai estate and the daimyo are declared beneficiaries, the daimyo carrying payer obligations as a secondary role because military service, public works, and alternate attendance consume much of what their domains collect. The court, villagers, townspeople, and outcast communities are declared victims: the court because its political autonomy and material provision were statutorily reduced, the others because tribute, corvÃ©e, forced loans, and status restrictions moved their product and labor to the warrior stratum. The court is the hard case, a victim in the political dimension and a beneficiary in the ritual one, and identity-locked either way; the derivation would place it near the full-target end, so the authored override for the moderate atom sets d to 0.6, closer to a symmetric relationship. The same override covers the excluded loyalists, who are privileged warriors and persecuted dissidents at once. Villagers remain near the full-target end with trapped exit, and the shogunate near the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate outlived its founding function in a measurable way: the civil-war problem was solved by the mid-seventeenth century, while the justification shifted to preserving the status order and the throne itself. The R5 mismatch check reads founding_problem_status (contested) against disappearance_verdict (world_rearranges), so the capture flag is not asserted: the parties genuinely dispute whether the throne-office problem stayed live, and the Bakumatsu outcome supports the loyalist claim that it did. What the record does show is rising extractiveness together with a rising theater ratio and an enforcement cycle whose peaks coincide with legitimacy crises, the profile of an arrangement sustained increasingly by ceremony and coercion rather than by the coordination it once supplied. The fixing-cost judgment (prohibitive) is relative to the only seat that could have dismantled the arrangement without war, the shogunate itself, whose entire position was the arrangement; outside challengers could only fix it at the price of a civil war.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    mandate_reading_location,
    'This constraint is one reading of the imperial_mandate kernel (bakufu_delegation_reading); where is the disagreement with the sibling loyalist_restoration_reading located, and what would the sibling reading change structurally?',
    'Historiographic and legal comparison: the Tokugawa statutory order (KinchÅ« narabini kuge shohatto, buke tenshÅ rank-granting) against loyalist texts and the 1868 settlement; the sibling reading would reclassify the court''s confinement as the central fact and the delegation as usurpation.',
    'Under this reading the arrangement is a hybrid order with real coordination and legitimate delegation; under the sibling reading the same data is a snare operating on the throne, and the court''s directionality moves toward full target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mandate_reading_location, conceptual, 'Kernel-reading location: delegation versus unmediated imperial exercise.').

omega_variable(
    legitimacy_governance_separability,
    'Is the throne''s legitimacy-granting function genuinely separable from governing, or does legitimacy decay when the sovereign is excluded from rule for centuries?',
    'Trace whether imperial sanction remained necessary to the bakufu to the end (it did: the Bakumatsu sought imperial edicts) while loyalist ideology grew under exclusion; compare with the Meiji outcome.',
    'If separable, the delegation reading is structurally sound and 1868 was contingent; if not, the delegation was inherently unstable and the loyalist reading describes the system''s real dynamic.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_governance_separability, empirical, 'Separability of ritual legitimacy from political power.').

omega_variable(
    court_net_position,
    'Was the imperial court a net beneficiary (security, continuity, prestige) or a net victim (political suppression, material constraint) of bakufu regulation?',
    'Compare court income against ritual obligations, against pre-1603 conditions, and against the court''s own diaries and petitions for relief.',
    'Moves the court''s directionality between symmetric and full target and decides whether it belongs in the victim list.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(court_net_position, empirical, 'Net beneficiary or victim status of the imperial court.').

omega_variable(
    samurai_stratum_heterogeneity,
    'Did the samurai stratum as a whole benefit, or did upper bannermen and daimyo capture the surplus while lower retainers bore the costs of status upkeep?',
    'Domain fiscal records on stipend levels, debt, and side employment among lower retainers compared with upper ranks.',
    'If the stratum is internally extractive, the beneficiary declaration narrows to the upper stratum and lower samurai move toward the payer set, changing per-seat classifications.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(samurai_stratum_heterogeneity, empirical, 'Internal distribution of gains within the samurai stratum.').

omega_variable(
    cs_framing_kernel_selection,
    'Is the kernel best framed as the ritual-cosmological imperial mandate or as the constitutional office of the emperor, and does the choice change the classification?',
    'Generate readings under each framing and compare: the cosmological framing makes bakufu control of the court sacrilegious and the court the essential party; the office framing makes the bakufu de facto sovereign with the court a dependent organ.',
    'Under the cosmological framing the court is more target than beneficiary; under the office framing it is more provisioned organ than victim. This story declares the mandate as a legitimacy institution, which supports the delegation reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_framing_kernel_selection, conceptual, 'Kernel framing under-determination for the CS structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imperial_mandate__bakufu_delegation_reading, 1603, 1868).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(imperial_mandate_bakufu_tr_t1603, imperial_mandate__bakufu_delegation_reading, theater_ratio, 1603, 0.2).
narrative_ontology:measurement(imperial_mandate_bakufu_tr_t1650, imperial_mandate__bakufu_delegation_reading, theater_ratio, 1650, 0.28).
narrative_ontology:measurement(imperial_mandate_bakufu_tr_t1700, imperial_mandate__bakufu_delegation_reading, theater_ratio, 1700, 0.33).
narrative_ontology:measurement(imperial_mandate_bakufu_tr_t1750, imperial_mandate__bakufu_delegation_reading, theater_ratio, 1750, 0.37).
narrative_ontology:measurement(imperial_mandate_bakufu_tr_t1800, imperial_mandate__bakufu_delegation_reading, theater_ratio, 1800, 0.4).
narrative_ontology:measurement(imperial_mandate_bakufu_tr_t1850, imperial_mandate__bakufu_delegation_reading, theater_ratio, 1850, 0.43).
narrative_ontology:measurement(imperial_mandate_bakufu_tr_t1868, imperial_mandate__bakufu_delegation_reading, theater_ratio, 1868, 0.45).

% Extraction over time
narrative_ontology:measurement(imperial_mandate_bakufu_be_t1603, imperial_mandate__bakufu_delegation_reading, base_extractiveness, 1603, 0.42).
narrative_ontology:measurement(imperial_mandate_bakufu_be_t1650, imperial_mandate__bakufu_delegation_reading, base_extractiveness, 1650, 0.52).
narrative_ontology:measurement(imperial_mandate_bakufu_be_t1700, imperial_mandate__bakufu_delegation_reading, base_extractiveness, 1700, 0.58).
narrative_ontology:measurement(imperial_mandate_bakufu_be_t1750, imperial_mandate__bakufu_delegation_reading, base_extractiveness, 1750, 0.61).
narrative_ontology:measurement(imperial_mandate_bakufu_be_t1800, imperial_mandate__bakufu_delegation_reading, base_extractiveness, 1800, 0.63).
narrative_ontology:measurement(imperial_mandate_bakufu_be_t1850, imperial_mandate__bakufu_delegation_reading, base_extractiveness, 1850, 0.66).
narrative_ontology:measurement(imperial_mandate_bakufu_be_t1868, imperial_mandate__bakufu_delegation_reading, base_extractiveness, 1868, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(imperial_mandate_bakufu_su_t1603, imperial_mandate__bakufu_delegation_reading, suppression_requirement, 1603, 0.72).
narrative_ontology:measurement(imperial_mandate_bakufu_su_t1650, imperial_mandate__bakufu_delegation_reading, suppression_requirement, 1650, 0.78).
narrative_ontology:measurement(imperial_mandate_bakufu_su_t1700, imperial_mandate__bakufu_delegation_reading, suppression_requirement, 1700, 0.7).
narrative_ontology:measurement(imperial_mandate_bakufu_su_t1750, imperial_mandate__bakufu_delegation_reading, suppression_requirement, 1750, 0.62).
narrative_ontology:measurement(imperial_mandate_bakufu_su_t1800, imperial_mandate__bakufu_delegation_reading, suppression_requirement, 1800, 0.58).
narrative_ontology:measurement(imperial_mandate_bakufu_su_t1850, imperial_mandate__bakufu_delegation_reading, suppression_requirement, 1850, 0.74).
narrative_ontology:measurement(imperial_mandate_bakufu_su_t1868, imperial_mandate__bakufu_delegation_reading, suppression_requirement, 1868, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imperial_mandate__bakufu_delegation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(imperial_mandate__bakufu_delegation_reading, imperial_mandate__loyalist_restoration_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the imperial_mandate kernel: this delegation reading and the loyalist restoration reading are two constraints emitted from the same commitment, sharing the throne's legitimacy but differing on separability of grant from governance. This story influences the sibling because the Tokugawa settlement's statutory confinement of the court is the condition the restoration reading reacts against.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(imperial_mandate__bakufu_delegation_reading, moderate, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
