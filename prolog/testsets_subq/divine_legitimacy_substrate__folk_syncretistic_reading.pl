% ============================================================================
% CONSTRAINT STORY: divine_legitimacy_substrate__folk_syncretistic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_divine_legitimacy_substrate__folk_syncretistic_reading, []).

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
 *   constraint_id: divine_legitimacy_substrate__folk_syncretistic_reading
 *   human_readable: Household and Village Ritual Practice as the Substrate of Divine Legitimacy (Folk Syncretistic Reading)
 *   domain: religious/political/economic
 *
 * SUMMARY:
 *   Household and village ritual in ancient Egypt is where divine authority
 *   is actually produced and consumed: the senior woman of the house pours
 *   water for the dead, the family welcomes whatever deity has proved
 *   effective against illness or childbirth risk, the village specialist
 *   reads the omen and serves the oracle, and the festival procession binds
 *   neighbors to a shared calendar. From this seat the great temple estates
 *   and the palace are distant elites: they claim to mediate legitimacy,
 *   periodically try to reform what the villages do, and live off the surplus
 *   the practice generates. This story is one reading of the
 *   divine_legitimacy_substrate kernel, authored as a single Îµ-invariant
 *   constraint (the standing arrangement under contest, assessed from the
 *   folk-syncretistic seat) rather than as a hedge across readings.
 *
 * KEY AGENTS:
 *   - village_households: Primary target and local administrator (moderate/constrained) â bears offerings and labor, receives protection and standing
 *   - household_cult_elders: Local agenda setter (moderate/constrained) â decides which deities enter the shrine and keeps the ancestors' names
 *   - village_lector_priests: Local ritual specialist and beneficiary (moderate/mobile) â paid in goods for effective services
 *   - temple_estate_priesthood: Institutional beneficiary (institutional/mobile) â converts popular devotion into estate surplus and rank
 *   - pharaonic_court: Distant agenda setter and beneficiary (institutional/arbitrage) â claims sole mediation and periodically attempts reform
 *   - tenant_farmers: Trapped payer (powerless/trapped) â least surplus, most to lose
 *   - foreign_resident_worshippers: Excluded seat (powerless/constrained) â supply deities to the pantheon while barred from officiating
 *   - archaeologists_of_household_religion: Analytical observer (analytical/analytical) â reconstructs the cult from objects where texts are silent
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(divine_legitimacy_substrate__folk_syncretistic_reading, 0.45).
domain_priors:suppression_score(divine_legitimacy_substrate__folk_syncretistic_reading, 0.4).
domain_priors:theater_ratio(divine_legitimacy_substrate__folk_syncretistic_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(divine_legitimacy_substrate__folk_syncretistic_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(divine_legitimacy_substrate__folk_syncretistic_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__folk_syncretistic_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(divine_legitimacy_substrate__folk_syncretistic_reading, tangled_rope).
narrative_ontology:human_readable(divine_legitimacy_substrate__folk_syncretistic_reading, "Household and Village Ritual Practice as the Substrate of Divine Legitimacy (Folk Syncretistic Reading)").
narrative_ontology:topic_domain(divine_legitimacy_substrate__folk_syncretistic_reading, "religious/political/economic").

domain_priors:requires_active_enforcement(divine_legitimacy_substrate__folk_syncretistic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(divine_legitimacy_substrate__folk_syncretistic_reading, 'e4a707f0-c243-48f1-aa40-c012a1d397c4').
narrative_ontology:cs_kernel_codification('e4a707f0-c243-48f1-aa40-c012a1d397c4', implicit).
narrative_ontology:cs_authority_grounding('e4a707f0-c243-48f1-aa40-c012a1d397c4', practice).
narrative_ontology:cs_reading_relation('e4a707f0-c243-48f1-aa40-c012a1d397c4', divine_legitimacy_substrate__amun_polytheistic_reading, influences).
narrative_ontology:cs_reading_relation('e4a707f0-c243-48f1-aa40-c012a1d397c4', divine_legitimacy_substrate__atenist_monotheistic_reading, forecloses).
narrative_ontology:cs_axiom('e4a707f0-c243-48f1-aa40-c012a1d397c4', foundational, legitimacy_constituted_by_domestic_practice).
narrative_ontology:cs_axiom_status(legitimacy_constituted_by_domestic_practice, holdable).
narrative_ontology:cs_axiom_grounding('e4a707f0-c243-48f1-aa40-c012a1d397c4', legitimacy_constituted_by_domestic_practice, conventional).
narrative_ontology:cs_axiom('e4a707f0-c243-48f1-aa40-c012a1d397c4', foundational, pragmatic_inclusion_of_effective_deities).
narrative_ontology:cs_axiom_status(pragmatic_inclusion_of_effective_deities, holdable).
narrative_ontology:cs_axiom_grounding('e4a707f0-c243-48f1-aa40-c012a1d397c4', pragmatic_inclusion_of_effective_deities, instrumental).
narrative_ontology:cs_reference_frame('e4a707f0-c243-48f1-aa40-c012a1d397c4', household_ritual_immanence).
narrative_ontology:cs_drift_state('e4a707f0-c243-48f1-aa40-c012a1d397c4', late_antique_christianization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e4a707f0-c243-48f1-aa40-c012a1d397c4', '').
narrative_ontology:cs_kernel_id(divine_legitimacy_substrate__folk_syncretistic_reading, divine_legitimacy_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__folk_syncretistic_reading, temple_estate_priesthood).
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__folk_syncretistic_reading, village_lector_priests).
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__folk_syncretistic_reading, pharaonic_court).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__folk_syncretistic_reading, village_households).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__folk_syncretistic_reading, tenant_farmers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Keep the domestic shrine, pour water and offer bread for the dead, buy amulets for childbirth and illness, and join the village processions. Offerings and festival days come out of household stores and labor. In return they get protection, healing, a claim on the ancestors, and standing among neighbors. Leaving costs burial rites and ancestors' care more than it costs any doctrine.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, village_households, payer,
    moderate, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(divine_legitimacy_substrate__folk_syncretistic_reading, village_households, agenda_setter).

% Usually the senior woman or man of the house: decides which deities are welcomed into the shrine and when, keeps ancestors' names alive, adjudicates purity among kin, and passes the objects and obligations on. Authority rests on remembered practice and inherited objects, not on any temple appointment, and can be overruled only by the household's own consensus.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, household_cult_elders, agenda_setter,
    moderate, biographical, constrained, local).

% Read the ritual texts, serve the oracle, prepare amulets, and preside at village festivals. Paid in bread, beer, linen, and copper for each service, and able to move to another village where work is available. Standing depends on reputation for effective results, not on temple rank.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, village_lector_priests, agenda_setter,
    moderate, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(divine_legitimacy_substrate__folk_syncretistic_reading, village_lector_priests, beneficiary).

% Holds the great temple estates and their granaries and inherits the offices that convert festival offerings and popular devotion into stored surplus and formal rank. Neither performs household rites nor depends on them for daily survival, yet draws legitimacy from the same practice its scribes record with indifference.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, temple_estate_priesthood, beneficiary,
    institutional, generational, mobile, national).

% Claims to be the sole mediator between the gods and Egypt and periodically tries to reform or suppress what the villages do, the Amarna episode being the extreme case. Collects legitimacy from a practice it does not perform; from the household seat it appears as a distant ceremonial authority whose writ runs thin at the hearth.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, pharaonic_court, agenda_setter,
    institutional, civilizational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(divine_legitimacy_substrate__folk_syncretistic_reading, pharaonic_court, beneficiary).

% Work estate and temple land and owe festival labor and offerings on top of rent. They have the least surplus to give the shrine and the most to lose from withholding it. Access to the gods runs through patrons' shrines and the goodwill of local specialists.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, tenant_farmers, payer,
    powerless, biographical, trapped, local).

% Honor deities brought from their homelands alongside Egyptian ones in the same household shrines, but are barred from priestly office and from the inner temple. They would say that pragmatic inclusion of foreign gods is what makes the practice work; the official order gives them no seat from which to say it.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, foreign_resident_worshippers, excluded,
    powerless, biographical, constrained, local).

% Reconstruct the household cult from domestic assemblages, amulet caches, small stelae, and magical papyri rather than from temple texts. They neither give nor receive offerings; their evidence is strongest exactly where the temple record is silent, and their inferences carry the uncertainty this story records as omegas.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__folk_syncretistic_reading, archaeologists_of_household_religion, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(divine_legitimacy_substrate__folk_syncretistic_reading, temple_estate_priesthood).
narrative_ontology:fixing_cost_class(divine_legitimacy_substrate__folk_syncretistic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the household's relations with its dead, its gods, and its neighbors: scheduling agricultural and festival time, assigning care for ancestors, resolving disputes through oracle judgments, and distributing healing and protective knowledge across a village where literacy and temple access are limited.
% TRANSFER_FUNCTION: Moves offerings (bread, beer, linen, copper), labor days, and attention from households upward to village specialists and from them to temple estates and the palace; moves protection, blessing, burial rights, and social standing downward in return.
% ABSENT_VOICES: Foreign-resident worshippers are structurally excluded from the seats that authorize what they practice, and the women who perform most household ritual are rarely recorded as its authorities; tenant farmers have a grievance and no channel. Would-be royal reformers are absent from the hearth as well. The excluded seats would contest who counts as a legitimate practitioner.
% DISAPPEARANCE_RATIONALE: If the household and village ritual substrate vanished overnight, the festival calendar, the ancestor cult, the burial economy, the oracle as a dispute mechanism, and the amulet and offering trades would all reorganize at once. Households would have to find other ways to secure the dead, heal the sick, and mark time; temple estates would lose their popular base and the palace its claim to mediate on behalf of ordinary Egyptians.
% FOUNDING_PROBLEM: Households needed protection from misfortune, illness, and death, a way to keep faith with their ancestors, and a shared calendar for a village with no literate theological apparatus.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by domestic assemblages (hearths, amulet caches, small stelae), by mortuary stelae raised by non-priestly families invoking the dead, and by magical papyri copied for household users. Temple and palace sources attest it only indirectly, through regulations aimed at restricting popular access. No source attests that the problem is dead.
narrative_ontology:disappearance_verdict(divine_legitimacy_substrate__folk_syncretistic_reading, world_rearranges).
narrative_ontology:founding_problem_status(divine_legitimacy_substrate__folk_syncretistic_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(divine_legitimacy_substrate__folk_syncretistic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(divine_legitimacy_substrate__folk_syncretistic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(divine_legitimacy_substrate__folk_syncretistic_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(divine_legitimacy_substrate__folk_syncretistic_reading_tests).
:- end_tests(divine_legitimacy_substrate__folk_syncretistic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed tangled_rope because both structural features are present in one arrangement: a genuine coordination function (shared calendar, ancestor care, oracle dispute resolution, healing knowledge) and asymmetric extraction (offerings and labor flow from households to local specialists and up to temple estates while official legitimacy is claimed by seats that do not perform the practice). Extraction is authored at 0.45: real but not overwhelming from this seat, since the household receives protection, burial rights, and standing in exchange. Suppression is 0.40: the practice is largely voluntary, but state imposition (Amarna above all), purity exclusion, and the social cost of nonparticipation are real. Theater is 0.35: most household ritual is functional, while official liturgy consuming its surplus grows more performative relative to household need. Measurements share one grid (0, 3, 8, 12, 18, 24, 30, each unit â 60 years from c. 1550 BCE to c. 250 CE): the Amarna point at t=3 spikes suppression to 0.58, the Third Intermediate point at t=12 drops it to 0.26 as the state fragments and local cults flourish, and the Ptolemaic-Roman points show extraction climbing as temple estates are taxed and absorbed. All three tracked metrics are authored at every point on the grid.
 *
 * PERSPECTIVAL GAP:
 *   From the household seat the arrangement is reciprocal service: cost in offerings and labor, return in protection and standing. From the temple estate seat it is a reservoir of popular devotion to be administered and taxed. From the palace seat it is a legitimacy source to be purified and occasionally reformed. From the tenant-farmer seat it is a demand with no matching return. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect without performing the household practice: temple_estate_priesthood (surplus and rank), village_lector_priests (goods and fees for service), pharaonic_court (legitimacy and mediation claims). Victims are village_households (offerings, labor, festival obligations) and tenant_farmers (the same demands without the surplus). Household elders act as local agenda setters rather than beneficiaries: they decide but do not collect. Foreign-resident worshippers supply deities to the pantheon while barred from the seats that authorize them, so they are excluded rather than paying or collecting.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabelings are possible and the classification resists both. Romanticizing the folk substrate as pure coordination would ignore the flows to temple and specialist seats; calling it pure extraction would ignore that the household is where the practice works and that it receives real protection and standing. Tangled rope keeps both features visible, and the beneficiary-structure omega records that the household's net position is not settled by the evidence. The temple layer itself shows a mandatrophy pattern: its founding problem (a literate, centralized cult mediating between gods and people) is largely dead for household purposes while the institution persists on accumulated estates and prestige; the mismatch between a live household problem and a persisting temple apparatus is what the R5 fields record.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This story is one reading of the divine_legitimacy_substrate kernel; what would the sibling readings change structurally?',
    'Compare against the amun_polytheistic_reading and atenist_monotheistic_reading stories compiled from the same kernel.',
    'If the priestly reading is correct, household practice is a downstream consumer of legitimacy rather than its source and the beneficiary structure inverts; if the Atenist reading is correct, multi-deity inclusion is not a legitimacy channel at all.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Kernel committer context: which reading this is and where sibling readings differ.').

omega_variable(
    beneficiary_structure_ambiguity,
    'Are household participants net beneficiaries of the ritual arrangement (protection, healing, community) or net payers (offerings, labor, festival obligations)?',
    'Household-level accounting of offerings and labor against measured outcomes (health, dispute settlement, inheritance security) from domestic assemblages and village archives.',
    'If households are net beneficiaries, the arrangement is closer to a rope with an extractive temple layer riding on it; if net payers, the substrate is snare-like extraction dressed as protection.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_structure_ambiguity, empirical, 'Whether the household seat is net beneficiary or net payer of its own cult.').

omega_variable(
    evidence_visibility_bias,
    'Is household practice really the primary locus of legitimacy, or only the best-preserved one?',
    'Compare domestic assemblages against temple archives and the relative density of priestly versus household texts.',
    'If temple sources show equal or greater popular participation, the claim that legitimacy originates domestically weakens and the priestly reading gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(evidence_visibility_bias, empirical, 'Whether the folk locus is primary or merely the most attested.').

omega_variable(
    top_down_revision_limit,
    'How resistant is the household substrate to top-down revision, given that Atenism held for roughly a generation and Roman policy eventually closed the temples?',
    'Trace household assemblages across the Amarna and Roman transitions: continuity of amulet types, shrine forms, and offering practice.',
    'If household practice also changed under imposed reform, the resistance-to-revision delta is overstated and suppression should be authored higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(top_down_revision_limit, empirical, 'How resistant household practice actually is to imposed reform.').

omega_variable(
    kernel_framing_underdetermination,
    'Is the kernel the household practice itself (practice-grounded authority) or the pharaonic mediation claim layered above it (lineage-grounded authority)?',
    'Weigh household assemblages and magical papyri (practice framing) against royal inscriptions and temple theology (lineage framing).',
    'Under the practice framing, authority_grounding is practice with no interpretive layer; under the lineage framing it is lineage with a priestly interpretation layer, and household practice is deviance rather than the substrate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_underdetermination, conceptual, 'Which framing of the kernel this reading adopts and what changes under the alternative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(divine_legitimacy_substrate__folk_syncretistic_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(divi_tr_t0, divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(divi_tr_t3, divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 3, 0.22).
narrative_ontology:measurement(divi_tr_t8, divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 8, 0.25).
narrative_ontology:measurement(divi_tr_t12, divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 12, 0.27).
narrative_ontology:measurement(divi_tr_t18, divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(divi_tr_t24, divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(divi_tr_t30, divine_legitimacy_substrate__folk_syncretistic_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(divi_be_t0, divine_legitimacy_substrate__folk_syncretistic_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(divi_be_t3, divine_legitimacy_substrate__folk_syncretistic_reading, base_extractiveness, 3, 0.33).
narrative_ontology:measurement(divi_be_t8, divine_legitimacy_substrate__folk_syncretistic_reading, base_extractiveness, 8, 0.37).
narrative_ontology:measurement(divi_be_t12, divine_legitimacy_substrate__folk_syncretistic_reading, base_extractiveness, 12, 0.35).
narrative_ontology:measurement(divi_be_t18, divine_legitimacy_substrate__folk_syncretistic_reading, base_extractiveness, 18, 0.38).
narrative_ontology:measurement(divi_be_t24, divine_legitimacy_substrate__folk_syncretistic_reading, base_extractiveness, 24, 0.41).
narrative_ontology:measurement(divi_be_t30, divine_legitimacy_substrate__folk_syncretistic_reading, base_extractiveness, 30, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(divi_su_t0, divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(divi_su_t3, divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 3, 0.58).
narrative_ontology:measurement(divi_su_t8, divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 8, 0.36).
narrative_ontology:measurement(divi_su_t12, divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 12, 0.26).
narrative_ontology:measurement(divi_su_t18, divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 18, 0.33).
narrative_ontology:measurement(divi_su_t24, divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 24, 0.37).
narrative_ontology:measurement(divi_su_t30, divine_legitimacy_substrate__folk_syncretistic_reading, suppression_requirement, 30, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(divine_legitimacy_substrate__folk_syncretistic_reading, identity_coordination).
narrative_ontology:affects_constraint(divine_legitimacy_substrate__folk_syncretistic_reading, divine_legitimacy_substrate__amun_polytheistic_reading).
narrative_ontology:affects_constraint(divine_legitimacy_substrate__folk_syncretistic_reading, divine_legitimacy_substrate__atenist_monotheistic_reading).

% DUAL FORMULATION NOTE:
% The divine_legitimacy_substrate kernel decomposes into three readings sharing a referent (how divine authority is produced and distributed in Egypt) but differing in where they locate the producing seat: household practice (this story), priestly interpretation, and pharaonic revelation. Each reading assesses the standing arrangement by its own lights, so their Îµ values differ by construction.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
