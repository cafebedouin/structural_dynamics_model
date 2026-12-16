% ============================================================================
% CONSTRAINT STORY: divine_legitimacy_substrate__amun_polytheistic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_divine_legitimacy_substrate__amun_polytheistic_reading, []).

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
 *   constraint_id: divine_legitimacy_substrate__amun_polytheistic_reading
 *   human_readable: Amun-Ra Temple Mediation of Divine Legitimacy
 *   domain: religion/political-economy/ancient-history
 *
 * SUMMARY:
 *   From the New Kingdom to the late Ptolemaic period, the temple of Amun at
 *   Thebes, with Karnak at its center, mediated the legitimacy of Egyptian
 *   kingship. The cosmos was a polity of gods with Amun-Ra as the hidden
 *   chief; the king was the god's son, and access to the god ran through a
 *   hereditary priesthood that performed the daily offering, carried the
 *   oracle, administered vast estates, and trained the scribes who ran the
 *   state. The interval covers 30 half-century units, c. 1550 BCE to c. 50
 *   BCE: the imperial endowment of the New Kingdom, a mid-interval royal
 *   centralization that temporarily displaced the Theban establishment, the
 *   restoration and the rise of the high priests as regional rulers in the
 *   Third Intermediate Period, the Kushite re-centering, the Saite and
 *   Persian reorganizations, and the Ptolemaic supervision of the temples.
 *   The constraint is authored as one reading of a contested kernel, with its
 *   own extraction value, its own beneficiary and victim structure, and its
 *   own claimed type.
 *
 * KEY AGENTS:
 *   - karnak_high_priesthood: primary agenda-setter and beneficiary (institutional/constrained) â administers the interpretation and collects the surplus
 *   - karnak_temple_estates: beneficiary (organized/constrained) â institutional holder of land, herds, workshops, and tenants
 *   - pharaonic_office: mixed beneficiary and payer (powerful/constrained) â receives legitimacy, pays endowments, is validated by the priests
 *   - theban_elite: beneficiary (organized/mobile) â careers and status run through the temple apparatus
 *   - cultivator_tenants: primary target (powerless/trapped) â tithe, tenancy, corvÃ©e
 *   - corvee_laborers: primary target (powerless/trapped) â monumental labor
 *   - lower_priestly_ranks: target (moderate/constrained) â ritual labor with subordinate shares
 *   - household_cult_practitioners: excluded (powerless/constrained) â domestic religion without theological voice
 *   - regional_cult_priesthoods: junior partner (organized/constrained) â shares the pantheon but cedes precedence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(divine_legitimacy_substrate__amun_polytheistic_reading, 0.55).
domain_priors:suppression_score(divine_legitimacy_substrate__amun_polytheistic_reading, 0.42).
domain_priors:theater_ratio(divine_legitimacy_substrate__amun_polytheistic_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(divine_legitimacy_substrate__amun_polytheistic_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(divine_legitimacy_substrate__amun_polytheistic_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__amun_polytheistic_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(divine_legitimacy_substrate__amun_polytheistic_reading, tangled_rope).
narrative_ontology:human_readable(divine_legitimacy_substrate__amun_polytheistic_reading, "Amun-Ra Temple Mediation of Divine Legitimacy").
narrative_ontology:topic_domain(divine_legitimacy_substrate__amun_polytheistic_reading, "religion/political-economy/ancient-history").

domain_priors:requires_active_enforcement(divine_legitimacy_substrate__amun_polytheistic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(divine_legitimacy_substrate__amun_polytheistic_reading, '2864b6a6-bd81-4e89-9883-9c81cdacafbb').
narrative_ontology:cs_kernel_codification('2864b6a6-bd81-4e89-9883-9c81cdacafbb', distributed).
narrative_ontology:cs_authority_grounding('2864b6a6-bd81-4e89-9883-9c81cdacafbb', lineage).
narrative_ontology:cs_interpretation_layer_present('2864b6a6-bd81-4e89-9883-9c81cdacafbb').
narrative_ontology:cs_reading_relation('2864b6a6-bd81-4e89-9883-9c81cdacafbb', divine_legitimacy_substrate__atenist_monotheistic_reading, forecloses).
narrative_ontology:cs_reading_relation('2864b6a6-bd81-4e89-9883-9c81cdacafbb', divine_legitimacy_substrate__folk_syncretistic_reading, coexists_with).
narrative_ontology:cs_axiom('2864b6a6-bd81-4e89-9883-9c81cdacafbb', foundational, amun_ra_encompasses_all_deities).
narrative_ontology:cs_axiom_status(amun_ra_encompasses_all_deities, holdable).
narrative_ontology:cs_axiom_grounding('2864b6a6-bd81-4e89-9883-9c81cdacafbb', amun_ra_encompasses_all_deities, theological).
narrative_ontology:cs_axiom('2864b6a6-bd81-4e89-9883-9c81cdacafbb', foundational, priestly_college_mediates_divine_will).
narrative_ontology:cs_axiom_status(priestly_college_mediates_divine_will, holdable).
narrative_ontology:cs_axiom_grounding('2864b6a6-bd81-4e89-9883-9c81cdacafbb', priestly_college_mediates_divine_will, conventional).
narrative_ontology:cs_axiom('2864b6a6-bd81-4e89-9883-9c81cdacafbb', secondary, pharaonic_legitimacy_requires_temple_validation).
narrative_ontology:cs_axiom_status(pharaonic_legitimacy_requires_temple_validation, holdable).
narrative_ontology:cs_axiom_grounding('2864b6a6-bd81-4e89-9883-9c81cdacafbb', pharaonic_legitimacy_requires_temple_validation, conventional).
narrative_ontology:cs_reference_frame('2864b6a6-bd81-4e89-9883-9c81cdacafbb', temple_mediated_cosmic_order).
narrative_ontology:cs_drift_state('2864b6a6-bd81-4e89-9883-9c81cdacafbb', late_ptolemaic_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2864b6a6-bd81-4e89-9883-9c81cdacafbb', '').
narrative_ontology:cs_kernel_id(divine_legitimacy_substrate__amun_polytheistic_reading, divine_legitimacy_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__amun_polytheistic_reading, karnak_high_priesthood).
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__amun_polytheistic_reading, karnak_temple_estates).
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__amun_polytheistic_reading, theban_elite).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__amun_polytheistic_reading, cultivator_tenants).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__amun_polytheistic_reading, corvee_laborers).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__amun_polytheistic_reading, lower_priestly_ranks).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__amun_polytheistic_reading, pharaonic_office).
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__amun_polytheistic_reading, regional_cult_priesthoods).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__amun_polytheistic_reading, pharaonic_office).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__amun_polytheistic_reading, regional_cult_priesthoods).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the senior offices of the Amun cult at Karnak: the daily offering to the god, custody of the oracle, control of the temple granaries and workshops, and appointment of subordinate clergy. The office is hereditary in practice, and by the Third Intermediate Period its holder rules Upper Egypt outright, though kings still appoint and depose high priests when they can. Leaving means renouncing a lineage identity, a landed estate, and a place in the only institution that can make a king legitimate.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, karnak_high_priesthood, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(divine_legitimacy_substrate__amun_polytheistic_reading, karnak_high_priesthood, beneficiary).

% The land, herds, granaries, workshops, ships, and tenant labor attached to the temple. They receive royal endowments, tithes, and offerings, and hold exemptions from much royal taxation; their wealth depends on the continued flow of gifts and on the crown's need for legitimation. An institution rather than a person, it cannot exit; it can only be endowed, taxed, or confiscated.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, karnak_temple_estates, beneficiary,
    organized, generational, constrained, regional).

% The king is theologically the son of Amun and receives legitimacy through the temple's ritual, entering the sanctuary for purification at festivals. He also endows the temple with land, gold, and labor, appoints high priests, and can be refused the oracle. In the later periods the title is held by Kushite, Persian, and Macedonian rulers who must perform the Egyptian role while ruling from elsewhere.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, pharaonic_office, beneficiary,
    powerful, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(divine_legitimacy_substrate__amun_polytheistic_reading, pharaonic_office, payer).

% Courtiers, stewards, scribes, and military officers whose careers run through the temple's administration and festival economy. They receive grain, offices, and status from the temple and can shift allegiance among temples and capitals more easily than priests, who are tied to a lineage and a cult; their mobility is what makes them useful to both the crown and the priesthood.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, theban_elite, beneficiary,
    organized, biographical, mobile, regional).

% Farm the temple's fields on hereditary tenancy, owe a share of the harvest as tithe, and owe labor on canals, granaries, and processions. They receive festival bread and beer and the god's judicial protection through the oracle, and they bury their dead in the temple's necropolis. Leaving means abandoning kin, burial rights, and any claim on the temple's stores; the surrounding land is largely held by temples or crown.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, cultivator_tenants, payer,
    powerless, biographical, trapped, local).

% Conscripted for quarrying, hauling, canal work, and the construction of pylons and obelisks. They receive rations and festival feasts and bear the physical cost of the temple's monumental presentation of the god's order. They have no voice in the theology that assigns their labor.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, corvee_laborers, payer,
    powerless, immediate, trapped, local).

% wab priests, lector priests, gatekeepers, and temple scribes who perform the ritual in rotation and receive a share of the offerings. They are literate specialists but subordinate to the high offices; their income rises and falls with the temple's prosperity, and their office depends on heredity and purity rules that make exit costly.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, lower_priestly_ranks, payer,
    moderate, biographical, constrained, regional).

% Women and men who keep domestic shrines to Bes, Taweret, Hathor, and the ancestors, wear amulets, and petition the god at festival processions. They participate in the religion but not in the theological council that defines it; their practice is tolerated, sometimes appropriated by the temple, and never authoritative. They would have something to say about the cost of mediation, but they are not in the room where the canon is made.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, household_cult_practitioners, excluded,
    powerless, biographical, constrained, local).

% Priests of Ptah at Memphis, Re at Heliopolis, Osiris at Abydos, and Khnum at Elephantine. Their gods are honored and often identified with Amun, and they share in the state's festival economy; they also cede precedence and revenue to Karnak and must accept Amun's supremacy in the theological synthesis. They are junior partners in a hierarchy rather than outsiders, and they can capitalize on the plurality of the pantheon when the capital moves.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__amun_polytheistic_reading, regional_cult_priesthoods, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(divine_legitimacy_substrate__amun_polytheistic_reading, regional_cult_priesthoods, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(divine_legitimacy_substrate__amun_polytheistic_reading, karnak_high_priesthood).
narrative_ontology:fixing_cost_class(divine_legitimacy_substrate__amun_polytheistic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes a shared cosmic order, calendar, and ritual cycle across a politically fragmented river valley: festivals, oracles, and processions synchronize villages and the state; temple schools train scribes and administrators; the offering cult provides a public calendar and a judicial forum.
% TRANSFER_FUNCTION: Moves grain, cattle, gold, land, and corvÃ©e labor from cultivators, the crown, and conquered territories into the temple estates, and returns legitimacy, festival redistribution, judicial oracles, calendrical order, and scribal training to the king and the population.
% ABSENT_VOICES: Household practitioners, especially women's domestic cults and ancestor shrines, and the lower ritual ranks who do the temple's labor, have no seat in the theological council that defines Amun's supremacy. They would object that the temple's mediation monopolizes access to the divine when cheaper local ritual already answers most of daily need. They appear here as excluded, not as parties.
% DISAPPEARANCE_RATIONALE: Temple estates were among the largest landholders and employers; the calendar, courts, scribal schools, and royal legitimacy all ran through priestly mediation. If the Amun interpretive system vanished overnight, the Egyptian state would need another legitimacy substrate and another administrative apparatus within a generation, as the mid-interval royal centralization and the post-restoration settlements both attest.
% FOUNDING_PROBLEM: How to make a dispersed agricultural polity legible, legitimate, and administratively coherent under a single cosmic order when political power is intermittent and the divine is encountered in many local forms.
% FOUNDING_PROBLEM_CORROBORATION: The temple's own endowment stelae and benefaction inscriptions attest the problem from the beneficiary seat. From outside the benefiting parties: the Restoration Stela of Tutankhamun describes disorder as the consequence of neglecting Amun; Herodotus and later Greek observers describe the temple's economic role; and modern Egyptological analysis of administrative papyri (for example the Wilbour Papyrus) documents the scale of temple landholding and taxation. The priests' claim that the problem is eternal is corroborated only by themselves; the historical record corroborates the problem, not its eternality.
narrative_ontology:disappearance_verdict(divine_legitimacy_substrate__amun_polytheistic_reading, world_rearranges).
narrative_ontology:founding_problem_status(divine_legitimacy_substrate__amun_polytheistic_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(divine_legitimacy_substrate__amun_polytheistic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(divine_legitimacy_substrate__amun_polytheistic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(divine_legitimacy_substrate__amun_polytheistic_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(divine_legitimacy_substrate__amun_polytheistic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(divine_legitimacy_substrate__amun_polytheistic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(divine_legitimacy_substrate__amun_polytheistic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.55: the temple took a substantial share of the agricultural surplus through tithes, tenancy, and exemptions, but it also stored grain, ran the calendar, trained administrators, and adjudicated disputes through the oracle. Suppression is 0.42: the system was absorptive rather than punitive toward most local cults, but it depended on hereditary purity rules, temple control of literacy, and periodic state enforcement. Theater is 0.40: the daily offering cult was elaborately performed before a closed sanctuary, yet the ritual anchored real redistribution and real administration. Accessibility collapse is 0.50 because alternative ritual options existed (household shrines, other temples, amulets) even though alternative legitimacy was hard to construct. Resistance is 0.55: royal centralization, regional particularism, and late-period revolt all pressed against the Theban hierarchy. The measurement series run on one shared grid of eight time points; the dip at t=4 records the mid-interval royal centralization, and the peak at t=12 the high priests' political consolidation.
 *
 * PERSPECTIVAL GAP:
 *   From the high-priesthood seat the arrangement looks like stewardship of a cosmic order that feeds a nation; from the tenant cultivator's seat it looks like a tithe and a corvÃ©e with a festival attached; from the pharaoh's seat it looks like legitimacy that cannot be taken without the priests' consent. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The high priesthood and the temple estates are structural beneficiaries: they collect offerings, land revenue, and tax exemptions and they administer the rules that generate them. Cultivators, corvÃ©e laborers, and the lower priestly ranks are targets: they deliver grain and labor, and their exit is bounded by hereditary tenure, ritual purity, and the absence of alternative land. The pharaonic office is deliberately left out of both base arrays: it receives legitimacy and pays endowments, so its directionality is mixed rather than one-sided, and an override keyed to its power atom would misstate the other seats at that atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The interpretive function did not obviously atrophy within the interval: the temple remained the administrator of calendar, law, and literacy through the Ptolemaic period, and the priests continued to negotiate with foreign kings. The extraction, however, was captured increasingly by a hereditary hierarchy whose offices became heritable and whose estates were tax-exempt; this is the asymmetry the tangled_rope claim records. Whether the late temple is a degraded institution is an open question, not authored here: the theater ratio rises modestly but does not approach a piton profile.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the divine legitimacy substrate actually located?',
    'Compare the readings'' authority_grounding, interpretation_layer_present, and beneficiary sets: this reading locates legitimacy in a distributed priestly interpretive body with temple estates as beneficiaries; the Atenist reading locates it in direct pharaonic revelation with the crown as beneficiary; the folk reading locates it in household ritual access with domestic practitioners as agents.',
    'If the disagreement is located in the authority seat rather than in the number of deities, the kernel''s contested element is interpretive authority and the deity-count framing is a surface description.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the sibling readings structurally diverge.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if this story were authored as a sibling reading instead?',
    'Re-author the same interval under the Atenist reading: the interpretation layer disappears, the beneficiary set collapses to the crown, the temple estates become payers, and accessibility collapse rises because the cult is centralized. Under the folk reading: beneficiaries become household practitioners, the temple estates are bypassed rather than abolished, and resistance falls because multiple deities are used pragmatically.',
    'The readings share the kernel (divine legitimacy grounds kingship) but not the authority seat, the beneficiary set, or the extraction value; they are separate constraints, not one constraint viewed from three angles.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta of the sibling readings.').

omega_variable(
    temple_surplus_coordination_or_rent,
    'Is the temple surplus the price of genuine coordination (calendar, literacy, redistribution, famine insurance, judicial mediation) or rent captured by the priestly hierarchy?',
    'Administrative and economic analysis of temple accounts against the services delivered; comparison of temple and state provisioning during famine and of the share of surplus consumed by ritual display versus storage and redistribution.',
    'If mostly coordination, the constraint approaches rope with low excess extraction; if mostly rent, the tangled_rope claim is conservative and the extraction is closer to a snare. The authored metrics place it in between.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(temple_surplus_coordination_or_rent, empirical, 'Whether the temple surplus pays for coordination or captures rent.').

omega_variable(
    amun_supremacy_theology_or_politics,
    'Is Amun-Ra''s supremacy a theological convergence of Egyptian cosmology or a political imposition by Theban power?',
    'Trace the historical sequence: Amun''s rise with the Theban dynasties, the Amun-Re synthesis, the Amun-Re-Ptah triad, and the Kushite re-centering. Theological convergence predicts continuity of synthesis across capitals; political imposition predicts that supremacy follows military fortunes.',
    'If political, the accommodation of regional variation is a cover for subordination and the beneficiary set should include the Theban state; if theological, regional cults are genuine participants and the extraction from them is minimal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amun_supremacy_theology_or_politics, conceptual, 'Whether Amun''s supremacy is theological or political.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(divine_legitimacy_substrate__amun_polytheistic_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(divi_tr_t0, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(divi_tr_t4, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 4, 0.3).
narrative_ontology:measurement(divi_tr_t8, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 8, 0.34).
narrative_ontology:measurement(divi_tr_t12, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement(divi_tr_t16, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 16, 0.36).
narrative_ontology:measurement(divi_tr_t20, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 20, 0.4).
narrative_ontology:measurement(divi_tr_t24, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(divi_tr_t30, divine_legitimacy_substrate__amun_polytheistic_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(divi_be_t0, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(divi_be_t4, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 4, 0.26).
narrative_ontology:measurement(divi_be_t8, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 8, 0.58).
narrative_ontology:measurement(divi_be_t12, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 12, 0.64).
narrative_ontology:measurement(divi_be_t16, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 16, 0.58).
narrative_ontology:measurement(divi_be_t20, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(divi_be_t24, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(divi_be_t30, divine_legitimacy_substrate__amun_polytheistic_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(divi_su_t0, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(divi_su_t4, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 4, 0.25).
narrative_ontology:measurement(divi_su_t8, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 8, 0.48).
narrative_ontology:measurement(divi_su_t12, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(divi_su_t16, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 16, 0.4).
narrative_ontology:measurement(divi_su_t20, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 20, 0.42).
narrative_ontology:measurement(divi_su_t24, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(divi_su_t30, divine_legitimacy_substrate__amun_polytheistic_reading, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(divine_legitimacy_substrate__amun_polytheistic_reading, identity_coordination).
narrative_ontology:affects_constraint(divine_legitimacy_substrate__amun_polytheistic_reading, divine_legitimacy_substrate__atenist_monotheistic_reading).
narrative_ontology:affects_constraint(divine_legitimacy_substrate__amun_polytheistic_reading, divine_legitimacy_substrate__folk_syncretistic_reading).

% DUAL FORMULATION NOTE:
% The divine legitimacy substrate decomposes into three readings that share a kernel but not a structure. This reading (Amun polytheistic) has distributed interpretive authority, temple estates as beneficiaries, and an inclusive pantheon; the Atenist reading concentrates authority in the crown with an exclusive deity; the folk reading locates authority in household practice. They are linked as a constraint family because changes in one (for example the Atenist centralization) directly alter the others' operating conditions, but each carries its own extraction value and its own beneficiary/victim structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
