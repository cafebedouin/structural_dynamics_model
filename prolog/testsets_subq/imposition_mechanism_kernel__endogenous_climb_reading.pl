% ============================================================================
% CONSTRAINT STORY: imposition_mechanism_kernel__endogenous_climb_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imposition_mechanism_kernel__endogenous_climb_reading, []).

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
 *   constraint_id: imposition_mechanism_kernel__endogenous_climb_reading
 *   human_readable: Endogenous Climb: Popular Acceptance Preceding Imperial Mandate (Roman Christianization)
 *   domain: historical_sociology/state_formation/cultural_authority
 *
 * SUMMARY:
 *   This story is one reading of the imposition-mechanism kernel, grounded in
 *   the Christianization of the Roman world between the mid-third century and
 *   the mid-fifth. On the endogenous-climb reading the Christian norm became
 *   authoritative because it was adopted first by ordinary households, then
 *   by the senatorial and equestrian elites, and only then by the imperial
 *   office: Constantine's toleration in 313, Theodosius's establishment of
 *   Nicene Christianity in 380, and the bans on sacrifice and temple property
 *   in 391-2 ratified a social fact the church had already made. The rival
 *   readings of the same kernel hold that the mandate was the cause and the
 *   acceptance the effect (exogenous override), or that legitimacy moved
 *   through the emperor's symbolic example combined with institutional
 *   incentives (hybrid legitimation). The metrics here describe the
 *   arrangement as this reading sees it: a genuine coordination structure of
 *   welfare, arbitration, and shared moral vocabulary, carrying a real but
 *   late and uneven extraction, with the suppression ratchet after 380
 *   recorded honestly rather than explained away.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imposition_mechanism_kernel__endogenous_climb_reading, 0.45).
domain_priors:suppression_score(imposition_mechanism_kernel__endogenous_climb_reading, 0.4).
domain_priors:theater_ratio(imposition_mechanism_kernel__endogenous_climb_reading, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imposition_mechanism_kernel__endogenous_climb_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imposition_mechanism_kernel__endogenous_climb_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__endogenous_climb_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imposition_mechanism_kernel__endogenous_climb_reading, tangled_rope).
narrative_ontology:human_readable(imposition_mechanism_kernel__endogenous_climb_reading, "Endogenous Climb: Popular Acceptance Preceding Imperial Mandate (Roman Christianization)").
narrative_ontology:topic_domain(imposition_mechanism_kernel__endogenous_climb_reading, "historical_sociology/state_formation/cultural_authority").

domain_priors:requires_active_enforcement(imposition_mechanism_kernel__endogenous_climb_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imposition_mechanism_kernel__endogenous_climb_reading, '5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a').
narrative_ontology:cs_kernel_codification('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', fixed_text).
narrative_ontology:cs_authority_grounding('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', lineage).
narrative_ontology:cs_interpretation_layer_present('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a').
narrative_ontology:cs_reading_relation('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', imposition_mechanism_kernel__exogenous_override_reading, coexists_with).
narrative_ontology:cs_reading_relation('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', imposition_mechanism_kernel__hybrid_legitimation_reading, influences).
narrative_ontology:cs_axiom('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', foundational, popular_acceptance_precedes_mandate).
narrative_ontology:cs_axiom_status(popular_acceptance_precedes_mandate, holdable).
narrative_ontology:cs_axiom_grounding('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', popular_acceptance_precedes_mandate, empirically_contingent).
narrative_ontology:cs_axiom('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', secondary, reception_by_the_faithful_validates_doctrine).
narrative_ontology:cs_axiom_status(reception_by_the_faithful_validates_doctrine, holdable).
narrative_ontology:cs_axiom_grounding('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', reception_by_the_faithful_validates_doctrine, conventional).
narrative_ontology:cs_reference_frame('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', voluntary_affiliation_baseline).
narrative_ontology:cs_drift_state('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', post_theodosian_establishment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5d550fd1-b7b4-40a6-aeed-3f0928ea0f3a', '').
narrative_ontology:cs_kernel_id(imposition_mechanism_kernel__endogenous_climb_reading, imposition_mechanism_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imposition_mechanism_kernel__endogenous_climb_reading, christian_congregations).
narrative_ontology:constraint_beneficiary(imposition_mechanism_kernel__endogenous_climb_reading, episcopal_network).
narrative_ontology:constraint_beneficiary(imposition_mechanism_kernel__endogenous_climb_reading, christian_imperial_court).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__endogenous_climb_reading, senatorial_pagan_aristocracy).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__endogenous_climb_reading, rural_pagan_populations).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__endogenous_climb_reading, donatist_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__endogenous_climb_reading, christian_congregations).
narrative_ontology:constraint_vindicates(imposition_mechanism_kernel__endogenous_climb_reading, custom_obtains_force_of_law).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The base of the movement: urban house churches and rural assemblies that pooled offerings, buried their dead together, cared for the sick and the poor, and in the earlier period had a large hand in choosing their own clergy. After the imperial turn they gained legal standing and subsidies, but they still funded the clergy and the church buildings out of their own gifts, and they lived through the doctrinal purges in which neighbors and teachers were expelled.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, christian_congregations, beneficiary,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(imposition_mechanism_kernel__endogenous_climb_reading, christian_congregations, payer).

% Bishops and their clergy, who administered the congregations, arbitrated disputes in their own courts, dispensed charity, and after 313 received imperial revenues, judicial jurisdiction, and the property of closed temples. They wrote the creeds and canons, sat in the councils, and set the terms on which membership was granted or refused. Their office rested in principle on apostolic succession and the acclamation of the local community, and increasingly in practice on imperial appointment.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, episcopal_network, agenda_setter,
    organized, generational, constrained, continental).

% The emperors and their chanceries from Constantine to Theodosius II, who issued toleration, then establishment, then bans on sacrifice and on temple property. They convened councils, exiled bishops, and paid the church from the treasury. They drew sacral legitimacy from a unified Christian empire and also found themselves arbitrating doctrinal quarrels they had not chosen and could not settle.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, christian_imperial_court, agenda_setter,
    institutional, civilizational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(imposition_mechanism_kernel__endogenous_climb_reading, christian_imperial_court, beneficiary).

% The old senatorial houses that held the priesthoods, funded the temples and public games, and filled the magistracies. They lost the altar of Victory from the senate house, the temple revenues, and eventually the right to perform their rites; their petitions for toleration were answered with silence or with removal from office. Some converted to keep their careers, others kept their beliefs quietly and passed them to a later generation of poets and antiquarians.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, senatorial_pagan_aristocracy, payer,
    powerful, generational, constrained, national).

% The peasants of the countryside, who were the last to be brought into the church and who met the final coercive phase: shrines pulled down by monks and officials, rents and obligations tied to baptism, and local instruction enforced by landlords and clergy. Many were Christians in name while still visiting springs and shrines, which the sermons of the period complain about at length.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, rural_pagan_populations, payer,
    powerless, biographical, trapped, regional).

% The North African congregations that refused communion with clergy who had handed over scriptures during the persecutions. They were the majority in parts of Numidia and were met with imperial edicts, confiscations, and armed intervention between 405 and 411, in the same decades that pagan cults were being outlawed.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, donatist_communities, payer,
    moderate, biographical, trapped, regional).

% Women were a large share of the early Christian base and did most of the charitable work, and widows and deaconesses held recognized roles; none of them sat in the councils that defined orthodoxy or in the episcopate that owned the property, and their official roles narrowed as the hierarchy formalized.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, women_in_congregations, excluded,
    powerless, biographical, constrained, local).

% Scholars who reconstruct the period from the Theodosian Code, archaeology, inscriptions, prosopography, and the church historians. They disagree about the Christian share of the population in 300, about whether the imperial turn caused or ratified the growth, and about how much of the countryside ever converted in belief. They neither receive from nor bear the costs of the arrangement; they analyze it.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__endogenous_climb_reading, late_antique_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imposition_mechanism_kernel__endogenous_climb_reading, episcopal_network).
narrative_ontology:fixing_cost_class(imposition_mechanism_kernel__endogenous_climb_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates and maintains a trans-local moral community across a heterogeneous empire: poor relief and burial that insured households against catastrophic risk, a shared calendar and ethical vocabulary, and episcopal arbitration that settled disputes without recourse to courts or arms.
% TRANSFER_FUNCTION: Moves land, temple revenues, and judicial jurisdiction from municipal priesthoods and the senatorial aristocracy to the episcopal network; moves the offerings and labor of ordinary congregations to the clergy and the church fabric; moves legitimacy from the emperors' military claim to a sacral office that bishops could confer or withhold.
% ABSENT_VOICES: Rural pagan populations, who were brought in last and largely by pressure, and Donatist congregations, who were coerced by the same edicts that outlawed sacrifice, have no seat at the councils that defined orthodoxy. Women, a large share of the base, are also absent from the episcopate that made the rules.
% DISAPPEARANCE_RATIONALE: On this reading's own account the belief would survive, since it outlived the western empire, but the bishoprics, the property, the episcopal courts, and the imperial subsidies would vanish overnight, and with them the administrative skeleton of the late antique Mediterranean. What rearranges is the institutional carapace, not the norm.
% FOUNDING_PROBLEM: How to hold together a vast, religiously fragmented society after the third-century crisis, when the old civic cults no longer commanded belief or funded themselves, and when the imperial office needed a moral vocabulary that soldiers alone could not supply.
% FOUNDING_PROBLEM_CORROBORATION: The imperial court and the episcopal network attest the problem is live, since they legislated and theologized it. From outside the benefiting set: Symmachus and the pagan senatorial petitions attest that the settlement was already an instrument of imperial favor; Donatist clergy attest that the claimed unity was not delivered; late antique archaeology and prosopography attest the growth curve independently of either party's account.
narrative_ontology:disappearance_verdict(imposition_mechanism_kernel__endogenous_climb_reading, world_rearranges).
narrative_ontology:founding_problem_status(imposition_mechanism_kernel__endogenous_climb_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imposition_mechanism_kernel__endogenous_climb_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imposition_mechanism_kernel__endogenous_climb_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imposition_mechanism_kernel__endogenous_climb_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imposition_mechanism_kernel__endogenous_climb_reading_tests).
:- end_tests(imposition_mechanism_kernel__endogenous_climb_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.45 and not lower because the arrangement became materially substantial: temple property, imperial subsidies, judicial jurisdiction, and tithe-like offerings all flowed to the episcopal network by 450. It is not authored higher because on this reading the norm's persistence did not depend on that flow, and the church's survival after the western empire's collapse is the strongest single piece of evidence that consent, not coercion, carried it. Suppression sits at 0.40 with a sharp ratchet in the temporal series (0.10 at 313, 0.30 at 380, 0.38 at 391, 0.40 at 450): the coercion against cult was real and concentrated in the last two decades of the fourth century, but it came after the demographic climb and it pressed on a population that was already largely Christian in the cities. Theater ratio stays low at 0.20 because the church's functions were real and continuously exercised. Accessibility collapse at 0.50 is middling: alternatives closed for the senatorial cults and for dissenting Christian communities, while the church itself remained internally plural. Resistance at 0.40 is the pagan petitions, the Donatist stand to 411, and the rural persistence the sermons complain about. The claimed type is tangled rope because both halves are true: the coordination function is genuine and the extraction is asymmetric and enforced. All three metric series share one time grid so each is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the episcopal seat the arrangement is a hard-won institution of charity, learning, and order, sustained by donation and by imperial favor it did not seek. From the rural pagan seat it is a tax collector with a cross: the temple that funded the local festival is gone, the landlord expects baptism, and the monks arrive with the magistrate. From the imperial court's seat it is a legitimacy technology that also created an unmanageable rival jurisdiction. The engine computes these divergences from roles, power, and exit options rather than from the prose: bishops and congregations sit on the beneficiary side, rural pagans are trapped on the paying side, and the senatorial aristocracy sits in between, powerful but paying after 382.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (christian_congregations, episcopal_network, christian_imperial_court) derive low d: the arrangement subsidizes their standing, income, and social world. Victims (senatorial_pagan_aristocracy, rural_pagan_populations, donatist_communities) derive high d: the same arrangement costs them their cult, revenues, offices, or communion, and their exit options (constrained for the senators, trapped for the rural and Donatist populations) hold them on the target side. The senatorial aristocracy is the interesting middle: powerful and in principle mobile enough to convert and keep their careers, which many did, so their d sits nearer the symmetric point than the rural pagans' d. No overrides are authored because beneficiary/victim declarations plus exit options already separate these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the arrangement is coordination that carries extraction or extraction dressed as coordination. Call it pure coordination and the temple confiscations, the Donatist coercion, and the episcopal property regime vanish from the account. Call it pure extraction and the poor relief, arbitration, and voluntary adhesion vanish, which the demographic record will not support: a movement that grew from a small minority to a substantial share of the population before it held any state power was doing something for its members. The tangled-rope claim keeps both. The founding problem is marked contested rather than live or dead because the parties disagree about whether the problem the arrangement was built for still exists: the church says yes (the problem is sin and disunity), while historians mostly say the imperial problem died with the empire and the institution outlived it. That mismatch is the signal, not a defect.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of imposition_mechanism_kernel: is the disagreement with the sibling readings located in the causal ordering (acceptance before mandate) or in the weight of coercion after the mandate?',
    'Compare the demographic and epigraphic record for 250-380 with the legislative record for 380-450: if the Christian share was already a majority or a large plurality before the mandates, the ordering claim is supported; if not, the mandate did the work.',
    'If the mandate did the work, this reading collapses toward the exogenous_override_reading and the arrangement''s extractiveness rises toward the snare range; if the ordering holds, the post-380 coercion is an accretion rather than the mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel contest is located: causal ordering versus coercive weight.').

omega_variable(
    coercion_versus_ratification,
    'Was the post-380 legislation against pagan cults load-bearing for the norm''s persistence, or did it ratify a change already decided in the society?',
    'Compare regions with heavy and light enforcement before 410, and trace practice after the western empire''s collapse, when imperial coercion ended but the church persisted.',
    'Load-bearing coercion would make the rural seat extractive in the snare range and raise suppression toward the exogenous reading''s values; ratification would keep this reading''s lower-suppression profile.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_versus_ratification, empirical, 'Whether late antique coercion was causal or ratificatory.').

omega_variable(
    demographic_growth_baseline,
    'What share of the Roman population was Christian by 300 and by 350?',
    'Exponential growth models of the kind Stark proposes (roughly ten percent by 300, half by 350) against Bayesian critiques of such models and against the material record of church buildings, inscriptions, cemetery counts, and papyri.',
    'A small pre-Constantinian share shifts the reading toward exogenous override and raises extractiveness; a large one shifts it toward the hybrid or endogenous readings and lowers it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(demographic_growth_baseline, empirical, 'The demographic baseline on which the climb reading rests.').

omega_variable(
    sincerity_of_elite_conversion,
    'Did the senatorial conversions after 380 represent belief, career calculation, or both?',
    'Prosopography of office-holding by religion read against the correspondence of the converts themselves.',
    'If conversion tracked office, the imperial court is the true agenda setter and the directionality of senatorial converts moves toward the beneficiary end; if it tracked conviction, the climb extends into the elite.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sincerity_of_elite_conversion, conceptual, 'Whether elite conversion is evidence of climb or of mandate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imposition_mechanism_kernel__endogenous_climb_reading, 250, 450).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(impo_tr_t250, imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 250, 0.08).
narrative_ontology:measurement(impo_tr_t300, imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 300, 0.1).
narrative_ontology:measurement(impo_tr_t313, imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 313, 0.13).
narrative_ontology:measurement(impo_tr_t350, imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 350, 0.15).
narrative_ontology:measurement(impo_tr_t380, imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 380, 0.17).
narrative_ontology:measurement(impo_tr_t391, imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 391, 0.19).
narrative_ontology:measurement(impo_tr_t450, imposition_mechanism_kernel__endogenous_climb_reading, theater_ratio, 450, 0.2).

% Extraction over time
narrative_ontology:measurement(impo_be_t250, imposition_mechanism_kernel__endogenous_climb_reading, base_extractiveness, 250, 0.1).
narrative_ontology:measurement(impo_be_t300, imposition_mechanism_kernel__endogenous_climb_reading, base_extractiveness, 300, 0.16).
narrative_ontology:measurement(impo_be_t313, imposition_mechanism_kernel__endogenous_climb_reading, base_extractiveness, 313, 0.22).
narrative_ontology:measurement(impo_be_t350, imposition_mechanism_kernel__endogenous_climb_reading, base_extractiveness, 350, 0.29).
narrative_ontology:measurement(impo_be_t380, imposition_mechanism_kernel__endogenous_climb_reading, base_extractiveness, 380, 0.36).
narrative_ontology:measurement(impo_be_t391, imposition_mechanism_kernel__endogenous_climb_reading, base_extractiveness, 391, 0.42).
narrative_ontology:measurement(impo_be_t450, imposition_mechanism_kernel__endogenous_climb_reading, base_extractiveness, 450, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(impo_su_t250, imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 250, 0.05).
narrative_ontology:measurement(impo_su_t300, imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 300, 0.08).
narrative_ontology:measurement(impo_su_t313, imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 313, 0.1).
narrative_ontology:measurement(impo_su_t350, imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 350, 0.2).
narrative_ontology:measurement(impo_su_t380, imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 380, 0.3).
narrative_ontology:measurement(impo_su_t391, imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 391, 0.38).
narrative_ontology:measurement(impo_su_t450, imposition_mechanism_kernel__endogenous_climb_reading, suppression_requirement, 450, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imposition_mechanism_kernel__endogenous_climb_reading, identity_coordination).
narrative_ontology:affects_constraint(imposition_mechanism_kernel__endogenous_climb_reading, imposition_mechanism_kernel__exogenous_override_reading).
narrative_ontology:affects_constraint(imposition_mechanism_kernel__endogenous_climb_reading, imposition_mechanism_kernel__hybrid_legitimation_reading).

% DUAL FORMULATION NOTE:
% The three readings share one referent, how the Christian norm became authoritative in the Roman world, and differ in extractiveness and in the ordering of acceptance and mandate: the exogenous reading authors high extractiveness and high suppression, this one authors moderate extractiveness with a late suppression ratchet, and the hybrid authors an intermediate profile with the emperor's example as the transfer mechanism.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
