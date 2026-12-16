% ============================================================================
% CONSTRAINT STORY: gita_kurukshetra_discourse__universalist_devotional_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gita_kurukshetra_discourse__universalist_devotional_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: gita_kurukshetra_discourse__universalist_devotional_reading
 *   human_readable: Bhagavad Gita Universalist Bhakti Reading: Caste-Transcendent Devotion Against Varna-Gated Access
 *   domain: religious/textual_hermeneutics
 *
 * SUMMARY:
 *   For roughly two millennia the Bhagavad Gita's authority was administered
 *   through a birth-qualified ritual-legal order: study of the text, Vedic
 *   ritual, and in many places temple access were restricted by varna,
 *   gender, and outcaste status, while Brahmin intermediaries controlled
 *   interpretation and the material support that followed from it. This story
 *   is the universalist devotional reading of that kernel. It holds that the
 *   text teaches path-independent bhakti accessible to all regardless of
 *   caste, and that dharma is surrender to the divine will rather than the
 *   discharge of an ascribed social role. Under that reading, the standing
 *   arrangement under contest is the caste-gated soteriological order, and it
 *   is that arrangement whose extraction, suppression, and coordination are
 *   measured here. The reading's endorsed alternative is not the referent:
 *   the reading is the lens through which the arrangement is assessed, per
 *   the fixed epsilon referent rule for kernel-reading stories. The reading's
 *   own claim that the universal devotee class is the text's intended
 *   beneficiary is recorded in the omegas and in the directionality
 *   commentary, not in the beneficiary array, because structurally those
 *   devotees sit on the paying side of the arrangement as it actually
 *   operates.
 *
 * KEY AGENTS:
 *   - brahminical_priestly_establishment: primary agenda-setter and gain receiver (institutional/constrained) - administers the gate and collects the support
 *   - orthodox_commentarial_authority: interpretive agenda-setter (institutional/constrained) - fixes the text's meaning and eligibility rules
 *   - varna_order_patron_state: beneficiary (powerful/mobile) - underwrites the order and draws legitimacy from it
 *   - shudra_and_outcaste_devotees: primary payer (powerless/constrained) - excluded from study and sanctified space
 *   - women_bhakti_practitioners: payer (powerless/identity_locked) - household dharma is fused with personhood
 *   - bhakti_saint_poets: payer and counter-agenda-setter (moderate/mobile) - articulate the reading from inside the excluded groups
 *   - comparative_religion_scholars: analytical observer (analytical/analytical) - reconstruct composition and reception
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gita_kurukshetra_discourse__universalist_devotional_reading, 0.72).
domain_priors:suppression_score(gita_kurukshetra_discourse__universalist_devotional_reading, 0.62).
domain_priors:theater_ratio(gita_kurukshetra_discourse__universalist_devotional_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__universalist_devotional_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__universalist_devotional_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__universalist_devotional_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gita_kurukshetra_discourse__universalist_devotional_reading, tangled_rope).
narrative_ontology:human_readable(gita_kurukshetra_discourse__universalist_devotional_reading, "Bhagavad Gita Universalist Bhakti Reading: Caste-Transcendent Devotion Against Varna-Gated Access").
narrative_ontology:topic_domain(gita_kurukshetra_discourse__universalist_devotional_reading, "religious/textual_hermeneutics").

domain_priors:requires_active_enforcement(gita_kurukshetra_discourse__universalist_devotional_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gita_kurukshetra_discourse__universalist_devotional_reading, 'bc044829-0174-4778-9584-ac58daa956b6').
narrative_ontology:cs_kernel_codification('bc044829-0174-4778-9584-ac58daa956b6', fixed_text).
narrative_ontology:cs_authority_grounding('bc044829-0174-4778-9584-ac58daa956b6', practice).
narrative_ontology:cs_interpretation_layer_present('bc044829-0174-4778-9584-ac58daa956b6').
narrative_ontology:cs_reading_relation('bc044829-0174-4778-9584-ac58daa956b6', gita_kurukshetra_discourse__orthodox_literal_reading, influences).
narrative_ontology:cs_reading_relation('bc044829-0174-4778-9584-ac58daa956b6', gita_kurukshetra_discourse__gandhian_allegorical_reading, coexists_with).
narrative_ontology:cs_axiom('bc044829-0174-4778-9584-ac58daa956b6', foundational, bhakti_accessible_without_birth_qualification).
narrative_ontology:cs_axiom_status(bhakti_accessible_without_birth_qualification, holdable).
narrative_ontology:cs_axiom_grounding('bc044829-0174-4778-9584-ac58daa956b6', bhakti_accessible_without_birth_qualification, theological).
narrative_ontology:cs_axiom('bc044829-0174-4778-9584-ac58daa956b6', foundational, dharma_is_surrender_not_varna_ascription).
narrative_ontology:cs_axiom_status(dharma_is_surrender_not_varna_ascription, holdable).
narrative_ontology:cs_axiom_grounding('bc044829-0174-4778-9584-ac58daa956b6', dharma_is_surrender_not_varna_ascription, theological).
narrative_ontology:cs_axiom('bc044829-0174-4778-9584-ac58daa956b6', secondary, caste_observance_required_for_devotional_advance).
narrative_ontology:cs_axiom_status(caste_observance_required_for_devotional_advance, overridden).
narrative_ontology:cs_axiom_grounding('bc044829-0174-4778-9584-ac58daa956b6', caste_observance_required_for_devotional_advance, conventional).
narrative_ontology:cs_created_at('bc044829-0174-4778-9584-ac58daa956b6', '').
narrative_ontology:cs_kernel_id(gita_kurukshetra_discourse__universalist_devotional_reading, gita_kurukshetra_discourse).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__universalist_devotional_reading, brahminical_priestly_establishment).
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__universalist_devotional_reading, varna_order_patron_state).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__universalist_devotional_reading, shudra_and_outcaste_devotees).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__universalist_devotional_reading, women_bhakti_practitioners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__universalist_devotional_reading, bhakti_saint_poets).
narrative_ontology:constraint_vindicates(gita_kurukshetra_discourse__universalist_devotional_reading, varna_ashrama_dharma_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the ritual-legal order around the text: conducts the rites, rules on who may study and who may enter, and receives the donations, land grants, and prestige that flow with that authority. Its standing depends on the claim that birth qualifies a person for the text's liberative goods, so a reading that opens the path to all directly removes its warrant. It is not free to abandon the arrangement without losing the position the arrangement creates.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__universalist_devotional_reading, brahminical_priestly_establishment, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(gita_kurukshetra_discourse__universalist_devotional_reading, brahminical_priestly_establishment, beneficiary).

% Produces and transmits the authoritative commentaries that fix the text's meaning for its audience, and has historically systematized eligibility rules by varna and gender. It does not perform rituals but controls interpretation, which decides what the text is taken to say about who may approach it. Its intellectual authority is bound to the arrangement it interprets.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__universalist_devotional_reading, orthodox_commentarial_authority, agenda_setter,
    institutional, generational, constrained, national).

% Endows temples and learning institutions and draws legitimacy from an account of society as a divinely ordered hierarchy with distinct duties. It does not administer the soteriological gate but underwrites it, and it can shift its patronage without losing its position when the surrounding ideology changes.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__universalist_devotional_reading, varna_order_patron_state, beneficiary,
    powerful, generational, mobile, national).

% Are denied study of the text and access to sanctified space, depend on birth-qualified intermediaries for ritual efficacy, and carry the heaviest purity restrictions in daily life. Their devotion is precisely the practice the gate exists to keep subordinate, yet bhakti movements have offered them real, if precarious, alternative spaces. Exit means leaving village standing and kin support, not just changing belief.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__universalist_devotional_reading, shudra_and_outcaste_devotees, payer,
    powerless, biographical, constrained, local).

% Are assigned a household duty that is treated as their dharma, with devotional practice expected to be conducted within, and through, marriage and family role. Departure from the role is not simply costly: it means ceasing to be a recognizable person in the community, which is why the rarer examples of women leaving entirely are remembered with such force. The suppression they meet is partly external restriction and partly an identity they have been formed to hold.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__universalist_devotional_reading, women_bhakti_practitioners, payer,
    powerless, biographical, identity_locked, local).

% Compose and circulate devotional poetry in vernacular languages, articulating exactly the reading under consideration, and are drawn from the groups the gate excludes. They set a counter-agenda to the interpretive monopoly while bearing its costs: harassment, censorship of their verses from the authoritative canon, and hagiographic domestication of their refusal. Their mobility is real but thin, resting on wandering communities and patrons rather than on institutional protection.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__universalist_devotional_reading, bhakti_saint_poets, payer,
    moderate, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(gita_kurukshetra_discourse__universalist_devotional_reading, bhakti_saint_poets, agenda_setter).

% Reconstruct the text's composition layers, the history of its commentaries, and the social composition of the movements that read it. They neither collect from the arrangement nor pay its costs, but their dating and their records of who actually practiced what are the evidence by which the other seats' claims are tested.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__universalist_devotional_reading, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gita_kurukshetra_discourse__universalist_devotional_reading, brahminical_priestly_establishment).
narrative_ontology:fixing_cost_class(gita_kurukshetra_discourse__universalist_devotional_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a transmissible ritual-legal order across generations: it assigns each person a duty, a ritual schedule, a purity status, and a path to liberation, and it preserves the text, the recitation, and the practice through periods without a unified state that could do the work alone.
% TRANSFER_FUNCTION: Moves material support, land, temple revenue, and labor from the varna-ordered populace to the priestly establishment and its patrons, and moves interpretive authority over the text's meaning from practitioners to a birth-qualified commentarial class.
% ABSENT_VOICES: Avarna communities and women are largely absent from the commentarial record that defines eligibility, and the bhakti poets' voices are present in the canon only after being edited and domesticated. They would argue that the text addresses them directly and that the gate is an institutional addition rather than the text's teaching. Their absence from the record is not incidental; it is one of the gate's mechanisms.
% DISAPPEARANCE_RATIONALE: If the caste-gated order vanished overnight, temple administration, marriage practice, priestly livelihood, ritual calendars, and the political uses of varna would reorganize within a generation. The text would remain and could still be read, but the social architecture built to administer access to it would not survive unchanged.
% FOUNDING_PROBLEM: How to hold a large agrarian society together across generations with a shared ritual order, a stable division of labor, and a transmissible path to purity and liberation, without a state strong enough to provide any of it alone.
% FOUNDING_PROBLEM_CORROBORATION: The priestly establishment attests the problem as still live from inside. Outside the beneficiary set, Buddhist and Jain communities attest that the same problem was felt in the same period and answered with a non-varna order, and modern historians and sociologists document both the coordination achieved and the extraction it carried. Adversarial witnesses from the excluded groups (Kabir, Ravidas, Chokhamela, and later Ambedkar) attest that the problem was answered only for those inside the gate.
narrative_ontology:disappearance_verdict(gita_kurukshetra_discourse__universalist_devotional_reading, world_rearranges).
narrative_ontology:founding_problem_status(gita_kurukshetra_discourse__universalist_devotional_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gita_kurukshetra_discourse__universalist_devotional_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gita_kurukshetra_discourse__universalist_devotional_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gita_kurukshetra_discourse__universalist_devotional_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gita_kurukshetra_discourse__universalist_devotional_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gita_kurukshetra_discourse__universalist_devotional_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gita_kurukshetra_discourse__universalist_devotional_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72 at the end of the interval) because the gate is not a fee for service: it converts birth into a claim on ritual efficacy, on interpretable text, and on the labor and donations of those it excludes. Suppression is substantial (0.62) because the gate is maintained by exclusion from study, restricted access to sacred space, endogamy rules, and purity regimes that reach into daily life. Theater is moderate and rising (0.45) because a growing share of the order's activity is ceremonial boundary maintenance rather than the transmission of anything the participants could not obtain elsewhere. Resistance is high (0.65) because bhakti movements, Buddhist and Jain orders, and modern anti-caste movements have offered real alternatives for most of the interval. Metrics are measured on one shared time grid; the suppression series tracks enforcement capacity specifically, peaking in the medieval consolidation of dharma-text authority, collapsing with constitutional abolition around 1950, and rising again as enforcement migrated from the legal order to community, family, and political institutions. The 2020 figure is not a return to the old legal order but a measurement that informal enforcement remains substantial after formal enforcement ended.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence should be sharp. From the priestly establishment's seat the arrangement is a genuine coordination achievement: a working social order, a preserved text, a coherent path. From the excluded devotee's seat the same structure is a barrier that converts their own tradition's liberative teaching into a privilege administered by others. From the women's seat the barrier is not only external but formative, since the role that excludes them is also the identity they hold. The engine computes these divergent seats from the declared power and exit data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The priestly establishment and the patron state are declared beneficiaries: they collect support and legitimacy from the order without bearing its costs, and their exit is comparatively cheap. The shudra and outcaste devotees and the women practitioners are declared victims: they bear the exclusion and the material burden and have the least exit. The universalist reading argues that the true beneficiary of the text is the universal devotee class, and that the declared beneficiaries are in fact gatekeepers collecting rent on a teaching that was never theirs to gate. That is the reading's claim, and it is why the reading names the arrangement as extraction rather than coordination. The bhakti saint-poets sit between: they pay the order's costs but hold enough mobility and charisma to set a counter-agenda.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question for this arrangement is whether its founding problem is still live. The establishment attests that social order still requires the varna framework; the excluded groups and outside critics attest that the coordination problem was answered long ago by other means and that what remains is an administrative structure collecting on a solved problem. The mismatch consumer reads that combination (status contested, disappearance verdict world_rearranges) as an open question rather than a settled zombie verdict, and the theater series rising across the interval is consistent with the reading that the order increasingly performs its own justification rather than delivering the coordination it claims. Classification as tangled rope rather than snare guards the other error: the order did coordinate real transmission for centuries, so pure-extraction labeling would misdescribe the history even if it describes the present.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    varna_order_naturalness,
    'Is the varna order a natural division of labor that any complex society would regenerate, or a constructed and actively enforced hierarchy?',
    'Cross-societal comparison of occupational orders: if functionally equivalent stratification appears without varna ideology, the division of labor is the natural component and the hereditary-ritual superstructure is the constructed one.',
    'If natural, the arrangement moves toward mountain and much of the measured extraction is coordination cost; if constructed, the extraction is authored rent and the tangled rope versus snare boundary turns on how real the coordination function is.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(varna_order_naturalness, conceptual, 'Whether the varna hierarchy is natural order or enforced construction.').

omega_variable(
    caste_gate_enforcement_historicity,
    'How uniformly was the soteriological gate, denying Vedic study and ritual access to shudras, women, and outcastes, actually enforced across regions and centuries?',
    'Comparison of dharmic legal prescription against inscriptional, temple-entry, and hagiographic evidence, and against regional variation in the social composition of bhakti movements.',
    'Strong local variation would lower effective suppression and push the classification toward rope; uniform enforcement supports the authored tangled rope with substantial suppression.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(caste_gate_enforcement_historicity, empirical, 'Whether the birth-based gate was enforced as the legal texts claim.').

omega_variable(
    kernel_reading_divergence_location,
    'This constraint is one reading of the gita_kurukshetra_discourse kernel; do the sibling readings diverge primarily on the soteriological status of birth, on the locus of dharma, or on the literalness of the battlefield?',
    'Structural comparison of the three readings: the orthodox reading assigns duty by varna and legitimates war, the Gandhian reading relocates the war inward, this reading dissolves birth as a barrier and redefines dharma as surrender.',
    'If the decisive divergence is birth-access, the referent and its victims are the excluded of the caste-gated order; if it is the battlefield''s literalness, the beneficiaries shift toward the warrior order and the extraction shifts toward military mobilization.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_divergence_location, conceptual, 'Where the three Gita readings structurally diverge.').

omega_variable(
    violence_setting_centrality,
    'Is the Kurukshetra war frame constitutive of the text''s teaching, or a narrative occasion that the teaching transcends?',
    'Exegesis of the text''s own evaluative statements about action and surrender, read against reception history in pacifist, martial, and monastic communities.',
    'If constitutive, the beneficiary set includes the warrior order and the constraint coordinates military mobilization, raising extraction and shifting the coordination type; if the frame is occasion only, the devotional coordination function dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(violence_setting_centrality, conceptual, 'Whether the war setting constrains the text''s soteriology.').

omega_variable(
    universalist_reading_reenclosure,
    'Does the universalist reading''s global dissemination dissolve the gate, or relocate extraction into new gatekeepers such as transnational wellness markets, neo-guru lineages, and diaspora cultural brokers?',
    'Track where donations, credentialing authority, and interpretive prestige accrue in the contemporary global Gita economy, and compare with the historical priesthood''s receipts.',
    'If extraction relocates rather than dissolves, the arrangement''s classification is stable across the reading''s success and the beneficiary set should be updated rather than emptied; if it genuinely dissolves, the constraint trends toward rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(universalist_reading_reenclosure, empirical, 'Whether universalist dissemination dissolves or relocates the gate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gita_kurukshetra_discourse__universalist_devotional_reading, 200, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gita_tr_t200, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 200, 0.18).
narrative_ontology:measurement(gita_tr_t600, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 600, 0.22).
narrative_ontology:measurement(gita_tr_t1000, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 1000, 0.27).
narrative_ontology:measurement(gita_tr_t1300, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 1300, 0.31).
narrative_ontology:measurement(gita_tr_t1600, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 1600, 0.33).
narrative_ontology:measurement(gita_tr_t1800, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 1800, 0.36).
narrative_ontology:measurement(gita_tr_t1950, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 1950, 0.4).
narrative_ontology:measurement(gita_tr_t2020, gita_kurukshetra_discourse__universalist_devotional_reading, theater_ratio, 2020, 0.45).

% Extraction over time
narrative_ontology:measurement(gita_be_t200, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 200, 0.74).
narrative_ontology:measurement(gita_be_t600, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 600, 0.79).
narrative_ontology:measurement(gita_be_t1000, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 1000, 0.82).
narrative_ontology:measurement(gita_be_t1300, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 1300, 0.81).
narrative_ontology:measurement(gita_be_t1600, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 1600, 0.79).
narrative_ontology:measurement(gita_be_t1800, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 1800, 0.81).
narrative_ontology:measurement(gita_be_t1950, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 1950, 0.76).
narrative_ontology:measurement(gita_be_t2020, gita_kurukshetra_discourse__universalist_devotional_reading, base_extractiveness, 2020, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(gita_su_t200, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 200, 0.7).
narrative_ontology:measurement(gita_su_t600, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 600, 0.77).
narrative_ontology:measurement(gita_su_t1000, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 1000, 0.84).
narrative_ontology:measurement(gita_su_t1300, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 1300, 0.86).
narrative_ontology:measurement(gita_su_t1600, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 1600, 0.84).
narrative_ontology:measurement(gita_su_t1800, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 1800, 0.8).
narrative_ontology:measurement(gita_su_t1950, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 1950, 0.48).
narrative_ontology:measurement(gita_su_t2020, gita_kurukshetra_discourse__universalist_devotional_reading, suppression_requirement, 2020, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gita_kurukshetra_discourse__universalist_devotional_reading, identity_coordination).
narrative_ontology:affects_constraint(gita_kurukshetra_discourse__universalist_devotional_reading, gita_kurukshetra_discourse__orthodox_literal_reading).
narrative_ontology:affects_constraint(gita_kurukshetra_discourse__universalist_devotional_reading, gita_kurukshetra_discourse__gandhian_allegorical_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings, three constraints: the orthodox literal reading (varna duty mandated, dharmic war legitimated), the Gandhian allegorical reading (Kurukshetra as interior struggle), and this universalist devotional reading (bhakti open regardless of caste, dharma as surrender). They share the kernel text but not epsilon, not beneficiary sets, and not type: the readings are separate constraints linked by family edges, never one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
