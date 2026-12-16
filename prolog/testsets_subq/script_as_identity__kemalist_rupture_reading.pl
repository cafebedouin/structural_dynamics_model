% ============================================================================
% CONSTRAINT STORY: script_as_identity__kemalist_rupture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_script_as_identity__kemalist_rupture_reading, []).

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
 *   constraint_id: script_as_identity__kemalist_rupture_reading
 *   human_readable: 1928 Alphabet Reform: Latin Script as Secular Republican Rupture
 *   domain: linguistic/political/state-building
 *
 * SUMMARY:
 *   On 1 November 1928 the Turkish Grand National Assembly adopted the
 *   Latin-based Turkish alphabet, and from 1 January 1929 the Arabic script
 *   was barred from public use. This story instantiates ONE reading of the
 *   script_as_identity kernel: the Kemalist rupture reading, in which the
 *   script change is not primarily a phonetic improvement but a deliberate
 *   severing of the Ottoman-Islamic textual chain that bound citizens to the
 *   religious-past order. From this reading's own seat there were no
 *   incumbents worth preserving (literacy was roughly five to ten percent),
 *   so the transition cost is claimed as near zero relative to the gain of a
 *   literate secular citizenry; textual rupture is the point, not a side
 *   effect; and the state must own the literacy apparatus because only a
 *   single authoritative alphabet can constitute a single nation. The story
 *   is assessed by that reading's own lights, with honest metrics: the reform
 *   delivered a genuine encoding and literacy coordination, and it extracted
 *   from identifiable seats (the Ottoman-script literate class, the religious
 *   scholarly establishment, non-Turkish speakers). Sibling readings of the
 *   same kernel are ottoman_continuity_reading (Arabic script as constitutive
 *   of Turkish-Islamic identity) and phonetic_instrumentalism_reading (script
 *   as neutral technology, Latin justified by phonetic fit); they are
 *   separate constraints with different Îµ, not part of this one.
 *
 * KEY AGENTS:
 *   - kemalist_republican_elite: primary settler and gain recipient (institutional/arbitrage) â adopts and enforces the alphabet law, owns the literacy apparatus and press regime.
 *   - new_literate_cohort: primary beneficiary (moderate/mobile) â the generation schooled in the new alphabet; staffs the schools and civil service.
 *   - ottoman_ulema_and_sufi_orders: primary target (moderate/identity_locked) â bears the severance of Quranic-script transmission; medreses closed, orders banned.
 *   - older_ottoman_literates: target (powerless/trapped) â de-literated overnight; textual capital worthless in public life.
 *   - kurdish_and_minority_speakers: target and absent party (powerless/trapped; excluded) â must acquire Turkish to be literate; languages excluded from print and public speech.
 *   - print_and_publishing_industry: secondary beneficiary and bearer (moderate/constrained) â larger market and cheaper type against conversion costs under a state press regime.
 *   - comparative_language_historians: analytical observer (analytical/analytical) â reconstructs costs and benefits from outside.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(script_as_identity__kemalist_rupture_reading, 0.62).
domain_priors:suppression_score(script_as_identity__kemalist_rupture_reading, 0.64).
domain_priors:theater_ratio(script_as_identity__kemalist_rupture_reading, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(script_as_identity__kemalist_rupture_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(script_as_identity__kemalist_rupture_reading, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(script_as_identity__kemalist_rupture_reading, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(script_as_identity__kemalist_rupture_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(script_as_identity__kemalist_rupture_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(script_as_identity__kemalist_rupture_reading, tangled_rope).
narrative_ontology:human_readable(script_as_identity__kemalist_rupture_reading, "1928 Alphabet Reform: Latin Script as Secular Republican Rupture").
narrative_ontology:topic_domain(script_as_identity__kemalist_rupture_reading, "linguistic/political/state-building").

domain_priors:requires_active_enforcement(script_as_identity__kemalist_rupture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(script_as_identity__kemalist_rupture_reading, '8f71c951-8381-4064-a9ed-571ae7c180b1').
narrative_ontology:cs_kernel_codification('8f71c951-8381-4064-a9ed-571ae7c180b1', formalized).
narrative_ontology:cs_authority_grounding('8f71c951-8381-4064-a9ed-571ae7c180b1', extraction).
narrative_ontology:cs_interpretation_layer_present('8f71c951-8381-4064-a9ed-571ae7c180b1').
narrative_ontology:cs_reading_relation('8f71c951-8381-4064-a9ed-571ae7c180b1', script_as_identity__ottoman_continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('8f71c951-8381-4064-a9ed-571ae7c180b1', script_as_identity__phonetic_instrumentalism_reading, influences).
narrative_ontology:cs_axiom('8f71c951-8381-4064-a9ed-571ae7c180b1', foundational, textual_rupture_enables_secular_modernization).
narrative_ontology:cs_axiom_status(textual_rupture_enables_secular_modernization, holdable).
narrative_ontology:cs_axiom_grounding('8f71c951-8381-4064-a9ed-571ae7c180b1', textual_rupture_enables_secular_modernization, instrumental).
narrative_ontology:cs_axiom('8f71c951-8381-4064-a9ed-571ae7c180b1', secondary, republican_state_owns_the_literacy_apparatus).
narrative_ontology:cs_axiom_status(republican_state_owns_the_literacy_apparatus, holdable).
narrative_ontology:cs_axiom_grounding('8f71c951-8381-4064-a9ed-571ae7c180b1', republican_state_owns_the_literacy_apparatus, conventional).
narrative_ontology:cs_reference_frame('8f71c951-8381-4064-a9ed-571ae7c180b1', secular_republican_latin_identity).
narrative_ontology:cs_drift_state('8f71c951-8381-4064-a9ed-571ae7c180b1', contemporary_post_kemalist_revival, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('8f71c951-8381-4064-a9ed-571ae7c180b1', '').
narrative_ontology:cs_kernel_id(script_as_identity__kemalist_rupture_reading, script_as_identity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(script_as_identity__kemalist_rupture_reading, kemalist_republican_elite).
narrative_ontology:constraint_beneficiary(script_as_identity__kemalist_rupture_reading, new_literate_cohort).
narrative_ontology:constraint_beneficiary(script_as_identity__kemalist_rupture_reading, print_and_publishing_industry).
narrative_ontology:constraint_victim(script_as_identity__kemalist_rupture_reading, ottoman_ulema_and_sufi_orders).
narrative_ontology:constraint_victim(script_as_identity__kemalist_rupture_reading, older_ottoman_literates).
narrative_ontology:constraint_victim(script_as_identity__kemalist_rupture_reading, kurdish_and_minority_speakers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(script_as_identity__kemalist_rupture_reading, print_and_publishing_industry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The single-party republican state, its assembly, and its language institutions adopt the Latin alphabet by statute, license the presses, write the curriculum, and inspect public lettering. It carries the administrative cost of retraining teachers and re-equipping offices, and it collects the decisive gains: a literate citizenry whose reading is bound to the republic rather than to the Ottoman-Islamic corpus, a press regime it controls, and the ideological authority of having authored the nation's alphabet. It can revise the rules at will; no rival authority licenses script in public life.
narrative_ontology:constraint_stakeholder(script_as_identity__kemalist_rupture_reading, kemalist_republican_elite, agenda_setter,
    institutional, generational, arbitrage, national).

% The generation schooled after 1928 becomes the teachers, officials, lawyers, and professionals of the republic. The new schools, the new press, and the civil-service ladders are open to it; its elders' Ottoman literacy no longer competes for those posts. It benefits concretely (it can read, print, and be employed) and positionally (the de-literacy of the old class clears the field). It moves freely within the national system, though that system is the only employer of literacy it knows.
narrative_ontology:constraint_stakeholder(script_as_identity__kemalist_rupture_reading, new_literate_cohort, beneficiary,
    moderate, biographical, mobile, national).

% Religious scholars, medrese students, and dervish orders whose authority and pedagogy run through the Arabic script and Quranic transmission. The medreses are closed in 1924 and the lodges in 1925; after 1928 the script of their learning is barred from public life, and the state licenses what religious instruction remains, in Turkish and in the new letters. Their inherited skills do not transfer to the new order, and their self-understanding is fused with the script they hold sacred, so exit would mean ceasing to be who they are rather than changing jobs.
narrative_ontology:constraint_stakeholder(script_as_identity__kemalist_rupture_reading, ottoman_ulema_and_sufi_orders, payer,
    moderate, generational, identity_locked, national).

% Officials, merchants, poets, and professionals who can read and write only Ottoman Turkish in Arabic script. Overnight their accumulated textual capital is worthless in public life: they cannot read the laws, the newspapers, or the forms of the state they served. A few retrain in the new schools; most remain functionally illiterate for the rest of their lives. No court, market, or institution offers them a remedy, and emigration offers none either.
narrative_ontology:constraint_stakeholder(script_as_identity__kemalist_rupture_reading, older_ottoman_literates, payer,
    powerless, biographical, trapped, national).

% Kurdish, Arabic-speaking, and other non-Turkish communities whose languages are excluded from the new literacy apparatus. The alphabet law bars the Arabic script for everyone; Kurdish publication is suppressed in any script; 'Citizen, speak Turkish' campaigns make public speech a liability. To be literate in public at all they must acquire Turkish, and their own languages lose written transmission to the next generation. They are not the reform's stated target, but they bear its costs, are absent from the deliberation that made it, and have no exit short of assimilation or leaving.
narrative_ontology:constraint_stakeholder(script_as_identity__kemalist_rupture_reading, kurdish_and_minority_speakers, payer,
    powerless, generational, trapped, national).
narrative_ontology:stakeholder_secondary_role(script_as_identity__kemalist_rupture_reading, kurdish_and_minority_speakers, excluded).

% Newspaper owners, printers, and publishers who must re-equip their presses with Latin type, re-set their catalogues, and ride out a period of reduced readership. Some had advocated simplification for decades and gain a larger literate market and cheaper composition; all bear conversion costs, and all depend on the state's press licensing, so none can opt out of the change.
narrative_ontology:constraint_stakeholder(script_as_identity__kemalist_rupture_reading, print_and_publishing_industry, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(script_as_identity__kemalist_rupture_reading, print_and_publishing_industry, payer).

% Scholars outside the constraint who compare the Turkish reform with the Azerbaijani, Soviet, Vietnamese, and Japanese script transitions. They neither collect nor pay; they reconstruct from the record what the reform cost and delivered, and their accounts are the main outside check on both the state's story and its critics'.
narrative_ontology:constraint_stakeholder(script_as_identity__kemalist_rupture_reading, comparative_language_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(script_as_identity__kemalist_rupture_reading, kemalist_republican_elite).
narrative_ontology:fixing_cost_class(script_as_identity__kemalist_rupture_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provide a single, cheap, phonemic writing standard for Turkish: letters matched to eight-vowel harmony, movable type that can be manufactured domestically, one school curriculum, and a print public sphere through which the state, the press, and citizens can address one another. Before the reform, literacy was low and printing in the Arabic-script Ottoman orthography was expensive and orthographically unstable.
% TRANSFER_FUNCTION: Moves textual capital, career access, and the means of religious transmission from the Ottoman-script literate cohort and the religious scholarly establishment to the republican state and its new literate cadre. It also converts Quranic transmission from an independent scholarly chain into state-licensed instruction, and converts the alphabet itself into a national identity marker.
% ABSENT_VOICES: The Ottoman ulema, Kurdish and Arabic speakers, and older literates were not in the room: the alphabet law was drafted by a small commission and passed in a single-party assembly within weeks, and the transition alternatives (gradual transition, vowel-supplemented Arabic) were closed rather than adjudicated. Their objection would be that the reform is a dispossession and a sacrilege dressed as pedagogy. They appear in this story as payer seats, one of them also excluded from the conversation.
% DISAPPEARANCE_RATIONALE: If the Latin-script regime vanished overnight (a legal return to Arabic script or full script pluralism), the school system, the press, the bureaucracy, and the religious transmission chain would all have to reorganize: tens of millions of readers would be illiterate in their own public life, the print economy would need new type and a new orthography, and the identity settlement around the republic would be upended. The literacy function could be replaced within a generation; the identity settlement is what makes the disappearance nearly unimaginable, which is itself evidence of how much the arrangement carries.
% FOUNDING_PROBLEM: Ottoman Turkish in Arabic script was consonantal, Persianized, expensive to print, and hard to learn, and the textual chain it carried bound the citizen to the Islamic-Ottoman order the republic meant to replace. The reform was built to solve both problems at once: a learnable script for mass literacy, and a break in transmission from the religious past.
% FOUNDING_PROBLEM_CORROBORATION: The literacy half is corroborated from outside the Kemalist seat by census and contemporary literacy measures (from roughly one in ten literate in 1928 to near-universal today); even the reform's critics concede the alphabet is learnable and print is cheap. The rupture half is attested mainly by the state's own ideological record. Outside it, the religious communities, the 1950 restoration of the Arabic call to prayer, and the persistence of Quranic instruction in Arabic attest that for a large part of the population the founding problem was never the textual past but its loss. No party outside the beneficiaries attests that the rupture solved a problem rather than created one.
narrative_ontology:disappearance_verdict(script_as_identity__kemalist_rupture_reading, world_rearranges).
narrative_ontology:founding_problem_status(script_as_identity__kemalist_rupture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(script_as_identity__kemalist_rupture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(script_as_identity__kemalist_rupture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(script_as_identity__kemalist_rupture_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(script_as_identity__kemalist_rupture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(script_as_identity__kemalist_rupture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(script_as_identity__kemalist_rupture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored from the standing arrangement under contest, assessed by this reading's own lights: 0.76 at the rupture (1928), when an entire literate class lost its textual capital overnight, the medreses were already closed, and the press was re-equipping under a criminal statute; 0.62 by the interval's end (1958), as the new cohort became the majority, the old literates died off, and the 1950 relaxation restored the Arabic call to prayer. Suppression runs from 0.70 to a 0.82 peak in the mid-1930s because the reform was enforced by statute, inspection, a press regime, and surrounding secularization instruments (hat law, call-to-prayer ban, 'Citizen, speak Turkish' campaigns), relaxing to 0.64 by 1958. Theater is low (0.14 to 0.25): the literacy work is functional, though the language congresses and the Sun Language Theory added performative layers. Accessibility collapse is moderate (0.45): the public alternative collapsed, but Quranic instruction in Arabic persisted under license and the Arabic call to prayer returned. Resistance is moderate (0.55): religious and Kurdish opposition was never eliminated and the post-1950 settlement partly reversed enforcement. base_properties are the endpoint values of the shared six-point grid (1928, 1934, 1940, 1946, 1952, 1958); all three series are aligned on that one grid.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the republican elite's seat the reform is coordination: it built a school system and a press, delivered literacy, and constituted a nation. From the Ottoman-ulema seat the same structure is extraction: a sacred script barred, a transmission chain cut, an identity dispossessed. From the older literate's seat it is bureaucratic expropriation. From the Kurdish seat it is Turkification. The engine computes each seat's type from the structural data (power, exit, scope, beneficiary/victim position); this story does not adjudicate among them. The gap between the state's zero-transition-cost account and the de-literacy borne by the old literate class is the reading's central claim/metric gap.
 *
 * DIRECTIONALITY LOGIC:
 *   The republican elite is declared beneficiary with arbitrage exit: it sets the rule and collects the monopoly, so it sits near the beneficiary end. The new literate cohort is a beneficiary with mobile exit. The print industry is a beneficiary with constrained exit and a secondary payer role, sitting near symmetric. The Ottoman ulema is a victim with identity_locked exit: its literacy is fused with its sacred identity, so it sits nearest the full-target end. Older literates and Kurdish speakers are victims with trapped exit. The comparative historians are analytical with analytical exit. No overrides are authored: the derivation from beneficiary/victim declarations plus exit modulation already distinguishes these seats, and a power-atom override would blur the three distinct moderate seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope (technical improvement, near-zero extraction), a snare (pure dispossession), or a tangled rope. The phonetic reading sees a rope; the continuity reading sees a snare. This story authors the structural data showing both functions are real: the coordination function (a learnable alphabet, mass literacy, cheap print) is genuine, and the extraction (de-literacy, dispossession, Turkification) is asymmetric and enforced. Tangled rope is the honest type. If the literacy function ever atrophies while identity enforcement remains, theater would rise and the constraint would drift toward piton or snare; if identity enforcement relents while the literacy function stands, it drifts toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This story is one reading of the script_as_identity kernel (kemalist_rupture_reading). Where do the sibling readings diverge structurally, and what would change if another reading were instantiated?',
    'Compare the three readings'' authored structural data over the same referent (the 1928 reform): beneficiary and victim sets, exit options, and Îµ. The sibling files are script_as_identity__ottoman_continuity_reading and script_as_identity__phonetic_instrumentalism_reading.',
    'The continuity reading treats the reform as extraction on the Muslim community (high Îµ, snare-shaped); the phonetic reading treats it as a technical improvement (low Îµ, rope-shaped); this reading treats it as coordination plus asymmetric extraction (tangled rope). Each is Îµ-invariant on its own; the corpus compares them as a family, never by averaging.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel-reading under-determination across the script_as_identity family.').

omega_variable(
    zero_transition_cost_claim,
    'Was the transition cost of 1928 near zero, as the Kemalist reading claims (few literates, no printing incumbents), or substantial (an entire literate class de-literated overnight)?',
    'Ottoman-era literacy estimates by cohort, the number of press establishments and their capitalization, and the subsequent career fates of the Ottoman-script literate cohort.',
    'If near zero, the extractiveness from older literates should be revised down and the constraint moves toward a rope; if substantial, the tangled-rope reading with a real payer class stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(zero_transition_cost_claim, empirical, 'Whether the rupture''s transition cost was near zero or borne by a dispossessed literate class.').

omega_variable(
    secularization_causality,
    'Does the script rupture do the secularizing work, or does it ride on other Kemalist instruments (medrese closure, dervish-order ban, hat law, call-to-prayer ban) with the script as marker?',
    'Comparative cases separating script change from other secularizing instruments (Azerbaijan 1929, Soviet Cyrillization, Iranian reforms without script change, Japanese retention), plus Turkish religious-practice series before and after 1928.',
    'If the script is marker rather than cause, the coordination function is mainly literacy and print modernization, the identity rupture is more extraction than coordination, and the constraint shifts toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(secularization_causality, empirical, 'Whether the script change causes secularization or accompanies other instruments.').

omega_variable(
    minority_language_constraint_boundary,
    'Is the exclusion of Kurdish and other non-Turkish speakers from the literacy apparatus part of this script constraint, or a distinct language-ban constraint that should be decomposed out?',
    'Apply the Îµ-invariance test: measure the script reform''s extraction on minority speakers separately from the language-ban statutes (Kurdish publication bans, ''Citizen, speak Turkish'' campaigns, Turkish-only schooling).',
    'If distinct, the script constraint''s victim set narrows to the Ottoman-script literates and the religious establishment and Îµ falls; if the same, the minority seat stays a payer and Îµ stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(minority_language_constraint_boundary, conceptual, 'Boundary between the script reform and the Turkish-language monopoly.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(script_as_identity__kemalist_rupture_reading, 1928, 1958).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(scri_tr_t1928, script_as_identity__kemalist_rupture_reading, theater_ratio, 1928, 0.14).
narrative_ontology:measurement(scri_tr_t1934, script_as_identity__kemalist_rupture_reading, theater_ratio, 1934, 0.2).
narrative_ontology:measurement(scri_tr_t1940, script_as_identity__kemalist_rupture_reading, theater_ratio, 1940, 0.22).
narrative_ontology:measurement(scri_tr_t1946, script_as_identity__kemalist_rupture_reading, theater_ratio, 1946, 0.24).
narrative_ontology:measurement(scri_tr_t1952, script_as_identity__kemalist_rupture_reading, theater_ratio, 1952, 0.24).
narrative_ontology:measurement(scri_tr_t1958, script_as_identity__kemalist_rupture_reading, theater_ratio, 1958, 0.25).

% Extraction over time
narrative_ontology:measurement(scri_be_t1928, script_as_identity__kemalist_rupture_reading, base_extractiveness, 1928, 0.76).
narrative_ontology:measurement(scri_be_t1934, script_as_identity__kemalist_rupture_reading, base_extractiveness, 1934, 0.72).
narrative_ontology:measurement(scri_be_t1940, script_as_identity__kemalist_rupture_reading, base_extractiveness, 1940, 0.68).
narrative_ontology:measurement(scri_be_t1946, script_as_identity__kemalist_rupture_reading, base_extractiveness, 1946, 0.65).
narrative_ontology:measurement(scri_be_t1952, script_as_identity__kemalist_rupture_reading, base_extractiveness, 1952, 0.63).
narrative_ontology:measurement(scri_be_t1958, script_as_identity__kemalist_rupture_reading, base_extractiveness, 1958, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(scri_su_t1928, script_as_identity__kemalist_rupture_reading, suppression_requirement, 1928, 0.7).
narrative_ontology:measurement(scri_su_t1934, script_as_identity__kemalist_rupture_reading, suppression_requirement, 1934, 0.82).
narrative_ontology:measurement(scri_su_t1940, script_as_identity__kemalist_rupture_reading, suppression_requirement, 1940, 0.78).
narrative_ontology:measurement(scri_su_t1946, script_as_identity__kemalist_rupture_reading, suppression_requirement, 1946, 0.73).
narrative_ontology:measurement(scri_su_t1952, script_as_identity__kemalist_rupture_reading, suppression_requirement, 1952, 0.62).
narrative_ontology:measurement(scri_su_t1958, script_as_identity__kemalist_rupture_reading, suppression_requirement, 1958, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(script_as_identity__kemalist_rupture_reading, information_standard).
narrative_ontology:affects_constraint(script_as_identity__kemalist_rupture_reading, script_as_identity__ottoman_continuity_reading).
narrative_ontology:affects_constraint(script_as_identity__kemalist_rupture_reading, script_as_identity__phonetic_instrumentalism_reading).

% DUAL FORMULATION NOTE:
% The script_as_identity kernel decomposes into three Îµ-invariant readings: kemalist_rupture (this story), ottoman_continuity, and phonetic_instrumentalism. They share the 1928 reform as referent but differ in where the constraint's meaning and extraction are located; the family is linked by these edges, not by a single averaged Îµ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
