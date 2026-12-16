% ============================================================================
% CONSTRAINT STORY: orthographic_legitimacy_kernel__instrumentalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_orthographic_legitimacy_kernel__instrumentalist_reading, []).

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
 *   constraint_id: orthographic_legitimacy_kernel__instrumentalist_reading
 *   human_readable: Orthographic Legitimacy via Literacy Throughput and Administrative Efficiency (Instrumentalist Reading)
 *   domain: political_linguistics/state_formation/commitment_systems
 *
 * SUMMARY:
 *   The instrumentalist reading of the orthographic-legitimacy kernel holds
 *   that a writing system's legitimacy is a matter of throughput: how fast a
 *   population can be made literate, how cheaply a bureaucracy can record and
 *   transmit, how readily type composes and telegraph keys. Its paradigm case
 *   is the Turkish alphabet reform of 1928, in which the Grand National
 *   Assembly replaced the Arabic script with a Latin-derived alphabet,
 *   followed by a decade of enforcement in which the new script became
 *   mandatory in schools, the press, and legal documents. On this reading the
 *   script is a tool, not a bearer of identity, and the argument for
 *   replacing it is a table of literacy statistics and administrative cost.
 *   The reading is not the whole constraint: the same reform transferred
 *   literate capital from an organized religious-scribal class to a state
 *   apparatus, and the population that gained literacy was also compelled
 *   into a re-education it had not chosen. That is why the constraint is
 *   claimed here as tangled_rope rather than rope: a real coordination
 *   function and an asymmetric transfer run through the same statute.
 *
 * KEY AGENTS:
 *   - turkish_republican_state_elite: agenda setter and secondary beneficiary (institutional/arbitrage) - legislates the alphabet law and administers the literacy statistics that justify it
 *   - newly_literate_population: primary beneficiary (powerless/constrained) - gains a cheap teachable script; bears compulsory adult re-education and under-supplied rural schools
 *   - arabic_script_ulema: primary target (organized/identity_locked) - loses the script competence that constituted its scholarly authority
 *   - ottoman_scribal_bureaucrats: dual target (moderate/constrained) - loses positional advantage; many retrain into the new bureaucracy
 *   - latin_type_printing_industry: beneficiary (moderate/mobile) - gains from a script that sets cheaply in moveable type
 *   - kurdish_and_arabic_speakers: target (powerless/trapped) - their written traditions are abolished along with the script
 *   - comparative_literacy_historians: analytical observer (analytical/analytical) - tests the causal claim the reading rests on
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(orthographic_legitimacy_kernel__instrumentalist_reading, 0.42).
domain_priors:suppression_score(orthographic_legitimacy_kernel__instrumentalist_reading, 0.58).
domain_priors:theater_ratio(orthographic_legitimacy_kernel__instrumentalist_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__instrumentalist_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__instrumentalist_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__instrumentalist_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__instrumentalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__instrumentalist_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(orthographic_legitimacy_kernel__instrumentalist_reading, tangled_rope).
narrative_ontology:human_readable(orthographic_legitimacy_kernel__instrumentalist_reading, "Orthographic Legitimacy via Literacy Throughput and Administrative Efficiency (Instrumentalist Reading)").
narrative_ontology:topic_domain(orthographic_legitimacy_kernel__instrumentalist_reading, "political_linguistics/state_formation/commitment_systems").

domain_priors:requires_active_enforcement(orthographic_legitimacy_kernel__instrumentalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(orthographic_legitimacy_kernel__instrumentalist_reading, 'c52db328-c5c0-4012-b457-f9a0e1a10352').
narrative_ontology:cs_kernel_codification('c52db328-c5c0-4012-b457-f9a0e1a10352', formalized).
narrative_ontology:cs_authority_grounding('c52db328-c5c0-4012-b457-f9a0e1a10352', expertise).
narrative_ontology:cs_interpretation_layer_present('c52db328-c5c0-4012-b457-f9a0e1a10352').
narrative_ontology:cs_reading_relation('c52db328-c5c0-4012-b457-f9a0e1a10352', orthographic_legitimacy_kernel__continuity_reading, influences).
narrative_ontology:cs_reading_relation('c52db328-c5c0-4012-b457-f9a0e1a10352', orthographic_legitimacy_kernel__modernist_reading, coexists_with).
narrative_ontology:cs_axiom('c52db328-c5c0-4012-b457-f9a0e1a10352', foundational, script_is_pragmatic_instrument).
narrative_ontology:cs_axiom_status(script_is_pragmatic_instrument, holdable).
narrative_ontology:cs_axiom_grounding('c52db328-c5c0-4012-b457-f9a0e1a10352', script_is_pragmatic_instrument, instrumental).
narrative_ontology:cs_axiom('c52db328-c5c0-4012-b457-f9a0e1a10352', foundational, literacy_throughput_grounds_legitimacy).
narrative_ontology:cs_axiom_status(literacy_throughput_grounds_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('c52db328-c5c0-4012-b457-f9a0e1a10352', literacy_throughput_grounds_legitimacy, empirically_contingent).
narrative_ontology:cs_reference_frame('c52db328-c5c0-4012-b457-f9a0e1a10352', instrumental_legibility_frame).
narrative_ontology:cs_drift_state('c52db328-c5c0-4012-b457-f9a0e1a10352', contemporary_sociolinguistic_evidence, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('c52db328-c5c0-4012-b457-f9a0e1a10352', '').
narrative_ontology:cs_kernel_id(orthographic_legitimacy_kernel__instrumentalist_reading, orthographic_legitimacy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__instrumentalist_reading, newly_literate_population).
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__instrumentalist_reading, latin_type_printing_industry).
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__instrumentalist_reading, turkish_republican_state_elite).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__instrumentalist_reading, arabic_script_ulema).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__instrumentalist_reading, ottoman_scribal_bureaucrats).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__instrumentalist_reading, kurdish_and_arabic_speakers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__instrumentalist_reading, ottoman_scribal_bureaucrats).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Legislated the alphabet change and administers the school system, the statistical office, and the press registry that produce the literacy figures used to justify it. Republican officials, deputies, and educators set the curriculum, staffed the language commission, and decided which written forms were legal. Their standing is tied to the reform's success, and they can revise the policy, though reversing it would now cost a generation of re-education.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__instrumentalist_reading, turkish_republican_state_elite, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(orthographic_legitimacy_kernel__instrumentalist_reading, turkish_republican_state_elite, beneficiary).

% Rural and urban Turks who entered the new primary schools and learned to read in a few months instead of years. They gained access to newspapers, legal documents, and state employment that their parents could not read. They also carried compulsory adult night-school instruction, examination barriers, and, outside the cities, schools that were under-supplied for decades. Their option is to acquire the official script or remain outside written public life.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__instrumentalist_reading, newly_literate_population, beneficiary,
    powerless, generational, constrained, national).

% Madrasa teachers, Quranic instructors, calligraphers, and religious scholars whose professional competence was reading, writing, and interpreting the Arabic script and the religious corpus carried in it. After 1928 their script was barred from public use, their schools were closed, and their craft had no legal market. Their skill is not a transferable credential: it is what their authority as scholars consisted of. Leaving means abandoning the vocation, and staying means practicing in a space the state permits and supervises.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__instrumentalist_reading, arabic_script_ulema, payer,
    organized, biographical, identity_locked, national).

% Clerks, scribes, and record-keepers of the Ottoman and early republican administration who had been trained in the Arabic script and the chancery hands. Their positional advantage vanished with the script, and they faced retraining or dismissal. Many learned the new alphabet and kept their posts; older and provincial ones did not. Their exit is constrained but real: they can move to other employers, teach the old script privately, or retire.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__instrumentalist_reading, ottoman_scribal_bureaucrats, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(orthographic_legitimacy_kernel__instrumentalist_reading, ottoman_scribal_bureaucrats, beneficiary).

% Compositors, type-founders, and newspaper publishers. Latin type was already available and cheap to set, whereas Arabic setting required large founts of contextual letterforms and careful justification. They obtained a cheaper production process and a growing market of new readers, and they moved with the technology rather than being bound to one employer or one country.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__instrumentalist_reading, latin_type_printing_industry, beneficiary,
    moderate, biographical, mobile, national).

% Kurdish-, Arabic-, and Persian-leaning communities whose written forms used the Arabic script. The alphabet law removed their means of writing, and the language restrictions of the 1930s banned Kurdish publication and speech in public. They had no seat on the commission and no legal way to continue their written traditions. Their option set is nearly empty: assimilate to the official script and language, or write nothing in public.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__instrumentalist_reading, kurdish_and_arabic_speakers, payer,
    powerless, generational, trapped, national).

% Scholars of literacy, print history, and script typology who examine whether the script or the schooling system explains literacy levels. They do not collect from the reform and are not displaced by it. They compare Ottoman, Iranian, Egyptian, Japanese, and Korean trajectories, and their findings can strengthen or weaken the reading's central justification without changing who benefits.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__instrumentalist_reading, comparative_literacy_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(orthographic_legitimacy_kernel__instrumentalist_reading, turkish_republican_state_elite).
narrative_ontology:fixing_cost_class(orthographic_legitimacy_kernel__instrumentalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates written communication across a whole population: one alphabet that composes in moveable type, transmits by telegraph, and can be taught in a few months of primary schooling, so that print, bureaucracy, and mass instruction share a single cheap encoding.
% TRANSFER_FUNCTION: Moves literate capital and administrative position from the Arabic-script religious and scribal class to the republican state apparatus and the Latin-schooled cohorts; shifts the cost of relearning onto adults who were already literate; and converts a religious monopoly over the written word into a state monopoly over schooling and print.
% ABSENT_VOICES: Kurdish- and Arabic-speaking communities whose written traditions were in the abolished script, and madrasa teachers whose institutions were closed in the same years, had no seat on the alphabet commission. Quran-course instructors were not admitted to the conversation until elective religious instruction returned in 1949, and then only under state supervision. Rural women, whose schooling lagged for decades, were absent from the literacy statistics that justified the reform.
% DISAPPEARANCE_RATIONALE: If the alphabet law and its enforcement vanished overnight, the school system, publishing industry, legal archive, and state record would face a re-encoding problem within a generation: the Latin-scripted population could not read its own Ottoman archives, and the religious institutions that retained Arabic-script competence would regain a literate monopoly. The arrangement is load-bearing for administrative continuity, whoever runs it.
% FOUNDING_PROBLEM: Ottoman written culture concentrated literacy in a narrow scribal and religious class: manuscript production and moveable type in the Arabic script were expensive, contextual letterforms complicated typesetting, and no mass primary school system existed. The republican state needed a cheap, teachable encoding for bureaucratic record-keeping, telegraphy, and universal primary instruction.
% FOUNDING_PROBLEM_CORROBORATION: The republican state's own statistical office attests the problem and its solution, which is exactly why its testimony is not independent. Outside the beneficiary set, Ottoman-era literacy estimates and comparative literacy historians attest that literacy was low but dispute that the script was the cause rather than the absence of mass schooling and the elite monopoly on print; Arabic-script-using states that later achieved mass literacy corroborate the skeptics. No corroborating source outside the benefiting parties attests that the script change itself produced the literacy gain.
narrative_ontology:disappearance_verdict(orthographic_legitimacy_kernel__instrumentalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(orthographic_legitimacy_kernel__instrumentalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(orthographic_legitimacy_kernel__instrumentalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(orthographic_legitimacy_kernel__instrumentalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(orthographic_legitimacy_kernel__instrumentalist_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(orthographic_legitimacy_kernel__instrumentalist_reading_tests).
:- end_tests(orthographic_legitimacy_kernel__instrumentalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) rather than low: the reform did deliver a cheap, teachable encoding, but it was paid for by an identifiable class whose competence was invalidated by statute, and the transfer of literate authority to the state is part of what the arrangement does, not a side effect. Suppression sits higher (0.58) because persistence depends on prohibition: the Arabic script was barred from public and official use, madrasas were closed under the 1924 unification of education, and religious instruction was suspended before returning electively in 1949. Theater is moderate and rising (0.10 to 0.32): the literacy argument is real, but as the decades pass a larger share of the reform's public defense is commemorative rather than a claim about throughput. Accessibility collapse is 0.45: alternatives (keep both scripts, transliterate gradually, reform pedagogy within the Arabic script) were live options with real advocates, not logical impossibilities. Resistance is 0.45: substantial from religious circles and the older literate class, mostly defeated by 1930 and thereafter expressed indirectly. The measurement grid is shared across all three tracked metrics, so no scalar is substituted into an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   From the state elite's seat the arrangement is coordination it built and maintains: a population that could not read its own newspapers in 1927 could by 1980. From the ulema's seat the same statute is a dispossession that reaches into the one competence that constituted their authority, backed by closed institutions and legal penalty. The newly literate cohort sits between: they gained a skill the previous order did not distribute, and paid for it with compulsory re-education and, in the rural case, decades of under-supplied schools. The engine computes these seats from power and exit, not from the prose; the divergence is structural, not editorial.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries (newly literate population, printing industry, state elite) sit low on d; the victims (ulema, scribal class, non-Turkic script communities) sit high. Exit modulation differentiates the victims: the ulema are identity_locked, because their script competence is fused with religious authority, so their d sits nearer the full-target end than the scribal bureaucrats, who are constrained but mobile across employers and many of whom converted into the new bureaucracy. Kurdish- and Arabic-speaking communities are trapped: the alphabet law compounds with the 1930s language restrictions and the ban on Kurdish publication, so their d is the highest in the set. No explicit overrides are declared; the derivation from beneficiary and victim declarations plus exit options already separates the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The instrumentalist mandate has partly outlived its argument while its arrangement persists. The literacy justification is the reform's own test, and that test is now contested: mass literacy arrived in states that kept the Arabic script, and the causal weight of the script versus school expansion is disputed. Yet the constraint cannot be classified as a snare, because the coordination function is genuine and the population really did acquire a cheap encoding. Nor is it a rope, because persistence of the ban on the old script rests on enforcement and on the state's hold on the literate monopoly. The tangled_rope classification keeps both facts: it records the coordination the reform delivered and the asymmetric transfer through which it was delivered, without requiring the two to be the same thing.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_shared_kernel,
    'The three readings of this kernel disagree about the criterion of orthographic legitimacy. Is the disagreement located in the criterion alone, or does it also move the beneficiary set and epsilon?',
    'Compare the three compiled readings on shared structural elements: beneficiary and victim sets, exit options, and authored extractiveness. If the sets coincide and only the justification differs, the kernel is an overlay on one constraint; if the sets diverge, each reading is a distinct constraint.',
    'If only the criterion differs, the readings should be treated as one constraint with contested framing. If the sets diverge, this reading''s epsilon is incommensurable with its siblings'' and must not be averaged across the kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_shared_kernel, conceptual, 'Whether sibling readings of the orthographic legitimacy kernel are distinct constraints or one constraint with different rhetoric.').

omega_variable(
    script_causation_of_literacy,
    'Did the Arabic script''s typographic and pedagogical properties cause the low Ottoman literacy rate, or was the cause the absence of mass schooling and the elite monopoly on print?',
    'Comparative literacy studies across scripts holding schooling investment roughly constant: Ottoman-era literacy estimates against contemporaneous non-Arabic-script societies with comparable print and schooling, plus the later trajectories of Iran and Egypt, which kept the script and achieved mass schooling.',
    'If the script was not causal, the instrumentalist justification is a rationalization, the reading''s asymmetric-extraction component dominates, and the constraint moves toward snare on this reading''s own criterion. If it was causal, the coordination component is substantial and the reform is closer to rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(script_causation_of_literacy, empirical, 'Causal attribution of Ottoman literacy levels to the script versus schooling and print monopoly.').

omega_variable(
    beneficiary_incidence_of_literate_capital,
    'Did the newly literate population capture the value of the literacy gain, or did it accrue to the state bureaucracy and the Latin-schooled professional cohort?',
    'Distributional analysis of who obtained white-collar positions, publishing capacity, and teaching posts between 1928 and 1950, compared with the pre-reform holders of comparable positions.',
    'If the state elite captured most of the value, the receipt names that seat and the reading''s beneficiary claim is weaker than it states; if the gain is diffuse across the population, diffuse is the honest receipt.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_incidence_of_literate_capital, empirical, 'Who actually received the value created by the script change.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is compliance of the Arabic-script-literate population structural (legal prohibition, closed institutions) or internalized (the reform made the old script seem backward)?',
    'Post-1950 trajectory: the legal prohibition never lifted, yet Arabic-script religious instruction returned electively and Quran courses flourished. Persistent demand for the old script under prohibition indicates structural suppression; decay of demand where permitted indicates internalization.',
    'If internalized, effective suppression is higher than the legal measure suggests and the ulema seat sits nearer the full-target end than their formal exit options indicate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression of the abolished script.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(orthographic_legitimacy_kernel__instrumentalist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(orth_tr_t0, orthographic_legitimacy_kernel__instrumentalist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(orth_tr_t6, orthographic_legitimacy_kernel__instrumentalist_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(orth_tr_t12, orthographic_legitimacy_kernel__instrumentalist_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(orth_tr_t18, orthographic_legitimacy_kernel__instrumentalist_reading, theater_ratio, 18, 0.28).
narrative_ontology:measurement(orth_tr_t24, orthographic_legitimacy_kernel__instrumentalist_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(orth_tr_t30, orthographic_legitimacy_kernel__instrumentalist_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(orth_be_t0, orthographic_legitimacy_kernel__instrumentalist_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(orth_be_t6, orthographic_legitimacy_kernel__instrumentalist_reading, base_extractiveness, 6, 0.55).
narrative_ontology:measurement(orth_be_t12, orthographic_legitimacy_kernel__instrumentalist_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement(orth_be_t18, orthographic_legitimacy_kernel__instrumentalist_reading, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(orth_be_t24, orthographic_legitimacy_kernel__instrumentalist_reading, base_extractiveness, 24, 0.44).
narrative_ontology:measurement(orth_be_t30, orthographic_legitimacy_kernel__instrumentalist_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(orth_su_t0, orthographic_legitimacy_kernel__instrumentalist_reading, suppression_requirement, 0, 0.85).
narrative_ontology:measurement(orth_su_t6, orthographic_legitimacy_kernel__instrumentalist_reading, suppression_requirement, 6, 0.84).
narrative_ontology:measurement(orth_su_t12, orthographic_legitimacy_kernel__instrumentalist_reading, suppression_requirement, 12, 0.78).
narrative_ontology:measurement(orth_su_t18, orthographic_legitimacy_kernel__instrumentalist_reading, suppression_requirement, 18, 0.7).
narrative_ontology:measurement(orth_su_t24, orthographic_legitimacy_kernel__instrumentalist_reading, suppression_requirement, 24, 0.63).
narrative_ontology:measurement(orth_su_t30, orthographic_legitimacy_kernel__instrumentalist_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(orthographic_legitimacy_kernel__instrumentalist_reading, information_standard).
narrative_ontology:affects_constraint(orthographic_legitimacy_kernel__instrumentalist_reading, orthographic_legitimacy_kernel__continuity_reading).
narrative_ontology:affects_constraint(orthographic_legitimacy_kernel__instrumentalist_reading, orthographic_legitimacy_kernel__modernist_reading).

% DUAL FORMULATION NOTE:
% The orthographic legitimacy kernel decomposes into three structurally distinct readings rather than one constraint with a framing parameter. The instrumentalist reading measures legitimacy by literacy throughput and administrative cost; the continuity reading measures it by access to the historical, religious, and literary corpus carried by the inherited script; the modernist reading measures it by alignment with European modernity and rupture from the Ottoman-Islamic past. They share an object but not a beneficiary set: the instrumentalist reading names the newly literate population, the continuity reading names the religious and literary transmitter class, and the modernist reading names the Western-facing state and intellectual cohort. Because epsilon differs across the three by construction, they are linked here as a family rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
