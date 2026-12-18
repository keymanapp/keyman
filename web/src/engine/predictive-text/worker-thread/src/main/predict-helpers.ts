/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by jahorton on 2024-07-08.
 *
 * This file defines the many predictive-text engine's helper methods used for the
 * overall process of text prediction.
 */

import * as models from '@keymanapp/models-templates';
import { KMWString } from 'keyman/common/web-utils';
import { LexicalModelTypes } from '@keymanapp/common-types';
import { searchForProperty, WordBreakProperty } from '@keymanapp/models-wordbreakers';

import { TransformUtils } from './transformUtils.js';
import { determineModelTokenizer, determineModelWordbreaker, determinePunctuationFromModel } from './model-helpers.js';
import { ContextTokenization } from './correction/context-tokenization.js';
import { ContextTracker } from './correction/context-tracker.js';
import { ContextToken } from './correction/context-token.js';
import { ContextState, determineContextSlideTransform } from './correction/context-state.js';
import { ContextTransition, TransitionReversionView } from './correction/context-transition.js';
import { ExecutionTimer } from './correction/execution-timer.js';
import { ModelCompositor } from './model-compositor.js';
import { EDIT_DISTANCE_COST_SCALE, getBestTokenMatches } from './correction/distance-modeler.js';

import CasingForm = LexicalModelTypes.CasingForm;
import Context = LexicalModelTypes.Context;
import Distribution = LexicalModelTypes.Distribution;
import Keep = LexicalModelTypes.Keep;
import LexicalModel = LexicalModelTypes.LexicalModel;
import Outcome = LexicalModelTypes.Outcome;
import ProbabilityMass = LexicalModelTypes.ProbabilityMass;
import Reversion = LexicalModelTypes.Reversion;
import Suggestion = LexicalModelTypes.Suggestion;
import SuggestionTag = LexicalModelTypes.SuggestionTag;
import Transform = LexicalModelTypes.Transform;

/*
 * The functions in this file exist to provide unit-testable stateless components for the
 * correction/prediction process at the core of our predictive-text engine.
 */

export const AUTOSELECT_PROPORTION_THRESHOLD = .66;

/**
 * Standard probability rules - the maximum probability something can
 * have is 100%, or a simple '1'.
 */
const MAX_PROB = 1;

/**
 * Defines thresholds used to determine when it is appropriate to stop searching
 * for more prediction-roots.
 *
 * Note that these costs are defined in log-space; a value of 4 corresponds to
 * a factor of `e^-4`, or about 0.0183.
 */
export const CORRECTION_SEARCH_THRESHOLDS = {
  /**
   * Defines the maximum search range used to find additional prediction roots
   * once the first correction yielding a viable prediction has been found.
   *
   * If that "first correction" has an edge cost of 1 in log-space, the search
   * would stop at a total cost of 1 + this value.
   */
  MAX_SEARCH_THRESHOLD: 8 as const,
  /**
   * Defines the maximum search range used to find additional prediction roots
   * once enough viable predictions have been found to return a "full" set.
   * ("Full": enough to meet the count set by `ModelCompositor.MAX_SUGGESTIONS`)
   *
   * It _is_ possible to find 'better' predictions rooted on 'worse'
   * corrections, but the further we search, the less likely it is we'll find
   * strong enough replacements.
   *
   *
   * If the first correction yielding a viable prediction has an edge cost of 1
   * in log-space, the search would stop at a total cost of 1 + this value if
   * a "full" set of suggestions had already been found.
   */

  // Ensure at least one "edit distance cost unit" so that even heavily
  // fat-fingered transpositions have a chance.  Note that the level is this
  // applied, wordlist weightings have no effect and cannot prevent correction
  // thresholding!
  REPLACEMENT_SEARCH_THRESHOLD: EDIT_DISTANCE_COST_SCALE * 1.1
}

/**
 * Tracks common intermediate prediction data, such as its underlying probabilities and its similarity to the actual context.
 */
export interface PredictionMetadata {
  /**
   * How directly the prediction matches the current token in the context.
   *
   * This is determined later in the suggestion-analysis project and is not
   * available upon initial construction of this type.
   */
  matchLevel: SuggestionSimilarity;

  /**
   * Text from the triggering input that should _not_ be affected by the
   * prediction.
   */
  preservationTransform: Transform;
  /**
   * Indicates the number of raw Damerau-Levenshtein edits represented by
   * the correction, not including the substitution of sufficiently-likely
   * neighbor fat-finger keys at each step.
   */
  rawEditCount: number;
  /**
   * Indicates the codepoint length by which the current token will be
   * extended when the Suggestion is applied.
   */
  predictionLength: number;
}

/**
 * Collates information related to suggestions during the suggestion generation
 * process.
 */
export interface CorrectionPredictionTupleCore {
  /**
   * The potential Suggestion (or Keep)
   */
  prediction: ProbabilityMass<Suggestion | Keep>,
  /**
   * The correction upon which the Suggestion (or Keep) is based
   */
  correction: ProbabilityMass<string>,
  /**
   * The likelihood of the prediction - its lexical-model likelihood multiplied
   * by the keystroke-sequence + correction likelihood.
   */
  totalProb: number;
};

export interface CorrectionPredictionTuple extends CorrectionPredictionTupleCore {
  /**
   * Contains additional metadata about the prediction and its properties.
   *
   * This object will generally remain unset by the `predictFromCorrections`
   * method, with its values set afterward a layer or two removed from that
   * specific call.
   */
  metadata: PredictionMetadata;
}

/**
 * An enum to be used when categorizing the level of similarity between
 * generated Suggestions and the actual text upon which a Suggestion is
 * based.
 *
 * Note that Suggestions require .exact matching to stand-in as the Keep
 * option.
 */
export enum SuggestionSimilarity {
  /**
   * The keyed form for the current token / word does not match
   * the keyed form of the suggestion.
   */
  none = 0,

  /**
   * The keyed form for the current token / word matches the
   * the keyed form of the suggestion, but they do not match
   * in a case-insensitive manner.
   */
  sameKey = 1,

  /**
   * The current token / word has a case-insensitive match with
   * the suggestion, but not a case-sensitive match.  Both share
   * the same keyed form.
   */
  sameText = 2,

  /**
   * The current token / word has a case-sensitive match with
   * the suggestion in addition to sharing the same keyed form.
   */
  exact = 3
}

export function tupleDisplayOrderSort(
  a: CorrectionPredictionTuple,
  b: CorrectionPredictionTuple
) {
  const matchLevelA = a.metadata.matchLevel ?? 0;
  const matchLevelB = b.metadata.matchLevel ?? 0;

  // Similarity distance
  const similarityDelta = matchLevelB - matchLevelA;
  if(similarityDelta != 0) {
    return similarityDelta;
  }

  // Probability delta - larger is better
  return b.totalProb - a.totalProb;
}

export async function correctAndEnumerateWithoutTraversals(
  lexicalModel: LexicalModel,
  transformDistribution: Distribution<Transform>,
  context: Context
): Promise<{
  /**
   * For models that support correction-search caching, this provides the
   * cached object corresponding to this method's operation.
   *
   * Otherwise, is `null`.
   */
  postContextState?: ContextState;

  /**
   * The suggestions generated based on the user's input state.
   */
  rawPredictions: CorrectionPredictionTuple[];

  /**
   * The id of a prior ContextTransition event that triggered a Suggestion found
   * at the end of the Context.  Will be undefined if no edits have occurred
   * since the Suggestion was applied.
   */
  revertableTransitionId?: number
}> {
  const inputTransform = transformDistribution[0].sample;
  let rawPredictions: CorrectionPredictionTupleCore[] = [];

  let predictionRoots: ProbabilityMass<Transform>[];

  // Only allow new-word suggestions if space was the most likely keypress.
  const allowSpace = TransformUtils.isWhitespace(inputTransform);
  const allowBksp = TransformUtils.isBackspace(inputTransform);

  // Generates raw prediction distributions for each valid input.  Can only 'correct'
  // against the final input.
  //
  // This is the old, 12.0-13.0 'correction' style.
  if(allowSpace) {
    // Detect start of new word; prevent whitespace loss here.
    predictionRoots = [{sample: inputTransform, p: 1.0}];
  } else {
    predictionRoots = transformDistribution.map((alt) => {
      let transform = alt.sample;

      // Filter out special keys unless they're expected.
      if(TransformUtils.isWhitespace(transform) && !allowSpace) {
        return null;
      } else if(TransformUtils.isBackspace(transform) && !allowBksp) {
        return null;
      }

      return alt;
    });
  }

  // Remove `null` entries.
  predictionRoots = predictionRoots.filter(tuple => !!tuple);

  // Running in bulk over all suggestions, duplicate entries may be possible.
  rawPredictions = predictFromCorrections(lexicalModel, predictionRoots, context);

  const keyer = (text: string) => lexicalModel.toKey ? lexicalModel.toKey(text) : text;
  const predictions: CorrectionPredictionTuple[] = rawPredictions.map((entry) => {
    const preservationTransform = allowSpace ? inputTransform : null;
    return {
      ...entry,
      metadata: {
        preservationTransform,
        matchLevel: SuggestionSimilarity.none, // will be overwritten later,
        rawEditCount: 0,
        predictionLength: KMWString.length(keyer(entry.prediction.sample.transform.insert)) - KMWString.length(keyer(entry.correction.sample))
      }
    };
  });

  return {
    postContextState: null,
    rawPredictions: predictions
  };
}

/**
 * Determines the most recent ContextState corresponding to the incoming
 * Context, assuming no context-reset operations have occurred.  Their contents
 * may not match perfectly, but they should be alignable with no edits not
 * caused by the sliding context window.
 *
 * If no contexts align, this will trigger a warning and a context reset.
 * @param contextTracker  The cache for previously-analyzed context states
 * @param context The incoming context
 * @param inputTransform The ID for the incoming context transition (only used
 * if a context reset is necessary)
 * @returns
 */
export function matchBaseContextState(
  contextTracker: ContextTracker,
  context: Context,
  transitionId: number
): ContextState {
  const lastTransition = contextTracker.latest;
  let contextState: ContextState;

  // Note that the "final" context from the last operation will have any
  // characters substituted - only insert (if context window was shortened) or
  // delete (if lengthened).  No substitutions possible, as no rules will have
  // occurred - the ONLY change is the amount of known text vs the context
  // window's range.
  if(determineContextSlideTransform(lastTransition.final.context, context)) {
    contextState = lastTransition.final;
  } else if(determineContextSlideTransform(lastTransition.base.context, context)) {
    // Multitap case:  if we reverted back to the original underlying context,
    // rather than using the previous output context.
    //
    // This may also arise for text input that triggers auto-correct, as the
    // incoming text should be processed after applying the suggestion, as
    // applying the suggestion also appends the incoming text.
    contextState = lastTransition.base;
  }

  if(!contextState){
    console.warn("Unexpected context state occurred as prediction base context");
    contextTracker.reset(context, transitionId);
    contextState = contextTracker.latest.base;
  }

  return contextState;
}

/**
 * Determines the tokenization for the context after any incoming edits are
 * applied.  The tokenization(s) then determine(s) what word/token is the root
 * for any corrections or predictions to be generated.
 *
 * Any incoming fat-finger data is applied to its corresponding token(s) here.
 * @param contextTracker
 * @param baseContextState
 * @param context
 * @param transformDistribution
 * @returns
 */
export function determineContextTransition(
  contextTracker: ContextTracker,
  baseContextState: ContextState,
  context: Context,
  transformDistribution: Distribution<Transform>
): ContextTransition {
  const inputTransform = transformDistribution[0].sample;

  let transition = contextTracker.latest;
  const inputIsEmpty = TransformUtils.isEmpty(inputTransform) && transformDistribution.length == 1;
  const postContext = models.applyTransform(inputTransform, context);

  // Don't replace any applied-suggestion data if we have a request to trigger with
  // the current context state.
  if(inputIsEmpty) {
    // Directly build a simple empty transition that duplicates the last seen state.
    // This should also clear the preservation transform if it exists!
    const tokenization = new ContextTokenization(contextTracker.latest.final.tokenization.tokens);
    const priorState = new ContextState(context, transition.final.model, tokenization);
    transition = new ContextTransition(priorState, inputTransform.id);
    transition.finalize(priorState, transformDistribution);
  } else if(
    // If the input matches something we've already seen (say, a ' ' or '.'
    // that auto-applied a suggestion).
    transition.transitionId == inputTransform.id &&
    transition.final.context.left == postContext.left
  ) {
    // Retrieve the already-performed transition and abort.
    transition.inputDistribution = transformDistribution;
    return transition;
  } else {
    transition = baseContextState.analyzeTransition(context, transformDistribution);
  }

  contextTracker.latest = transition;
  return transition;
}

/**
 * Determines where the context for prediction-generation should be rooted and how
 * much of the context it should replace.
 * @param transition
 * @param lexicalModel
 * @returns
 */
export function determineSuggestionAlignment(
  transition: ContextTransition,
  // The current one being examined.  In 19.0, this is the only tokenization,
  // but the idea is that it could be ANY tokenization resulting from the inputs.
  tokenization: ContextTokenization,
  lexicalModel: LexicalModel
): {
  /**
   * The context to use directly for generating predictions from the model.
   */
  predictionContext: Context,
  /**
   * The total number of characters to delete from the token to be corrected.
   *
   * If the token to be corrected is newly added and did not previously exist,
   * this will be set to 0.
   */
  correctionDeleteLeft: number
  /**
   * The number of characters deleted from tokens aside from the one being corrected.
   */
  committedDeleteLeft: number
} {
  const rangeResults = determineSuggestionRange(transition.base.displayTokenization.tokens, tokenization.tokens);
  let headDeleteLeft = rangeResults.tokensToRemove[0]?.searchModule.codepointLength ?? 0;
  let tailDeleteLeft = rangeResults.tokensToRemove.slice(1).reduce((accum, curr) => accum + curr.searchModule.codepointLength, 0);

  /*
   * Key points:
   * - Suggestions alter the DISPLAY tokenization to match the results of suggestions made.
   * - This function aims to determine how the selected tokenization maps against that display tokenization.
   */

  const firstRemovedToken = rangeResults.tokensToRemove[0];
  const firstPredictToken = rangeResults.tokensToPredict[0];
  const lastPredictToken = rangeResults.tokensToPredict[rangeResults.tokensToPredict.length - 1];

  /*
   * For future epic/boundary-correction...  determineSuggestionAlignment no longer exists.
   * determineSuggestionRange sure does, though.
   *
   * Therefore, it is safe (within this function) to assume that only one tokenization exists.
   */

  /*
   * For base epic/autocorrect...
   *
   * Suggestions should preserve all effects but those to the final token when multiple tokens are affected.
   * - should probably also remove any deleted parts of the final original remaining token if affected.
   *
   * If context is removed past the start of the prior end token, the removal should take hold.
   */

  const predictionHeadUnchanged = firstRemovedToken?.searchModule.hasCommonAncestor(firstPredictToken.searchModule) ?? false;
  const predictionTailUnchanged = predictionHeadUnchanged && rangeResults.tokensToPredict.length == 1;

  let correctionDeleteLeft = 0;
  const trueInput = transition.inputDistribution[0];
  let committedDeleteLeft = 0;

  if(predictionTailUnchanged) {
    correctionDeleteLeft = firstRemovedToken.searchModule.codepointLength;
    committedDeleteLeft = headDeleteLeft + tailDeleteLeft - correctionDeleteLeft;
  } else if(predictionHeadUnchanged) {
    // We have applied edits to the leading token, but new tokens were created.
    const tailInsertions = rangeResults.tokensToPredict.slice(1).reduce((accum, curr) => accum + curr.searchModule.codepointLength, 0);
    const headInsertions = KMWString.length(trueInput.sample.insert) - tailInsertions;

    const preInsertHeadLength = firstPredictToken.searchModule.codepointLength - headInsertions;
    const originalHeadLength = firstRemovedToken.searchModule.codepointLength;

    // Make sure we're getting the right part of things here.
    // Examine token permutations that could cause messiness here.
    //
    // '  ', '' => ' ', '' (already implemented)
    // 'ba', ' ', '' => 'b' (not yet implemented)
    // ... any other forms?
    committedDeleteLeft = originalHeadLength - preInsertHeadLength + tailDeleteLeft;
  } else {
    committedDeleteLeft = headDeleteLeft + tailDeleteLeft;
  }

  let predictionContext: Context;
  if(predictionTailUnchanged) {
    predictionContext = models.applyTransform({insert: '', deleteLeft: trueInput.sample.deleteLeft}, transition.base.context);
  } else {
    predictionContext = models.applyTransform({insert: '', deleteLeft: lastPredictToken.searchModule.codepointLength}, transition.final.context);
  }

  return {
    // predictionContext: models.applyTransform({insert: '', deleteLeft: totalDeleteLeft}, context),
    predictionContext,
    correctionDeleteLeft,
    committedDeleteLeft
  };
}

/**
 * Given two ContextTokenizations related by context transition, this function
 * determines the tail-end range of the tokenization affected by the transition.
 *
 * Precondition + related assumptions:
 * - the two contexts should relate to one another via edit, without an
 *   intermediate context reset.
 * - Once the first common token is found (if it exists), all tokens in common
 *   should be found, in the same order, until the last such token is found.
 * - No replacements or reordering should occur within the section holding the
 *   common subsequence.
 * - Tokens may differ both before and after the common subsequence.
 *
 * @param userContextTokenization
 * @param variantForSuggestions
 * @returns
 */
export function determineSuggestionRange(
  userContextTokenization: ContextToken[],
  variantForSuggestions: ContextToken[],
): {
  /**
   * Tokens lost from the base context-tokenization in the target
   * context-tokenization due to the transition event.
   *
   * These are implicitly replaced when applying Suggestions.
   *
   * May have zero entries when transitioning to new tokens!
   */
  tokensToRemove: ContextToken[],

  /**
   * Tokens added (after the removed tokens) to the base context-tokenization to
   * produce the target context-tokenization.
   *
   * As these are "new" tokens generated by the transition, Suggestions should represent
   * corrections and predictions rooted upon these tokens.
   */
  tokensToPredict: ContextToken[],

  /**
   * Indicates the total range of left-deletion needed when applying suggestions.
   */
  deleteLeft: number
} {
  const deleteLeftCalc = (tokenSet: ContextToken[], predictCount: number) => {
    // TODO (epic/boundary-correction):  once we start activating
    // multi-tokenization for real, only the 'reduce' component should remain.
    return (predictCount > 1)
      ? (tokenSet[tokenSet.length - 1]?.searchModule.codepointLength ?? 0)
      : tokenSet.reduce((prev, curr) => prev + curr.searchModule.codepointLength, 0);
  }

  const tokenListA = userContextTokenization.slice();
  const tokenListB = variantForSuggestions.slice();

  // Determine the first & last common element of both lists + common element count.
  // Ensure that the range meets preconditions as well as reasonably possible.

  // Scan #1 - set up O(1) lookup of list A elements
  const tokenSetA = new Set(tokenListA.map((t) => t.spaceId));

  // Scan #2 - determine important list B indices + common count.
  let bCommonHeadIndex = Number.MAX_SAFE_INTEGER;
  let bCommonTailIndex = -1;
  let bCommonCount = 0;

  for(let i = 0; i < tokenListB.length; i++) {
    const hasMatch = tokenSetA.has(tokenListB[i].spaceId);
    if(!hasMatch) {
      continue;
    }

    bCommonHeadIndex = Math.min(bCommonHeadIndex, i);
    bCommonTailIndex = Math.max(bCommonTailIndex, i);

    bCommonCount++;
  }

  // If there is absolutely nothing in common between the two contexts, delete /
  // replace everything.
  if(bCommonCount == 0) {
    return {
      tokensToRemove: tokenListA,
      tokensToPredict: tokenListB,
      deleteLeft: deleteLeftCalc(tokenListA, tokenListB.length)
    }
  }

  // Scan #3 - find the matching indices in A & validate the common subsequence.
  const aCommonHeadIndex = tokenListA.findIndex((t) => tokenListB[bCommonHeadIndex].spaceId == t.spaceId);
  if(aCommonHeadIndex == -1) {
    throw new Error("Could not find common head index despite prior match");
  }

  let aCommonCount = 1;
  const commonSequenceLength = bCommonTailIndex - bCommonHeadIndex + 1;
  for(let offset = 1; offset < commonSequenceLength; offset++) {
    const aIndex = aCommonHeadIndex + offset;
    const bIndex = bCommonHeadIndex + offset;

    if(tokenListA[aIndex].spaceId != tokenListB[bIndex].spaceId) {
      throw new Error("Invalid token mismatch during common token subsequence section");
    } else {
      aCommonCount++;
    }
  }

  const aCommonTailIndex = bCommonTailIndex - bCommonHeadIndex + aCommonHeadIndex;

  const tokensToRemove: ContextToken[] = tokenListA.slice(aCommonTailIndex + 1);
  const tokensToPredict: ContextToken[] = tokenListB.slice(bCommonTailIndex + 1);

  // Can occur when backspacing to the end of a previous word.
  if(tokensToPredict.length == 0) {
    if(tokenListA.length == 0 || tokenListB.length == 0) {
      throw new Error("Invalid state - a tokenization is missing expected tokens");
    }
    tokensToRemove.unshift(tokenListA[aCommonTailIndex]);
    tokensToPredict.unshift(tokenListB[bCommonTailIndex]);
  }

  return {
    tokensToRemove,
    tokensToPredict,
    deleteLeft: deleteLeftCalc(tokensToRemove, tokensToPredict.length)
  };
}

/**
 * This function takes in metadata about generated corrections (for models that
 * implement Traversals) and uses that to construct predictions based upon those
 * corrections.
 * @param transition    Context-transition data underlying the tokenization that led to the correction
 * @param tokenization  The tokenization from which the correction was generated.
 * @param match         The generated correction itself - the correction string and its cost
 * @param costFactor    A multiplicative factor used to adjust the cost when building prediction probabilities.
 * @returns
 */
export function buildAndMapPredictions(
  transition: ContextTransition,
  tokenization: ContextTokenization,
  // Originally, Readonly<TokenResultMapping> - but we only need these three components here.
  match: Readonly<{matchString: string, correctionCost: number, editCount: number}>,
  costFactor: number
): CorrectionPredictionTuple[] {
  const model = transition.final.model;
  const keyer = (text: string) => model.toKey ? model.toKey(text) : text;

  // No matter the prediction, once we know the root of the prediction, we'll
  // always 'replace' the same amount of text.  We can handle this before the
  // big 'prediction root' loop.
  const { predictionContext, correctionDeleteLeft, committedDeleteLeft } = determineSuggestionAlignment(transition, tokenization, model);

  // --- to move into predictFromCorrections ---
  let correction = match.matchString;
  let rootCost = match.correctionCost;

  // Replace the existing context with the correction.
  const correctionTransform: Transform = {
    insert: correction,  // insert correction string
    deleteLeft: correctionDeleteLeft,
    id: transition.transitionId // The correction should always be based on the most recent external transform/transcription ID.
  }

  const predictionRoot = {
    sample: correctionTransform,
    p: Math.exp(-rootCost * costFactor)
  };
  // -- end:  "to move" --

  // Worth considering:  extend Traversal to allow direct prediction lookups?
  // let traversal = match.finalTraversal; // ...
  const rawPredictions = predictFromCorrections(model, [predictionRoot], predictionContext);
  const predictions: CorrectionPredictionTuple[] = rawPredictions.map((entry) => {
    entry.prediction.sample.transform.deleteLeft += committedDeleteLeft;

    return {
      ...entry,
      metadata: {
        preservationTransform: tokenization.taillessTrueKeystroke,
        matchLevel: SuggestionSimilarity.none, // will be overwritten later
        rawEditCount: match.editCount,
        predictionLength: KMWString.length(keyer(entry.prediction.sample.transform.insert)) - KMWString.length(match.matchString)
      }
    };
  });

  return predictions;
}

/**
 * This method performs the correction-search and model-lookup operations for
 * prediction generation by using the user's context state and potential
 * inputs (according to fat-finger distributions).
 * @param transformDistribution
 * @param context
 * @returns
 */
export async function correctAndEnumerate(
  contextTracker: ContextTracker,
  lexicalModel: LexicalModel,
  timer: ExecutionTimer,
  transformDistribution: Distribution<Transform>,
  context: Context
): Promise<{
  /**
   * For models that support correction-search caching, this provides the
   * cached object corresponding to this method's operation.
   *
   * Otherwise, is `null`.
   */
  postContextState?: ContextState;

  /**
   * The suggestions generated based on the user's input state.
   */
  rawPredictions: CorrectionPredictionTuple[];

  /**
   * The id of a prior ContextTransition event that triggered a Suggestion found
   * at the end of the Context.  Will be undefined if no edits have occurred
   * since the Suggestion was applied.
   */
  revertableTransitionId?: number
}> {
  // If `this.contextTracker` does not exist, we don't have the
  // `LexiconTraversal` pattern available to us.  We're unable to efficiently
  // iterate through the lexicon as a result, so we use a far lazier pattern -
  // only checking corrections for the final keystroke.
  //
  // It's mostly here to support models compiled before Keyman 14.0, which was
  // when the `LexiconTraversal` pattern was established.
  if(!contextTracker) {
    return correctAndEnumerateWithoutTraversals(lexicalModel, transformDistribution, context);
  }

  // 'else':  the current, 14.0+ pattern, which is able to leverage
  // `LexiconTraversal`s for greater search efficiency.  This pattern
  // facilitates a more thorough correction-search pattern.
  const inputTransform = transformDistribution[0].sample;
  let contextState = matchBaseContextState(contextTracker, context, inputTransform.id);

  // Corrections and predictions are based upon the post-context state, though.
  const baseTransition = contextTracker.latest;
  const transition = determineContextTransition(contextTracker, contextState, context, transformDistribution);
  if(transition == baseTransition) {
    // Not yet done; we may want to consider saving the fat-finger distribution of
    // incoming text for this case for correction-search - we didn't get it
    // when applying a prior suggestion.

    // Do NOT recurse; return none instead.
    return {
      rawPredictions: [],
      postContextState: transition.final
    }
  }

  // TODO:  Should we filter backspaces & whitespaces out of the transform distribution?
  //        Ideally, the answer (in the future) will be no, but leaving it in right now may pose an issue.

  // The 'eventual' logic will be significantly more complex, though still manageable.
  const tokenizations = [transition.final.tokenization];
  const searchModules = tokenizations.map(t => t.tail.searchModule);

  // Only run the correction search when corrections are enabled.
  let rawPredictions: CorrectionPredictionTuple[] = [];
  let bestTotalCost: number;
  const correctionPredictionMap: Record<string, Distribution<Suggestion>> = {};
  for await(const match of getBestTokenMatches(searchModules, timer)) {
    // Corrections obtained:  now to predict from them!
    const tokenization = tokenizations.find(t => t.spaceId == match.spaceId);

    // If our 'match' fully replaces the token, reject it and try again.
    if(match.matchSequence.length != 0 && match.matchSequence.length == match.knownCost) {
      continue;
    }

    // In the case of a backspace, we wipe out the original form of the search
    // module and replace it with a format that also signals that corrections
    // aren't enabled.
    //
    // To resolve this, we check the pre-transition form in order to check if
    // corrections were enabled before a backspace.
    const correctionsWereEnabled = transition.base.displayTokenization.tail.searchModule.correctionsEnabled;
    if(match.editCount > 0
      && !searchModules.find(s => s.correctionsEnabled)
      && !(TransformUtils.isBackspace(inputTransform) && correctionsWereEnabled)
    ) {
      continue;
    }

    /* If we're dealing with the FIRST keystroke of a new sequence, we'll **dramatically** boost
     * the exponent to ensure only VERY nearby corrections have a chance of winning, and only if
     * there are significantly more likely words.  We only need this to allow very minor fat-finger
     * adjustments for 100% keystroke-sequence corrections in order to prevent finickiness on
     * key borders.
     *
     * Technically, the probabilities this produces won't be normalized as-is... but there's no
     * true NEED to do so for it, even if it'd be 'nice to have'.  Consistently tracking when
     * to apply it could become tricky, so it's simpler to leave out.
     *
     * Worst-case, it's possible to temporarily add normalization if a code deep-dive
     * is needed in the future.
     */
    const costFactor = (tokenization.tail.inputCount <= 1) ? ModelCompositor.SINGLE_CHAR_KEY_PROB_EXPONENT : 1;

    // if costFactor > 1, penalize with bonus edit cost if we're not using the most likely transform!
    const predictions = buildAndMapPredictions(transition, tokenization, match, costFactor);

    // Only set 'best correction' cost when a correction ACTUALLY YIELDS predictions.
    if(predictions.length > 0 && bestTotalCost === undefined) {
      bestTotalCost = match.totalCost * costFactor;
    }

    // If we're getting the same prediction again, it's lower-cost.  Update!
    let oldPredictionSet = correctionPredictionMap[match.matchString];
    if(oldPredictionSet) {
      rawPredictions = rawPredictions.filter((entry) => !oldPredictionSet.find((match) => entry.prediction.sample == match.sample));
    }

    correctionPredictionMap[match.matchString] = predictions.map((entry) => entry.prediction);

    rawPredictions = rawPredictions.concat(predictions);

    if(shouldStopSearchingEarly(bestTotalCost, match.totalCost, rawPredictions)) {
      break;
    }
  }

  // // For debugging / investigation.
  // console.log(`execute: ${timer.executionTime}, deferred: ${timer.deferredTime}`); //, total since start: ${timer.timeSinceConstruction}`);

  return {
    postContextState: transition.final,
    rawPredictions: rawPredictions,
    revertableTransitionId: transition.revertableTransitionId
  };
}

export function shouldStopSearchingEarly(
  bestCorrectionCost: number,
  currentCorrectionCost: number,
  rawPredictions: CorrectionPredictionTupleCore[]
) {
  if(currentCorrectionCost >= bestCorrectionCost + CORRECTION_SEARCH_THRESHOLDS.MAX_SEARCH_THRESHOLD) {
    return true;
    // If enough have been found, we're safe to terminate earlier.
  } else if(rawPredictions.length >= ModelCompositor.MAX_SUGGESTIONS) {
    // Sort the prediction list; we need them in descending probability order
    // for the next check.
    rawPredictions.sort((a, b) => b.totalProb - a.totalProb);

    // If the best result at the current state of the search fails to beat the worst
    // pending suggestion from previous tiers, assume all further corrections will
    // similarly fail to win; terminate the search-loop.
    if(rawPredictions[ModelCompositor.MAX_SUGGESTIONS-1].totalProb > Math.exp(-currentCorrectionCost)) {
      return true;
    }
  }

  return false;
}

/**
 * Given a generated set of corrections from the correction-search process, this
 * function searches the lexical model for valid predictions rooted on each.
 *
 * While doing so, it also associates each prediction with metadata used for
 * to "rank" and select the best predictions once the search is complete.  This
 * is performed at later stages.
 * @param lexicalModel
 * @param corrections
 * @param context
 * @returns
 */
export function predictFromCorrections(
  lexicalModel: LexicalModel,
  corrections: ProbabilityMass<Transform>[],
  context: Context
): CorrectionPredictionTupleCore[] {
  let returnedPredictions: CorrectionPredictionTupleCore[] = [];
  const wordbreak = determineModelWordbreaker(lexicalModel);

  for(let correction of corrections) {
    let predictions = lexicalModel.predict(correction.sample, context);

    const { sample: correctionTransform, p: correctionProb } = correction;
    const correctionRoot = wordbreak(models.applyTransform(correction.sample, context));

    let predictionSet = predictions.map((pair: ProbabilityMass<Suggestion>) => {
      // Let's not rely on the model to copy transform IDs.
      // Only bother is there IS an ID to copy.
      if(correctionTransform.id !== undefined) {
        pair.sample.transform.id = correctionTransform.id;
      }

      let tuple: CorrectionPredictionTupleCore = {
        prediction: pair,
        correction: {
          sample: correctionRoot,
          p: correctionProb
        },
        totalProb: pair.p * correctionProb
      };
      return tuple;
    });

    returnedPredictions = returnedPredictions.concat(predictionSet);
  }

  return returnedPredictions;
}

/**
 * Applies the specified casing-form to generated suggestions, leveraging the model's
 * defined casing behaviors to do so.
 * @param suggestion
 * @param baseWord
 * @param lexicalModel
 * @param casingForm
 */
export function applySuggestionCasing(suggestion: Suggestion, baseWord: string, lexicalModel: LexicalModel, casingForm: CasingForm) {
  // Step 1:  does the suggestion replace the whole word?  If not, we should extend the suggestion to do so.
  let unchangedLength  = KMWString.length(baseWord) - suggestion.transform.deleteLeft;

  if(unchangedLength > 0) {
    suggestion.transform.deleteLeft += unchangedLength;
    suggestion.transform.insert = KMWString.substr(baseWord, 0, unchangedLength) + suggestion.transform.insert;
  }

  // Step 2: Now that the transform affects the whole word, we may safely apply casing rules.
  suggestion.transform.insert = lexicalModel.applyCasing(casingForm, suggestion.transform.insert);
  suggestion.displayAs = lexicalModel.applyCasing(casingForm, suggestion.displayAs);
}

/**
 * Given an array of suggestions output from the correction and model-lookup processes,
 * this function checks for any duplicate suggestions and merges them.
 *
 * Note that duplicates can arise for a few reasons:
 * - Two or more corrections may have the same net result (due to keyboard rules, etc)
 * - Application of casing may cause previously-distinct suggestions to no longer be distinct.
 * @param rawPredictions
 * @param context The context to which suggestions will be applied.
 * @returns
 */
export function dedupeSuggestions(
  lexicalModel: LexicalModel,
  rawPredictions: CorrectionPredictionTuple[],
  context: Context
) {
  const wordbreak = determineModelWordbreaker(lexicalModel);

  let suggestionDistribMap: {[key: string]: CorrectionPredictionTuple} = {};
  let suggestionDistribution: CorrectionPredictionTuple[] = [];

  // Deduplicator + annotator of 'keep' suggestions.
  for(let tuple of rawPredictions) {
    const predictedWord = wordbreak(models.applyTransform(tuple.prediction.sample.transform, context));

    // Assumption:  suggestions that have the same net result should have the
    // same displayAs string.  (We could try to pick the one with highest net
    // probability, but that seems like too much of an edge-case to matter.)
    //
    // Either way, no point in showing multiple suggestions that do the same thing.
    // Merge 'em!
    const existingSuggestion = suggestionDistribMap[predictedWord];
    if(existingSuggestion) {
      existingSuggestion.totalProb += tuple.totalProb;
    } else {
      suggestionDistribMap[predictedWord] = tuple;
    }
  }

  // Now that we've calculated a unique set of probability masses, time to
  // make them into a proper distribution and prep for return.
  for(let key in suggestionDistribMap) {
    let pair = suggestionDistribMap[key];
    suggestionDistribution.push(pair);
  }

  return suggestionDistribution;
}

/**
 * This function checks for any suggestions that directly match the actual
 * context in some manner and ranks suggestions accordingly.
 *
 * The suggestion "ranks", from highest to lowest:
 * - the suggestion produces an exact match for the user's current text
 * - the suggestion produces a case-insensitive match for the user's current
 *   text
 * - the suggestion produces a case + diacritic insensitive match for the user's
 *   current text
 * - any other suggestion
 *
 * @param suggestionDistribution
 * @param context
 * @param trueInput inputTransform + its assigned probability
 * @returns true if an existing suggestion fulfills the role of 'keep';
 * otherwise, false.
 */
export function processSimilarity(
  lexicalModel: LexicalModel,
  suggestionDistribution: CorrectionPredictionTuple[],
  context: Context,
  trueInput: ProbabilityMass<Transform>
): boolean {
  const { sample: inputTransform } = trueInput;
  const wordbreak = determineModelWordbreaker(lexicalModel);

  const postContext = models.applyTransform(inputTransform, context);
  const truePrefix = wordbreak(postContext);

  const keyed = (text: string) => lexicalModel.toKey ? lexicalModel.toKey(text) : text;
  const keyCased = (text: string) => lexicalModel.applyCasing ? lexicalModel.applyCasing('lower', text) : text;
  const keyedPrefix = keyed(truePrefix);
  const lowercasedPrefix = keyCased(truePrefix);

  let keepOption: Outcome<Keep>;

  for(let tuple of suggestionDistribution) {
    // Don't set it unnecessarily; this can have side-effects in some automated tests.
    if(inputTransform.id !== undefined) {
      tuple.prediction.sample.transform.id = inputTransform.id;
    }

    const predictedWord = wordbreak(models.applyTransform(tuple.prediction.sample.transform, context));

    // Is the suggestion an exact match (or, "similar enough") to the
    // actually-typed context?  If so, we wish to note this fact and to
    // prioritize such a suggestion over suggestions that are not.
    if(keyed(tuple.correction.sample) == keyedPrefix) {
      if(predictedWord == truePrefix) {
        // Exact match:  it's a perfect 'keep' suggestion.
        tuple.metadata.matchLevel = SuggestionSimilarity.exact;
        keepOption = toAnnotatedSuggestion(lexicalModel, tuple.prediction.sample, 'keep',  models.QuoteBehavior.noQuotes);

        // Indicates that this suggestion exists directly within the lexical
        // model as a valid suggestion.  (We actively display it if it's an
        // exact match, but hide it if not, only preserving it for reversions
        // if/when needed.)
        keepOption.matchesModel = true;
        Object.assign(tuple.prediction.sample, keepOption);
        keepOption = tuple.prediction.sample as Outcome<Keep>;
      } else if(keyCased(predictedWord) == lowercasedPrefix) {
        // Case-insensitive match.  No diacritic differences; the ONLY difference is casing.
        tuple.metadata.matchLevel = SuggestionSimilarity.sameText;
      } else if(keyed(predictedWord) == keyedPrefix) {
        // Diacritic-insensitive / exact-key match.
        tuple.metadata.matchLevel = SuggestionSimilarity.sameKey;
      } else {
        tuple.metadata.matchLevel = SuggestionSimilarity.none;
      }
    } else {
      tuple.metadata.matchLevel = SuggestionSimilarity.none;
    }
  }

  // If we already have a keep option, we're done!  Return and move on.
  //
  // No actual 'keep' needed if the current context token is empty, so we say we
  // have a 'keep' for that case, even though there isn't really one.
  return !!(keepOption || truePrefix == '');
}

/**
 * Generates metadata for a new 'keep' suggestion based solely upon the existing
 * context.
 *
 * This method is designed for use when no appropriate 'keep' suggestion was
 * generated by the correction-search process.
 * @param lexicalModel
 * @param context
 * @param trueInput
 * @returns
 */
export function createDefaultKeep(
  lexicalModel: LexicalModel,
  context: Context,
  trueInput: ProbabilityMass<Transform>
): CorrectionPredictionTuple {
  const { sample: inputTransform, p: inputTransformProb } = trueInput;
  const wordbreak = determineModelWordbreaker(lexicalModel);

  const postContext = models.applyTransform(inputTransform, context);
  const truePrefix = wordbreak(postContext);

  // Generate a full-word 'keep' replacement like other suggestions when one is not otherwise
  // produced; we want to replace the full token in the same manner used for other suggestions.
  const basePrefixLength = KMWString.length(truePrefix) - KMWString.length(inputTransform.insert) + inputTransform.deleteLeft;
  const keepTransform = {
    insert: truePrefix,
    deleteLeft: basePrefixLength
  };

  let keepSuggestion = models.transformToSuggestion(keepTransform);
  // This is the one case where the transform doesn't insert the full word; we need to override the displayAs param.
  keepSuggestion.displayAs = truePrefix;

  let keepOption = toAnnotatedSuggestion(lexicalModel, keepSuggestion, 'keep');
  if(inputTransform.id !== undefined) {
    keepOption.transform.id = inputTransform.id;
  }
  keepOption.matchesModel = false;

  // Insert our synthetic keepOption as a prediction tuple.
  return {
    // Product of the two p's below.
    totalProb: inputTransformProb * MAX_PROB,
    prediction: {
      sample: keepOption,
      // We always show the keep option if it doesn't directly match,
      // so max probability is fine.
      p: MAX_PROB,
    },
    correction: {
      sample: truePrefix,
      p: inputTransformProb * MAX_PROB
    },
    metadata: {
      preservationTransform: null,
      matchLevel: SuggestionSimilarity.exact,
      rawEditCount: KMWString.length(truePrefix),
      predictionLength: 0
    }
  };
}

/**
 * This function may be used to prevent auto-selection/auto-correct from applying in
 * unexpected ways.  For example, when typing numbers in English, we don't expect
 * '5' to auto-correct to '5th' just because there are no pure-number entries in
 * the lexicon rooted on '5'.
 * @param correction
 * @returns
 */
export function correctionValidForAutoSelect(correction: string) {
  let chars = [...correction];

  // If the _correction_ - the actual, existing text - does not include any letters,
  // then predictions built upon it should not be considered valid for auto-correction.
  for(let c of chars) {
    // Found even one letter?  We'll consider it valid.
    switch(searchForProperty(c.codePointAt(0))) {
      case WordBreakProperty.ALetter:
      case WordBreakProperty.Hebrew_Letter:
      case WordBreakProperty.Katakana:
        return true;
      default:
    }
  }

  // Only reached when the correction has nothing that passes as a letter in-context.
  // (MidLet and MidNumLet only count when there are adjacent letters.)
  return false;
}

export function predictionAutoSelect(suggestionDistribution: CorrectionPredictionTuple[]) {
  if(suggestionDistribution.length == 0) {
    return;
  }

  const keepOption = suggestionDistribution[0].prediction.sample as Outcome<Keep>;
  if(keepOption.tag == 'keep' && keepOption.matchesModel) {
    // Do not auto-select 'keep' suggestions'; there's no need to apply them.
    //
    // Do, however, block auto-selection of any other suggestions if we would
    // have auto-selected the 'keep'; even if it is comparatively unlikely /
    // low-frequency, we 'keep' the current context.
    return;
  } else if(suggestionDistribution.length == 1) {
    return;
  }

  suggestionDistribution = suggestionDistribution.slice(1);

  if(suggestionDistribution.length == 1) {
    // Prevent auto-acceptance when the root doesn't meet validation criteria.
    if(!correctionValidForAutoSelect(suggestionDistribution[0].correction.sample)) {
      return;
    }

    // Mark for auto-acceptance; there are no alternatives.
    suggestionDistribution[0].prediction.sample.autoAccept = true;
    return;
  }

  // Is it reasonable to auto-accept any of our suggestions?
  const bestSuggestion = suggestionDistribution[0];

  const baseCorrection = bestSuggestion.correction.sample;
  if(baseCorrection.length == 0) {
    // If the correction is rooted on an empty root, there's no basis for
    // auto-correcting to this suggestion.
    return;
  }

  // If we allow an option to allow same-key suggestions to replace context automatically
  // - such as replacing `cant` with `can't` if the latter is much more frequent -
  // we may wish to group matchLevel values below by 'mapping' them with an appropriate
  // function.  (Both on the next line and within the reduce functor.)
  const bestSuggestionTier = bestSuggestion.metadata.matchLevel;

  // compare best vs other probabilities of compatible tier.
  const probSum = suggestionDistribution
    .filter((s) => (s.metadata.predictionLength ?? 0) <= (bestSuggestion.metadata.predictionLength ?? 0))
    .filter((s) => (s.metadata.rawEditCount ?? 0) <= (bestSuggestion.metadata.rawEditCount ?? 0))
    .reduce((accum, current) => {
    // If the suggestion is from a different similarity tier, do not count it against
    // the required auto-select probability ratio threshold.  That threshold should
    // only apply within the suggestion's tier.
    return accum + (current.metadata.matchLevel == bestSuggestionTier ? current.totalProb : 0)
  }, 0);
  const proportionOfBest = bestSuggestion.totalProb / probSum;
  if(proportionOfBest < AUTOSELECT_PROPORTION_THRESHOLD) {
    return;
  }

  if(!correctionValidForAutoSelect(bestSuggestion.correction.sample)) {
    return;
  }

  // compare correction-cost aspects?  We disable if the base correction is lower than best,
  // but should we do other comparisons too?

  bestSuggestion.prediction.sample.autoAccept = true;
}

/**
 * Given a set of generated + pre-processed suggestions + their associated
 * corrections, this method generates the final, published form for each
 * suggestion.
 *
 * Model-specific punctuation settings are applied during this process, as is
 * verbose logging about the influence of "correction" vs "lexicon-frequency"
 * per suggestion if enabled.  If this is a suggestion presented after
 * whitespace input, this function is also responsible for preserving that
 * whitespace.
 * @param deduplicatedSuggestionTuples The set of suggestions to finalize.
 * @param context The context to which suggestions will be applied.
 * @param inputTransform The actual text change to `context` that triggered the
 * prediction request (which may be replaced by a Suggestion in the future)
 * @returns
 */
export function finalizeSuggestions(
  lexicalModel: LexicalModel,
  deduplicatedSuggestionTuples: CorrectionPredictionTuple[],
  context: Context,
  inputTransform: Transform,
  verbose?: boolean
): Outcome<Suggestion | Keep>[] {
  const punctuation = determinePunctuationFromModel(lexicalModel);
  const tokenize = determineModelTokenizer(lexicalModel);

  const suggestions = deduplicatedSuggestionTuples.map((tuple) => {
    const prediction = tuple.prediction;

    // If this is a suggestion after any form of wordbreak input, make sure we preserve any components
    // from prior tokens!
    //
    // Note:  may need adjustment if/when supporting phrase-level correction.
    if(tuple.metadata.preservationTransform) {
      const presDL = tuple.metadata.preservationTransform.deleteLeft;
      const mergedTransform = models.buildMergedTransform(tuple.metadata.preservationTransform, prediction.sample.transform);
      // Any preserved delete-left is applied early because it directly affects the suggestion
      // root; we need to remove that preserved delete-left here.
      if(presDL > 0) {
        mergedTransform.deleteLeft -= presDL;
      }
      if(prediction.sample.transform.id !== undefined) {
        mergedTransform.id = prediction.sample.transform.id;
      }

      // Temporarily and locally drops 'readonly' semantics so that we can reassign the transform.
      // See https://www.typescriptlang.org/docs/handbook/release-notes/typescript-2-8.html#improved-control-over-mapped-type-modifiers
      let mutableSuggestion = prediction.sample as {-readonly [transform in keyof Suggestion]: Suggestion[transform]};

      // Assignment via by-reference behavior, as suggestion is an object
      mutableSuggestion.transform = mergedTransform;
    }

    if(!verbose) {
      return {
        ...prediction.sample,
        p: tuple.totalProb
      };
    } else {
      const sample: Outcome<Suggestion | Keep> = {
        ...prediction.sample,
        p: tuple.totalProb,
        "lexical-p": prediction.p,
        "correction-p": tuple.correction.p
      }

      return sample;
    }
  });

  if(punctuation.insertAfterWord !== "") {
    // Apply 'after word' punctuation and other post-processing, setting suggestion IDs.
    // We delay until now so that utility functions relying on the unmodified Transform may execute properly.
    suggestions.forEach((suggestion) => {
      // Valid 'keep' suggestions may have zero length; we still need to evaluate the following code
      // for such cases.

      // If we're mid-word, delete its original post-caret text.
      const tokenization = tokenize(context);
      if(tokenization && tokenization.caretSplitsToken) {
        // While we wait on the ability to provide a more 'ideal' solution, let's at least
        // go with a more stable, if slightly less ideal, solution for now.
        //
        // A predictive text default (on iOS, at least) - immediately wordbreak
        // on suggestions accepted mid-word.
        suggestion.appendedTransform = {
          insert: punctuation.insertAfterWord,
          deleteLeft: 0
        };

        // Do we need to manipulate the suggestion's transform based on the current state of the context?
      } else if(!context.right) {
        suggestion.appendedTransform = {
          insert: punctuation.insertAfterWord,
          deleteLeft: 0
        };
      } else if(punctuation.insertAfterWord != '') {
        if(context.right.indexOf(punctuation.insertAfterWord) != 0) {
          suggestion.appendedTransform = {
            insert: punctuation.insertAfterWord,
          deleteLeft: 0
          };
        }
      }
    });
  };

  return suggestions;
}

export function toAnnotatedSuggestion(
  lexicalModel: LexicalModel,
  suggestion: Suggestion,
  annotationType: SuggestionTag,
  quoteBehavior?: models.QuoteBehavior
): Suggestion;
export function toAnnotatedSuggestion(
  lexicalModel: LexicalModel,
  suggestion: Suggestion,
  annotationType: 'keep',
  quoteBehavior?: models.QuoteBehavior
): Keep;
export function toAnnotatedSuggestion(
  lexicalModel: LexicalModel,
  suggestion: Suggestion,
  annotationType: 'revert',
  quoteBehavior?: models.QuoteBehavior
): Reversion;
export function toAnnotatedSuggestion(
  lexicalModel: LexicalModel,
  suggestion: Suggestion,
  annotationType: SuggestionTag,
  quoteBehavior: models.QuoteBehavior = models.QuoteBehavior.default
): Suggestion | Keep | Reversion {
  // A method-internal 'import' of the enum.
  let QuoteBehavior = models.QuoteBehavior;
  const punctuation = determinePunctuationFromModel(lexicalModel);

  let defaultQuoteBehavior = QuoteBehavior.noQuotes;
  if(annotationType == 'keep' || annotationType == 'revert') {
    defaultQuoteBehavior = QuoteBehavior.useQuotes;
  }

  const result: Suggestion = {
    transform: suggestion.transform,
    displayAs: QuoteBehavior.apply(quoteBehavior, suggestion.displayAs, punctuation, defaultQuoteBehavior),
    tag: annotationType,
  };

  if(suggestion.appendedTransform) {
    result.appendedTransform = suggestion.appendedTransform;
  }

  if(suggestion.transform.id !== undefined) {
    result.transform.id = suggestion.transform.id;
  }

  return result;
}

/**
 * For applicable scenarios, this mutates the passed-in suggestion array by
 * prepending a predictive-text reversion that restores the context to a prior
 * state.  Otherwise, it leaves the suggestion array unaltered.
 * @param suggestions
 * @param transitionToRevert
 * @returns
 */
export function prependReversion(suggestions: Suggestion[], transitionToRevert: TransitionReversionView) {
  if(transitionToRevert) {
    const reversion = transitionToRevert.reversion;
    if(reversion) {
      if(suggestions[0]?.tag == 'keep') {
        const appliedId = -reversion.id;
        const appliedSuggestion = transitionToRevert.final.suggestions.find((s) => s.id == appliedId);
        // If the selected suggestion was itself a `keep`, we don't need a
        // reversion.  They'd do the same thing.
        if(appliedSuggestion.tag != 'keep') {
          const keep = suggestions.shift();
          suggestions.unshift(reversion);
          suggestions.unshift(keep);
        }
      } else {
        suggestions.unshift(reversion);
      }
    }
  }

  return suggestions;
}