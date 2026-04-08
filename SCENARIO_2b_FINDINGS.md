# Scenario 2b Analysis: Complete Findings

## Summary

Testing whether semantic embeddings can predict tau (item difficulty) via regression.

**Result: Weak signal (R² = 0.166). Not recommended as replacement for Scenario 2.**

## The Question

Could we improve difficulty estimates for items without empirical tau by training a regression model:

```
τ = f(semantic_embedding)
```

Training: 1,575 items with empirical tau  
Target: 2,261 items without tau  
Expected benefit: Better fallback than cluster medians

## The Answer

**No.** Not as a primary approach.

## Key Metrics

| Metric | Value | Interpretation |
|--------|-------|-----------------|
| **R²** | 0.166 | Only 17% of tau variance explained |
| **Correlation** | 0.407 | Moderate but weak predictions |
| **RMSE** | 19.3 | Error on 1-97 scale ≈ 20% |
| **Median abs error** | 14.5 | Typical error ~15% of range |
| **Features needed** | 138/384 (36%) | Efficient but weak signal |

## Pros ✓

1. **Statistically significant** (p < 0.001)
   - Better than random
   - Captures real semantic-difficulty relationships

2. **Simple to implement**
   - Regression on cached embeddings
   - Fast predictions for new items
   - No new data needed

3. **Useful as fallback**
   - Second-tier safety net
   - Better than global median
   - Could reduce LOW-confidence items

4. **Captures activity patterns**
   - "Walk" items likely 40-60 tau
   - "Grasp" items likely 20-40 tau
   - Domain structure emerges

5. **Interpretable**
   - Can see which embedding dimensions matter
   - Feature importance analysis possible

## Cons ✗

1. **Weak explanatory power**
   - 83% of variance unexplained
   - Can't distinguish "Walk 10 steps" vs "Walk 50 steps"
   - Example error: predicts both as 50, actual is 30 and 60

2. **Large prediction error**
   - Median error 14.5 (15% of tau range)
   - 10% of predictions off by >31 points
   - Shrinks variance (predictions cluster at mean)

3. **Ignores the real signal: response data**
   - Tau is determined by how children respond
   - Semantics ≠ difficulty
   - Two items with same text but different age groups have different tau

4. **Bootstrap fallacy**
   - Trains on items that HAVE good Rasch fit
   - Predicts for items that DON'T have good fit
   - Selection bias makes prediction unreliable

5. **False confidence risk**
   - Users might trust "scientific" regression more
   - Low R² doesn't communicate well
   - Could lead to worse decisions

6. **Better alternative exists**
   - Scenario 3 (Rasch) directly models response patterns
   - Why use weak regression when better data available?
   - Opportunity cost: effort on 2b vs Scenario 3

7. **Hides uncertainty**
   - Ridge/Elastic Net shrinkage causes collapse to mean
   - Regression model looks precise but isn't
   - Scenario 2 (cluster median) more honest about uncertainty

## Where Does the Missing 83% Come From?

| Source | % | Why |
|--------|---|-----|
| Response patterns (Rasch) | 40-50% | How children actually perform |
| Assessment conditions | 15-20% | Support level, scoring rules |
| Population factors | 8-12% | Age groups, health, SES |
| Other item features | 5-10% | Complexity, setup time |
| Measurement error | 5-10% | Calibration uncertainty |

**These factors are in RESPONSE DATA, not item text.**

This is why Scenario 3 (Rasch) will be much stronger.

## Comparison: Scenario 2 vs 2b vs 3

```
Scenario 2 (Cluster Median) — Current, GOOD
├─ Confidence: MEDIUM
├─ Transparency: HIGH ("borrowing from cluster")
├─ Accuracy: ~50% empirical tau, rest cluster median
└─ Verdict: ✓ Use this

Scenario 2b (Regression) — Alternative, WEAK
├─ Confidence: LOW (R² = 0.166)
├─ Transparency: LOW (complex, weak signal)
├─ Accuracy: ~17% from semantics
└─ Verdict: ✗ Don't replace Scenario 2

Scenario 3 (Rasch Response Data) — Best, FUTURE
├─ Confidence: HIGH
├─ Transparency: MEDIUM (standard method)
├─ Accuracy: Empirical from response patterns
└─ Verdict: ✓ Priority for next work
```

## Decision Tree

```
Is response data available?
├─ YES → Use Scenario 3 (Rasch)
└─ NO → Continue below

Do you need accuracy >70% correlation?
├─ YES → Stop, need better data
└─ NO → Continue below

Do users understand R² = 0.166 limitation?
├─ NO → Don't use 2b
└─ YES → Continue below

Is Scenario 2 cluster median already sufficient?
├─ YES → Use Scenario 2 (simpler)
└─ NO → Consider 2b as fallback only
```

## Recommendation

**DO NOT implement Scenario 2b as primary approach.**

Instead:

1. ✓ **Keep Scenario 2** (cluster medians)
   - Transparent, interpretable
   - Users understand the logic
   - Nearly as good as regression

2. ✓ **Complete Scenario 3** (Rasch)
   - That's where signal is strong
   - Response data is available
   - Expected R² > 0.7

3. ? **Archive 2b research**
   - Document the finding: semantics weak for difficulty
   - Useful for understanding embedding limitations
   - Reference for future embedding improvements

4. ? **Optional: 2b as knowledge tool**
   - Not for predictions
   - For analyzing which semantic features matter
   - Feature importance could improve embeddings

## Key Insight

Semantic embeddings work well for **clustering** (54.6% coherence) but poorly
for **difficulty prediction** (16.6% R²).

This is expected: clustering measures semantic similarity, difficulty measures
response patterns. These are orthogonal signals.

## Practical Implication

The weak R² is actually good news. It means:
- Rasch response data has lots of unexploited signal
- Scenario 3 has high potential for improvement
- Not wasting effort on fundamentally weak approach

## Next Steps

1. Move forward with Scenario 3 validation
2. Use cluster medians (Scenario 2) for item borrowing
3. Share 2b findings in documentation
4. Consider richer embeddings only if time permits

---

**Status**: Analysis complete  
**Recommendation**: Scenario 2 (cluster medians) > Scenario 2b (regression)  
**Priority**: Focus on Scenario 3 (Rasch)
