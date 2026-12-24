# MLB ABS Challenge Impact Analysis

**Trevor Hammond · R · March 25 – August 20, 2026 schedule window**

[View the complete ABS Challenge Impact Analysis](https://trevorahammond.github.io/abs.html)

Edgar Quero won 34 of 68 eligible challenges. Tyler Stephenson won 62 of 82. Yet Quero accumulated slightly more estimated win probability across those attempts, **104.0 versus 100.8 percentage points**. His reversals averaged 3.06 points each, nearly double Stephenson’s 1.63.

I analyzed 6,060 Automated Ball-Strike challenges across 1,428 games to measure how much a reversal mattered in its game situation.

## Results

Of 6,060 attempts, 3,225 succeeded (53.2%). For win probability comparisons I restricted both upheld and overturned challenges to the 5,522 attempts with a pre-pitch margin of five runs or fewer. The other 538 attempts remain in the overall success-rate sample.

| Challenging side | Eligible attempts | Overturned | Mean AIS per attempt | Mean AIS per reversal |
|---|---:|---:|---:|---:|
| Defense | 2,951 | 58.52% | 1.09 | 1.86 |
| Offense | 2,571 | 47.96% | 0.95 | 1.97 |

Successful offensive challenges had a slightly bigger payoff. The defense won often enough to gain more per attempt. The combined average was **1.02 points per attempt**.

![Impact and success by challenging side](figures/01_offense_defense.png)

### Full counts carried the most impact

At 3–2, a reversal can turn a strikeout into a walk. Defensive challenges averaged 2.75 points at a full count versus 0.51 at 0–0. Offensive challenges averaged 2.25 versus 0.46. These comparisons describe the pitches players chose to challenge.

![Average AIS by count and side](figures/06_count_impact.png)

### Game situation matters

In the ninth inning, eligible challenges averaged about 2.0 points in tied or one-run games and about 0.2 points with a four- or five-run margin. A useful video review would pair high-impact full-count challenges with similar pitches that went unchallenged.

![AIS by inning and score margin](figures/11_inning_impact.png)

[Player results](figures/player_leaderboard.csv) · [Team results](figures/team_leaderboard.csv) · [Side comparison](figures/side_summary.csv) · [All 11 charts](figures/)

## Measuring impact

**ABS Impact Score (AIS) = 100 × (reviewed-call win probability − original-call win probability)**

Both estimates use the challenging team’s perspective. A shift from 48% to 51% adds three points. Upheld calls earn zero immediate impact. Total AIS sums percentage-point changes across pitches and cannot be interpreted as observed wins. In the CSVs, use `wp_challenges` and `wp_success_rate` for comparisons with AIS. The unprefixed measures cover all challenges.

I reconstructed the original and reviewed counts and accounted for forced advances, runs, third outs and changes of side. Extra innings use the inning-10 lookup. The analysis uses MLB StatsAPI game feeds and Baseball Savant Game Strategy Explorer win probabilities. A separate count-specific run expectancy table is embedded in [the analysis](R/06_analysis.R). Its original source and reference period still need confirmation. AIS uses the win probability lookup independently of those run expectancy values.

### Why one successful challenge had negative AIS

In a tied bottom of the tenth with one out and a runner on third, Miami’s Esteury Ruiz turned a called strike into a walk. The estimated probability of winning went from 83.3% at a full count to 82.4% with runners on first and third and a new hitter. I retained the resulting −0.9 AIS. A double play became possible, but these estimates cannot establish why the modeled probability declined.

## Data checks

The first extraction inferred occupancy from runner movement records. That missed stationary runners and sometimes treated a runner’s earlier base as their current position. I reconstructed each state from the previous plate appearance and earlier events, including substitutions, automatic runners and multiple advances on one event.

In the original audit, base occupancy changed for 2,056 pitches and the score changed for 12. All 6,060 states were resolved. Eight pitches required a unique contextual match after IDs changed. The [76 regression cases](tests/expected_states.csv) use a separate replay of the same feed records. They check implementation consistency, not independent source accuracy.

The rankings reflect opportunities, sample size and leverage. Evaluating decision quality would also require unchallenged pitches, the likelihood of reversal and the future cost of losing a challenge.

## Running the project

See [RUNNING.md](RUNNING.md) for the offline path, full data rebuild, validation and output locations. The figures and summary tables here come from the original validated analysis. The offline analysis, validation, and visualization workflow was successfully executed using reconstructed data inputs. A complete rebuild from live MLB and Baseball Savant sources has not yet been verified.
