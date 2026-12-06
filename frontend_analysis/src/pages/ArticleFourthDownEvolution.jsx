/**
 * ArticleFourthDownEvolution.jsx -- "The Evolution of Going For It" (working title).
 *
 * Purpose: site rendering of Cam's draft article on 4th-down decision-making
 * trends 2015-2026. Prose is copied verbatim from the draft (not edited here --
 * Cam asked for tables/visuals only, no writing changes yet). Tables/chart data
 * come from docs/eda_outputs/fourth_down_trends/ and docs/eda_outputs/fourth_down_trends/is_it_working/
 * (already computed this session, not recalculated here -- the numbers are
 * hand-transcribed into the JS data below, matching those CSVs exactly).
 * Not yet linked from the navbar or the home page's FeaturedArticle slot --
 * reachable directly at #article-4th-down-evolution for review.
 */

const COMEBACKS = [
  { season: 2016, week: 6, team: 'HOU', opp: 'IND', deficit: 14, clock: '2:51', dd: '2nd & 7', ball: 'Opp 10', qb: 'B.Osweiler', final: '26–23 W' },
  { season: 2017, week: 11, team: 'NO', opp: 'WAS', deficit: 15, clock: '2:56', dd: '2nd & 3', ball: 'Opp 3', qb: 'D.Brees', final: '34–31 W' },
  { season: 2018, week: 11, team: 'PIT', opp: 'JAX', deficit: 10, clock: '2:36', dd: '1st & 10', ball: 'Opp 11', qb: 'B.Roethlisberger', final: '20–16 W' },
  { season: 2020, week: 2, team: 'DAL', opp: 'ATL', deficit: 9, clock: '2:57', dd: '1st & 10', ball: 'Own 24', qb: 'D.Prescott', final: '40–39 W' },
  { season: 2020, week: 7, team: 'ARI', opp: 'SEA', deficit: 10, clock: '2:57', dd: '1st & 10', ball: 'Opp 19', qb: 'K.Murray', final: '37–34 W' },
  { season: 2020, week: 13, team: 'DET', opp: 'CHI', deficit: 10, clock: '2:45', dd: '2nd & 5', ball: 'Opp 38', qb: 'M.Stafford', final: '34–30 W' },
  { season: 2023, week: 14, team: 'TEN', opp: 'MIA', deficit: 14, clock: '3:00', dd: '1st & 10', ball: 'Opp 34', qb: 'W.Levis', final: '28–27 W' },
  { season: 2025, week: 16, team: 'CHI', opp: 'GB', deficit: 10, clock: '2:48', dd: '3rd & 4', ball: 'Opp 25', qb: 'C.Williams', final: '22–16 W' },
];

const SEASONS = [
  { season: '2015', n: 3999, go: 12.6, punt: 63.6, fg: 23.8, best: 29.9, wrong: 9.6, regret: 1.42 },
  { season: '2016', n: 3886, go: 12.8, punt: 62.4, fg: 24.9, best: 30.3, wrong: 9.2, regret: 1.40 },
  { season: '2017', n: 4019, go: 12.8, punt: 63.0, fg: 24.3, best: 30.6, wrong: 9.1, regret: 1.36 },
  { season: '2018', n: 3775, go: 15.0, punt: 61.3, fg: 23.8, best: 32.7, wrong: 7.7, regret: 1.23 },
  { season: '2019', n: 3796, go: 16.4, punt: 59.0, fg: 24.7, best: 32.7, wrong: 7.2, regret: 1.22 },
  { season: '2020', n: 3592, go: 19.1, punt: 55.4, fg: 25.5, best: 32.6, wrong: 6.2, regret: 1.14 },
  { season: '2021', n: 3978, go: 20.8, punt: 54.9, fg: 24.4, best: 32.8, wrong: 6.4, regret: 1.14 },
  { season: '2022', n: 4067, go: 18.9, punt: 56.3, fg: 24.8, best: 35.4, wrong: 7.7, regret: 1.24 },
  { season: '2023', n: 4221, go: 19.7, punt: 55.7, fg: 24.6, best: 34.6, wrong: 6.7, regret: 1.12 },
  { season: '2024', n: 3995, go: 20.4, punt: 53.0, fg: 26.6, best: 35.8, wrong: 7.4, regret: 1.17 },
  { season: '2025', n: 3995, go: 23.3, punt: 51.1, fg: 25.6, best: 36.4, wrong: 6.6, regret: 1.13 },
  { season: '2026*', n: 1914, go: 19.6, punt: 53.2, fg: 27.2, best: 36.2, wrong: 6.4, regret: 1.18 },
];

const TOP10 = [
  { rank: 1, season: 2023, team: 'SF', coach: 'Kyle Shanahan', regret: 0.697, winpct: 0.706 },
  { rank: 2, season: 2020, team: 'CLE', coach: 'Kevin Stefanski', regret: 0.703, winpct: 0.688 },
  { rank: 3, season: 2022, team: 'BUF', coach: 'Sean McDermott', regret: 0.707, winpct: 0.812 },
  { rank: 4, season: 2024, team: 'BAL', coach: 'John Harbaugh', regret: 0.714, winpct: 0.706 },
  { rank: 5, season: 2016, team: 'NE', coach: 'Bill Belichick', regret: 0.717, winpct: 0.875 },
  { rank: 6, season: 2020, team: 'GB', coach: 'Matt LaFleur', regret: 0.728, winpct: 0.812 },
  { rank: 7, season: 2016, team: 'ATL', coach: 'Dan Quinn', regret: 0.733, winpct: 0.688, hl: true },
  { rank: 8, season: 2022, team: 'PHI', coach: 'Nick Sirianni', regret: 0.739, winpct: 0.824 },
  { rank: 9, season: 2021, team: 'ARI', coach: 'Kliff Kingsbury', regret: 0.761, winpct: 0.647 },
  { rank: 10, season: 2024, team: 'IND', coach: 'Shane Steichen', regret: 0.766, winpct: 0.471 },
];

const BOTTOM10 = [
  { rank: 343, season: 2015, team: 'ATL', coach: 'Dan Quinn', regret: 1.802, winpct: 0.500, hl: true },
  { rank: 344, season: 2015, team: 'IND', coach: 'Chuck Pagano', regret: 1.811, winpct: 0.500 },
  { rank: 345, season: 2015, team: 'PIT', coach: 'Mike Tomlin', regret: 1.814, winpct: 0.625 },
  { rank: 346, season: 2016, team: 'MIA', coach: 'Adam Gase', regret: 1.818, winpct: 0.625 },
  { rank: 347, season: 2015, team: 'CHI', coach: 'John Fox', regret: 1.889, winpct: 0.375 },
  { rank: 348, season: 2015, team: 'LAC', coach: 'Mike McCoy', regret: 1.893, winpct: 0.250 },
  { rank: 349, season: 2016, team: 'NYJ', coach: 'Todd Bowles', regret: 1.908, winpct: 0.312 },
  { rank: 350, season: 2022, team: 'NO', coach: 'Dennis Allen', regret: 1.942, winpct: 0.412 },
  { rank: 351, season: 2015, team: 'DAL', coach: 'Jason Garrett', regret: 1.975, winpct: 0.250 },
  { rank: 352, season: 2016, team: 'WAS', coach: 'Jay Gruden', regret: 2.005, winpct: 0.531 },
];

const QUARTILES = [
  { q: 'Q1 best', n: 88, range: '0.70–1.17', good: 95.3, winpct: 0.550, wins: 9.04, points: 403, ppg: 24.5 },
  { q: 'Q2', n: 88, range: '0.90–1.40', good: 93.5, winpct: 0.513, wins: 8.44, points: 379, ppg: 23.1 },
  { q: 'Q3', n: 88, range: '1.11–1.73', good: 91.3, winpct: 0.483, wins: 7.94, points: 368, ppg: 22.4 },
  { q: 'Q4 worst', n: 88, range: '1.26–2.00', good: 89.6, winpct: 0.454, wins: 7.48, points: 349, ppg: 21.2 },
];

const panelStyle = { marginBottom: '24px' };
const tableWrapStyle = { overflowX: 'auto', margin: '20px 0' };
const pStyle = { fontSize: '16px', lineHeight: 1.7, color: 'var(--text-secondary)', marginBottom: '20px', maxWidth: '760px' };

function DtTable({ children }) {
  return <div style={tableWrapStyle}><table className="tactical-table" style={{ minWidth: '640px' }}>{children}</table></div>;
}

function VerdictCard() {
  return (
    <div className="panel" style={{ ...panelStyle, background: '#f3f1e8', padding: '12px' }}>
      <img src="/article_assets/minn_verdict_card.png" alt="4th down analyzer output for the Minnesota state: toss-up, Go 0.38% vs Punt 0.14%, break-even 5.96%" style={{ width: '100%', borderRadius: '4px', display: 'block' }} />
    </div>
  );
}

function RankTable({ rows }) {
  return (
    <DtTable>
      <thead><tr><th>Rank (of 352)</th><th>Season</th><th>Team</th><th>Coach</th><th>Mean regret</th><th>Win%</th></tr></thead>
      <tbody>
        {rows.map((r, i) => (
          <tr key={i} style={r.hl ? { background: 'var(--accent-orange-bg)', fontWeight: 700 } : undefined}>
            <td>{r.rank}</td><td>{r.season}</td><td>{r.team}</td><td>{r.coach}</td>
            <td>{r.regret.toFixed(3)}</td><td>{r.winpct.toFixed(3)}</td>
          </tr>
        ))}
      </tbody>
    </DtTable>
  );
}

function ArticleFourthDownEvolution() {
  return (
    <div style={{ maxWidth: '1040px', margin: '0 auto' }}>
      <div style={{ marginBottom: '8px' }}>
        <span className="badge badge-orange">Draft &middot; for review</span>
      </div>
      <h1 style={{ fontSize: '38px', marginBottom: '8px' }}>The Evolution of Going For It</h1>
      <p style={{ fontSize: '13px', color: 'var(--text-muted)', marginBottom: '32px', paddingBottom: '20px', borderBottom: '1px solid var(--border-color)' }}>
        DRAFT &mdash; title is a placeholder, not yet published
      </p>

      <p style={pStyle}>
        The last ten years have seen a large change in how the game of football is being played at the highest level. More and more teams and coaches have been implementing &ldquo;analytics&rdquo; into their decision making process. This has led to an increase in coaches making the best decision in any given situation. However, not every team, coach or player subscribes to this idea. Part of the inspiration for this article and what will hopefully become a series of articles&nbsp; was a game I was watching a couple of weeks ago, a college game between UCLA and University of Minnesota. The game state in question is shown below.
      </p>

      <div className="panel" style={{ ...panelStyle, background: '#f3f1e8', padding: '12px' }}>
        <img src="/article_assets/minnesota_last_stand.png" alt="Minnesota's Last Stand game-state graphic" style={{ width: '100%', borderRadius: '4px', display: 'block' }} />
      </div>

      <p style={pStyle}>When we put the state into the 4th down analyzer we get the following decision</p>

      <VerdictCard />

      <p style={pStyle}>
        The only reason this is reading as a toss up is because the algorithm is not going to give a 0% Win Probability until the game is mathematically over. You can see based on the output that even though we are classifying this as a toss up the conversion chance for the golden gophers needs to be &lt;3% in order for Punting to be the best decision mathematically. In practice even if you know basically nothing about sports or football you know that punting effectively ends the game. In the NFL since 2015 there have 740 teams down 2 scores with the ball and less than 3 minutes on the clock, a similar situation to Minnesota. In those games 8 of them came back to win the game. You can see a complete list below with the exact situations.
      </p>

      <DtTable>
        <thead><tr><th>Season</th><th>Week</th><th>Team</th><th>Opp</th><th>Deficit</th><th>Clock</th><th>Down &amp; dist.</th><th>Ball on</th><th>QB</th><th>Final</th></tr></thead>
        <tbody>
          {COMEBACKS.map((r, i) => (
            <tr key={i}>
              <td>{r.season}</td><td>Wk {r.week}</td><td>{r.team}</td><td>{r.opp}</td><td>{r.deficit}</td>
              <td>{r.clock}</td><td>{r.dd}</td><td>{r.ball}</td><td>{r.qb}</td><td>{r.final}</td>
            </tr>
          ))}
        </tbody>
      </DtTable>

      <p style={pStyle}>
        I know they are not all perfect comps and most of these teams were already in opponents territory and two of these teams scored on the next play. But it is possible, done at a 1% clip. I digress. With decisions like the Minnesota one being made we can see that analytics is not everywhere at the highest level. I am not even sure this was an analytics issue but that is a conversation for another day.
      </p>

      <p style={pStyle}>
        Before jumping into this I want to discuss why this issue is not as clear cut as just following the numbers. There are two main points why we cant just say well this teams win probability jumps from 32.8 to 33.4 so they should go for it every time. No.
      </p>

      <p style={pStyle}>
        1. Team Style, at the start of every year the coaching staff of a team will decide many of their teams stylistic components. Base offense, base defense, blitz percentage, run heavy, pass heavy, etc etc etc. One of these ideas is how aggressive they are going to be. If you get into a room and tell your team I know the math says that we should go for it in these situations but we are not going to do it for reasons x, y and z. That is completely reasonable (Up to a point) and the opposite is also true. If you tell them hey I know the math says not to go for it in these scenarios but we are going to go for it for reason a, b and c that is also completely reasonable (again up to a point). The concept is to create a culture, a style that the players are comfortable with and buy into that ultimately makes them play better.&nbsp;
      </p>

      <p style={pStyle}>
        2. Talent: the model intentionally does not take any player or coach into account. When evaluating the situations we want it to be completely independent of any talent based arguments like player and coach abilities. This gives the most unbiased look at the plays and situations. Naturally teams with more talent are going to for it more and probably be successful more. This doesnt really tell us anything. If you are the Bills with Josh Allen you should be going for it on every 4th and 1. And really both 3rd and 1 and 4th and 1 should be same call, Tush Push. Additionally lets say you are a bad team with a bad or average QB. In a game you just want to know what the numbers say on that play, in that scenario. In a sample size of 1 anything can happen. Now these chained over the course of a game, season or career will eventually get to an accurate average but you need to make the best decision given the state then apply your talent modifiers to that decision.
      </p>

      <p style={pStyle}>
        Alright with that out of the way how can we be sure that analytics and math is having an impact on NFL decision making? Well, we can check. In 2015 the &ldquo;Go for it&rdquo; percentage was at 12.6% and last year it was up to nearly double at 23.3 and this year it is at 19.6. Which I expect to go up as we approach the end of the season. The punt rate is down nearly the same amount the go for it amount is up (Not the same because kickers are getting better at making longer field goals). Again showcasing that teams are more likely to be going for it on fourth down (Show data).
      </p>

      <div className="panel" style={panelStyle}>
        <img src="/article_assets/go_punt_fg_dark.png" alt="Chart: coach go/punt/field-goal rate by season, 2015-2026" style={{ width: '100%', display: 'block' }} />
      </div>

      <p style={pStyle}>
        Meanwhile our model has stayed relatively consistent in its recommendations on whether or not to punt, kick or go. According to our model coaches have steadily been making the best decision more often and been making the wrong decision at nearly half the rate they were in 2015 at 6.4% vs the 9.6 in 2015. The full table for 2015 through week 8 in 2026 is below.
      </p>

      <DtTable>
        <thead><tr><th>Season</th><th>4th downs</th><th>Go%</th><th>Punt%</th><th>FG%</th><th>Best%</th><th>Wrong%</th><th>Mean regret (pts)</th></tr></thead>
        <tbody>
          {SEASONS.map((r, i) => (
            <tr key={i}>
              <td>{r.season}</td><td>{r.n}</td><td>{r.go.toFixed(1)}%</td><td>{r.punt.toFixed(1)}%</td><td>{r.fg.toFixed(1)}%</td>
              <td>{r.best.toFixed(1)}%</td><td>{r.wrong.toFixed(1)}%</td><td>{r.regret.toFixed(2)}</td>
            </tr>
          ))}
        </tbody>
      </DtTable>
      <p style={{ fontSize: '12px', color: 'var(--text-muted)', fontStyle: 'italic', marginTop: '-12px', marginBottom: '20px' }}>
        *2026 through the sample pulled for this article (roughly week 10, season in progress).
      </p>

      <p style={pStyle}>
        As a whole the decision making is getting better or at least getting to be more in line with our model which optimizes for win probability. But is it working? The short answer is yes. The longer answer is it&rsquo;s complicated. The below table shows teams ranked by their decision making process and the correlation to scoring more points and getting more wins.
      </p>

      <DtTable>
        <thead><tr><th>Quartile</th><th>Team-seasons</th><th>Mean regret range</th><th>Good%</th><th>Avg win%</th><th>Avg wins/season</th><th>Avg points/season</th><th>Avg points/game</th></tr></thead>
        <tbody>
          {QUARTILES.map((r, i) => (
            <tr key={i}>
              <td>{r.q}</td><td>{r.n}</td><td>{r.range}</td><td>{r.good.toFixed(1)}%</td>
              <td>{r.winpct.toFixed(3)}</td><td>{r.wins.toFixed(2)}</td><td>{r.points}</td><td>{r.ppg.toFixed(1)}</td>
            </tr>
          ))}
        </tbody>
      </DtTable>

      <p style={pStyle}>
        You can see the results are pretty clear as teams are scoring more and winning more when they are making the correct decision on 4th down more often. Makes intuitive sense. Digging in a bit more we can see that teams in more recent seasons appear in the first quartile of decision makers more often. In fact much more often. 2025 saw the 14 teams appear in the Q1 the most of any year followed closely by 2021 (13) and 2020+2023 (12 each). Those years, unsurprisingly, saw the least teams in the overall Q4 with 2023 (1, Pete Carroll Seahawks 292/352), 2020 (3), 2025 (4) and both 2108 and 2021 (5). On the other side of the coin 2015, 2016 and 2017 all had the most teams in Q4 and the least in Q1 with their Q4/Q1 ratios being 2015: 14/3 2016: 15/3 and 2017:16/4. So this might not convince you its working (it should because it shows more teams are doing it) but if it doesn&rsquo;t here are a couple of examples in favor of the improved fourth down decision making being better for the teams.
      </p>

      <div className="panel" style={panelStyle}>
        <img src="/article_assets/quartile_counts_dark.png" alt="Chart: Q1 vs Q4 team counts by season, 2015-2025" style={{ width: '100%', display: 'block' }} />
      </div>

      <p style={pStyle}>
        1. The Falcons have an entry in both the overall top and bottom 10. Their bottom 10 is exactly 10th worst and it was in 2015.&nbsp; They started off hot going 6-1 and they were 6-3 before their bye week. They went 2-5 after the bye to finish 8-8. They scored a 333 points which averages out to 20.8. The very next year in 2016 after minimal coaching and player changes they finished with the 7th best 4th down decision making season. Of course there were some minor coaching and player changes but Dan Quinn still the head coach and Matt Ryan still the QB and this was Kyle Shanahan's last year as OC before taking the Niners HC job. They went 11 and 5 grabbing the second seed in the NFC for a first round by and then cruised by the Seahawks and Packers scoring 36 and 44 respectively before winni&hellip; well almost winning the superbowl against the Patriots (Sorry but not really Falcons fans). They scored 540 points in 2016 (3rd best&nbsp; in our research period behind the 2018 chiefs and 2023 Lions) that year averaging out to 33.8 (2nd best behind the aforementioned 2018 Chiefs). Since that 2015 season Dan Quinn has been an NFL coach in 6 other season, Never scoring in Q4 again, and only once in Q3. As for Shanahan he only has One season in Q1 but that was their 2023 super bowl team. He does have&nbsp; 4 Q2 season and of his 3 Q4 seasons 2024 was a lost year with the injuries and they finished 6-11 and 2017 was with CJ Bethard. Last season was their worst by far their worst decision making season and the got smacked in the second round of the playoffs by the eventual super bowl winners, the seahawks who finished at 101 overall just on the outside of Q1.
      </p>

      <p style={{ ...pStyle, fontSize: '14px', fontStyle: 'italic' }}>
        Top 10 and bottom 10 team-seasons overall (of 352) &mdash; the Falcons highlighted below appear on both lists.
      </p>
      <RankTable rows={TOP10} />
      <div style={{ height: '8px' }} />
      <RankTable rows={BOTTOM10} />

      <p style={{ ...pStyle, marginTop: '24px' }}>
        2. If that wasnt enough to convince you lets take a look at the Jaguars. They have a league leading 7 finishes (in 11 years) in the Q4, 2 in Q3 and 1 each in Q2 and Q1. In this time span they have had 5 coaches. From 2015 to 2106 it was Gus Bradly both season finishing in Q4. From 2017 - 2020 it was Doug Marron who has one of the non Q4 finishes. In 2021 it was Urban Meyer&hellip;. Yeah enough said but his one season he finished as 333 of 352.Then from 2022 to 2024 it was Doug Pederson&nbsp; He finished at 182 in 2022 (Q3) and 93 in 2023 (Q2) but then at 316 (Q4) in 2024. Then last year Liam Cohen had the franchise&rsquo;s best finish at 40. They scored the most points they had in that 11 season period and got the most wins at 474 and 13. They only scored over 400 points 3 times in that time period and had double digit wins once in 2017 at exactly 10. This year Cohen and the Jags are sitting in the upper half of the teams at 12th and are comfortable at the top end of Q2. They have also faced the the fourth least amount of total 4th downs at only 46. So we will see where they end up.
      </p>

      <div className="panel" style={panelStyle}>
        <img src="/article_assets/jax_chart_dark.png" alt="Chart: Jacksonville's decision-quality rank by season, 2015-2025, with head coach era" style={{ width: '100%', display: 'block' }} />
      </div>

      <p style={pStyle}>
        Of course these are just two of the examples I found. I am sure there are more I havent found and I bet there are even teams that have a bad fourth down decision making score who had great seasons. The point isnt that you are guaranteed to score more points or get more wins if you go for it more on fourth down. It shows a team is more likely to win more and score more points if your decision making is more accurate on fourth down. That means going for it when it increases your win probability. It also means not going for it when it lowers your win probability and kicking field goals when appropriate. But the biggest gap in most teams and the NFL as a whole is that they do not go for it often enough.
      </p>

      <p style={pStyle}>
        Of course there are counter arguments. Coaches like Kyle Shanahan, Mike Tomlin, Pete Carroll, Andy Reid and Bill Belichick all score at towards the bottom of the list. Coaching talent and preparation can outweigh making bad decision from time to time. There have been 54 coaches in the NFL since 2015 who have coached 3 or more season. Examining the bottom half of fourth down decision makers. Only 6 of the 27 are still coaching now and only 4 of them are coaching the team the same team in this stint. 13 of the 27 had exactly 3 season of coaching and only one of them is going into his 4th season of coaching (DeMeco Ryans, S/O the Texans Defense) Only 7 of the coaches coached for more than 5 years. Then of course you have a couple of outliers. Todd Bowles who was fired from the Jets (fair enough its the Jets). Currently he is coaching the Buccaneers and many people thought he should have been fired midseason last year or at the very least at the end of last year. Kyle Shanahan who many think is the best coach in the league. Although as I pointed out in their super bowl season it was his one Q1 season. Hes only human so maybe this is a leak in his game. Then you have Zac Taylor and Andy Reid. Lets look at their QB for the majority of their tenure Joe Burrow and Patrick Mahomes, that definitely isn't making their jobs more difficult. I should also note that both MIke Tomlin and Pete Carroll were on here. Both of them having this as a leak in their game but both having probable Hall of fame QBs for the majority of the time span in question.
      </p>

      <p style={pStyle}>
        You might also say well of course the top of the list is populate by good coaches. They do all of the other parts of coaching well. Most of these guys are also at organizations known to be doing things well, like Lafleur with the Packers or Sirani with the Eagles. So while a lot of the elite guys are at the top its just a proxy for somehow who is a good at being and NFL head coach. To which my response would be&hellip; this is part of coaching. You mean the guys who are good at their job are doing most if not every part of it well? They are open to new ideas and exploring at how to continue to get better? Not stuck in their ways and willing to learn? No kidding. Of course these guys are up their I agree! Making the correct decision on 4th down is an important part of the in game process of coaching and NFL game.
      </p>

      <p style={pStyle}>
        So is it working? Yes. After looking into this I believe the evidence shows this and I presented the points I found most compelling. Yes there are outliers but by in large the more accurate your fourth down decision making the more games you win. For most NFL teams that means going for it more often and closer to your own goal line at longer distances. Initially it is going to feel uncomfortable when your favorite team goes for it on 4th and 4 at their own 38 in the second quarter. But if that increases their win probability then they should do it.
      </p>
    </div>
  );
}

export default ArticleFourthDownEvolution;
