# -*- coding: utf-8 -*-
"""
build_email_version.py -- assembles the email-sendable HTML for the "Evolution of
Going For It" article. Article prose is copied VERBATIM from Cam's draft (typos
included) -- no edits to the writing per his instruction. Tables/chart are the
already-computed fragments from build_fourth_down_evolution_tables.py and the
matplotlib chart already rendered. Self-contained (base64 images) so it can be
attached/opened/pasted without any external asset hosting.
"""
import base64

OUT = "docs/articles/fourth_down_evolution"


def b64img(path, mime="image/png"):
    data = base64.b64encode(open(path, "rb").read()).decode()
    return f"data:{mime};base64,{data}"


minn_img = b64img(f"{OUT}/assets/minnesota_last_stand.png")
verdict_img = b64img(f"{OUT}/assets/minn_verdict_card.png")
chart_img = b64img(f"{OUT}/assets/go_punt_fg_light.png")
quartile_counts_img = b64img(f"{OUT}/assets/quartile_counts_light.png")
jax_chart_img = b64img(f"{OUT}/assets/jax_chart_light.png")  # regenerated landscape, see build_jax_chart.py comment

table_comebacks = open(f"{OUT}/table_comebacks.html", encoding="utf-8").read()
table_full_season = open(f"{OUT}/table_full_season.html", encoding="utf-8").read()
table_quartiles = open(f"{OUT}/table_quartiles.html", encoding="utf-8").read()
table_top10 = open(f"{OUT}/table_top10.html", encoding="utf-8").read()
table_bottom10 = open(f"{OUT}/table_bottom10.html", encoding="utf-8").read()

# ---------------------------------------------------------------------------
# Article prose -- verbatim paragraphs, in order, as given.
# ---------------------------------------------------------------------------
P = {}
P["p1"] = """The last ten years have seen a large change in how the game of football is being played at the highest level. More and more teams and coaches have been implementing &ldquo;analytics&rdquo; into their decision making process. This has led to an increase in coaches making the best decision in any given situation. However, not every team, coach or player subscribes to this idea. Part of the inspiration for this article and what will hopefully become a series of articles&nbsp; was a game I was watching a couple of weeks ago, a college game between UCLA and University of Minnesota. The game state in question is shown below."""

P["p2"] = """When we put the state into the 4th down analyzer we get the following decision"""

P["p3"] = """The only reason this is reading as a toss up is because the algorithm is not going to give a 0% Win Probability until the game is mathematically over. You can see based on the output that even though we are classifying this as a toss up the conversion chance for the golden gophers needs to be &lt;3% in order for Punting to be the best decision mathematically. In practice even if you know basically nothing about sports or football you know that punting effectively ends the game. In the NFL since 2015 there have 740 teams down 2 scores with the ball and less than 3 minutes on the clock, a similar situation to Minnesota. In those games 8 of them came back to win the game. You can see a complete list below with the exact situations."""

P["p4"] = """I know they are not all perfect comps and most of these teams were already in opponents territory and two of these teams scored on the next play. But it is possible, done at a 1% clip. I digress. With decisions like the Minnesota one being made we can see that analytics is not everywhere at the highest level. I am not even sure this was an analytics issue but that is a conversation for another day."""

P["p5"] = """Before jumping into this I want to discuss why this issue is not as clear cut as just following the numbers. There are two main points why we cant just say well this teams win probability jumps from 32.8 to 33.4 so they should go for it every time. No."""

P["p6"] = """1. Team Style, at the start of every year the coaching staff of a team will decide many of their teams stylistic components. Base offense, base defense, blitz percentage, run heavy, pass heavy, etc etc etc. One of these ideas is how aggressive they are going to be. If you get into a room and tell your team I know the math says that we should go for it in these situations but we are not going to do it for reasons x, y and z. That is completely reasonable (Up to a point) and the opposite is also true. If you tell them hey I know the math says not to go for it in these scenarios but we are going to go for it for reason a, b and c that is also completely reasonable (again up to a point). The concept is to create a culture, a style that the players are comfortable with and buy into that ultimately makes them play better.&nbsp; """

P["p7"] = """2. Talent: the model intentionally does not take any player or coach into account. When evaluating the situations we want it to be completely independent of any talent based arguments like player and coach abilities. This gives the most unbiased look at the plays and situations. Naturally teams with more talent are going to for it more and probably be successful more. This doesnt really tell us anything. If you are the Bills with Josh Allen you should be going for it on every 4th and 1. And really both 3rd and 1 and 4th and 1 should be same call, Tush Push. Additionally lets say you are a bad team with a bad or average QB. In a game you just want to know what the numbers say on that play, in that scenario. In a sample size of 1 anything can happen. Now these chained over the course of a game, season or career will eventually get to an accurate average but you need to make the best decision given the state then apply your talent modifiers to that decision."""

P["p8"] = """Alright with that out of the way how can we be sure that analytics and math is having an impact on NFL decision making? Well, we can check. In 2015 the &ldquo;Go for it&rdquo; percentage was at 12.6% and last year it was up to nearly double at 23.3 and this year it is at 19.6. Which I expect to go up as we approach the end of the season. The punt rate is down nearly the same amount the go for it amount is up (Not the same because kickers are getting better at making longer field goals). Again showcasing that teams are more likely to be going for it on fourth down (Show data)."""

P["p9"] = """Meanwhile our model has stayed relatively consistent in its recommendations on whether or not to punt, kick or go. According to our model coaches have steadily been making the best decision more often and been making the wrong decision at nearly half the rate they were in 2015 at 6.4% vs the 9.6 in 2015. The full table for 2015 through week 8 in 2026 is below."""

P["p10"] = """As a whole the decision making is getting better or at least getting to be more in line with our model which optimizes for win probability. But is it working? The short answer is yes. The longer answer is it&rsquo;s complicated. The below table shows teams ranked by their decision making process and the correlation to scoring more points and getting more wins."""

P["p11"] = """You can see the results are pretty clear as teams are scoring more and winning more when they are making the correct decision on 4th down more often. Makes intuitive sense. Digging in a bit more we can see that teams in more recent seasons appear in the first quartile of decision makers more often. In fact much more often. 2025 saw the 14 teams appear in the Q1 the most of any year followed closely by 2021 (13) and 2020+2023 (12 each). Those years, unsurprisingly, saw the least teams in the overall Q4 with 2023 (1, Pete Carroll Seahawks 292/352), 2020 (3), 2025 (4) and both 2108 and 2021 (5). On the other side of the coin 2015, 2016 and 2017 all had the most teams in Q4 and the least in Q1 with their Q4/Q1 ratios being 2015: 14/3 2016: 15/3 and 2017:16/4. So this might not convince you its working (it should because it shows more teams are doing it) but if it doesn&rsquo;t here are a couple of examples in favor of the improved fourth down decision making being better for the teams."""

P["p12"] = """1. The Falcons have an entry in both the overall top and bottom 10. Their bottom 10 is exactly 10th worst and it was in 2015.&nbsp; They started off hot going 6-1 and they were 6-3 before their bye week. They went 2-5 after the bye to finish 8-8. They scored a 333 points which averages out to 20.8. The very next year in 2016 after minimal coaching and player changes they finished with the 7th best 4th down decision making season. Of course there were some minor coaching and player changes but Dan Quinn still the head coach and Matt Ryan still the QB and this was Kyle Shanahan's last year as OC before taking the Niners HC job. They went 11 and 5 grabbing the second seed in the NFC for a first round by and then cruised by the Seahawks and Packers scoring 36 and 44 respectively before winni&hellip; well almost winning the superbowl against the Patriots (Sorry but not really Falcons fans). They scored 540 points in 2016 (3rd best&nbsp; in our research period behind the 2018 chiefs and 2023 Lions) that year averaging out to 33.8 (2nd best behind the aforementioned 2018 Chiefs). Since that 2015 season Dan Quinn has been an NFL coach in 6 other season, Never scoring in Q4 again, and only once in Q3. As for Shanahan he only has One season in Q1 but that was their 2023 super bowl team. He does have&nbsp; 4 Q2 season and of his 3 Q4 seasons 2024 was a lost year with the injuries and they finished 6-11 and 2017 was with CJ Bethard. Last season was their worst by far their worst decision making season and the got smacked in the second round of the playoffs by the eventual super bowl winners, the seahawks who finished at 101 overall just on the outside of Q1."""

P["p13"] = """2. If that wasnt enough to convince you lets take a look at the Jaguars. They have a league leading 7 finishes (in 11 years) in the Q4, 2 in Q3 and 1 each in Q2 and Q1. In this time span they have had 5 coaches. From 2015 to 2106 it was Gus Bradly both season finishing in Q4. From 2017 - 2020 it was Doug Marron who has one of the non Q4 finishes. In 2021 it was Urban Meyer&hellip;. Yeah enough said but his one season he finished as 333 of 352.Then from 2022 to 2024 it was Doug Pederson&nbsp; He finished at 182 in 2022 (Q3) and 93 in 2023 (Q2) but then at 316 (Q4) in 2024. Then last year Liam Cohen had the franchise&rsquo;s best finish at 40. They scored the most points they had in that 11 season period and got the most wins at 474 and 13. They only scored over 400 points 3 times in that time period and had double digit wins once in 2017 at exactly 10. This year Cohen and the Jags are sitting in the upper half of the teams at 12th and are comfortable at the top end of Q2. They have also faced the the fourth least amount of total 4th downs at only 46. So we will see where they end up."""

P["p14"] = """Of course these are just two of the examples I found. I am sure there are more I havent found and I bet there are even teams that have a bad fourth down decision making score who had great seasons. The point isnt that you are guaranteed to score more points or get more wins if you go for it more on fourth down. It shows a team is more likely to win more and score more points if your decision making is more accurate on fourth down. That means going for it when it increases your win probability. It also means not going for it when it lowers your win probability and kicking field goals when appropriate. But the biggest gap in most teams and the NFL as a whole is that they do not go for it often enough."""

P["p15"] = """Of course there are counter arguments. Coaches like Kyle Shanahan, Mike Tomlin, Pete Carroll, Andy Reid and Bill Belichick all score at towards the bottom of the list. Coaching talent and preparation can outweigh making bad decision from time to time. There have been 54 coaches in the NFL since 2015 who have coached 3 or more season. Examining the bottom half of fourth down decision makers. Only 6 of the 27 are still coaching now and only 4 of them are coaching the team the same team in this stint. 13 of the 27 had exactly 3 season of coaching and only one of them is going into his 4th season of coaching (DeMeco Ryans, S/O the Texans Defense) Only 7 of the coaches coached for more than 5 years. Then of course you have a couple of outliers. Todd Bowles who was fired from the Jets (fair enough its the Jets). Currently he is coaching the Buccaneers and many people thought he should have been fired midseason last year or at the very least at the end of last year. Kyle Shanahan who many think is the best coach in the league. Although as I pointed out in their super bowl season it was his one Q1 season. Hes only human so maybe this is a leak in his game. Then you have Zac Taylor and Andy Reid. Lets look at their QB for the majority of their tenure Joe Burrow and Patrick Mahomes, that definitely isn't making their jobs more difficult. I should also note that both MIke Tomlin and Pete Carroll were on here. Both of them having this as a leak in their game but both having probable Hall of fame QBs for the majority of the time span in question."""

P["p16"] = """You might also say well of course the top of the list is populate by good coaches. They do all of the other parts of coaching well. Most of these guys are also at organizations known to be doing things well, like Lafleur with the Packers or Sirani with the Eagles. So while a lot of the elite guys are at the top its just a proxy for somehow who is a good at being and NFL head coach. To which my response would be&hellip; this is part of coaching. You mean the guys who are good at their job are doing most if not every part of it well? They are open to new ideas and exploring at how to continue to get better? Not stuck in their ways and willing to learn? No kidding. Of course these guys are up their I agree! Making the correct decision on 4th down is an important part of the in game process of coaching and NFL game."""

P["p17"] = """So is it working? Yes. After looking into this I believe the evidence shows this and I presented the points I found most compelling. Yes there are outliers but by in large the more accurate your fourth down decision making the more games you win. For most NFL teams that means going for it more often and closer to your own goal line at longer distances. Initially it is going to feel uncomfortable when your favorite team goes for it on 4th and 4 at their own 38 in the second quarter. But if that increases their win probability then they should do it."""

VERDICT_FIGURE = f"""<div class="dt-figure">
<img src="{verdict_img}" alt="4th down analyzer output for the Minnesota state: toss-up, Go 0.38% vs Punt 0.14%, break-even 5.96%">
</div>"""

style = """
body { margin:0; padding:0; background:#f3f1e8; font-family: Georgia, 'Times New Roman', serif; color:#1a1a1a; }
.dt-wrap { max-width: 860px; margin: 0 auto; padding: 32px 20px 56px; }
.dt-sidebyside { display:flex; flex-wrap:wrap; gap:24px; align-items:flex-start; margin:24px 0; }
.dt-sidebyside p { flex:1 1 380px; min-width:280px; }
.dt-sidebyside .dt-figure { flex:1 1 320px; min-width:260px; margin:0; }
.dt-kicker { font-family: Arial, Helvetica, sans-serif; font-size:12px; letter-spacing:.12em; text-transform:uppercase; color:#b5650b; font-weight:700; margin:0 0 8px; }
.dt-title { font-size:32px; line-height:1.15; margin:0 0 10px; font-weight:700; }
.dt-byline { font-family: Arial, Helvetica, sans-serif; font-size:13px; color:#6b6456; margin:0 0 28px; padding-bottom:20px; border-bottom:1px solid #ddd6c4; }
.dt-wrap p { font-size:17px; line-height:1.65; margin:0 0 22px; }
.dt-figure { margin: 28px 0; text-align:center; }
.dt-figure img { max-width:100%; border:1px solid #ddd6c4; border-radius:4px; }
.dt-caption { font-family: Arial, Helvetica, sans-serif; font-size:12.5px; color:#6b6456; margin-top:8px; }
.dt-missing { font-family: Arial, Helvetica, sans-serif; font-size:13.5px; background:#fff6e8; border:1px dashed #c2540a; color:#8a4a0a; padding:16px 18px; border-radius:6px; margin:24px 0; line-height:1.55; }
.dt-table-wrap { overflow-x:auto; margin:24px 0; }
table.dt-table { width:100%; border-collapse:collapse; font-family: Arial, Helvetica, sans-serif; font-size:12.5px; }
table.dt-table th { background:#efe9d8; text-align:left; padding:8px 10px; border-bottom:2px solid #ddd6c4; white-space:nowrap; }
table.dt-table td { padding:7px 10px; border-bottom:1px solid #ece6d6; white-space:nowrap; }
table.dt-table tr:nth-child(even) td { background:#faf8f1; }
.dt-footnote { font-family: Arial, Helvetica, sans-serif; font-size:11.5px; color:#8a8370; font-style:italic; margin-top:6px; }
.dt-footer { margin-top:40px; padding-top:20px; border-top:1px solid #ddd6c4; font-family: Arial, Helvetica, sans-serif; font-size:12px; color:#8a8370; }
table.dt-table tr.dt-highlight td { background:#fdeecb !important; font-weight:700; }
"""

html = f"""<!doctype html>
<html>
<head><meta charset="utf-8"><title>The Evolution of Going For It</title>
<style>{style}</style>
</head>
<body>
<div class="dt-wrap">
  <p class="dt-kicker">Deepthrow &middot; Draft for review</p>
  <h1 class="dt-title">The Evolution of Going For It</h1>
  <p class="dt-byline">DRAFT &mdash; for friends-and-family review before it goes live. Title is a placeholder.</p>

  <p>{P['p1']}</p>

  <div class="dt-figure">
    <img src="{minn_img}" alt="Minnesota's Last Stand game-state graphic">
  </div>

  <p>{P['p2']}</p>

  {VERDICT_FIGURE}

  <p>{P['p3']}</p>

  <div class="dt-table-wrap">{table_comebacks}</div>

  <p>{P['p4']}</p>
  <p>{P['p5']}</p>
  <p>{P['p6']}</p>
  <p>{P['p7']}</p>
  <p>{P['p8']}</p>

  <div class="dt-figure">
    <img src="{chart_img}" alt="Chart: coach go/punt/field-goal rate by season, 2015-2026">
  </div>

  <p>{P['p9']}</p>

  <div class="dt-table-wrap">{table_full_season}</div>

  <p>{P['p10']}</p>

  <div class="dt-table-wrap">{table_quartiles}</div>

  <p>{P['p11']}</p>

  <div class="dt-figure">
    <img src="{quartile_counts_img}" alt="Chart: Q1 vs Q4 team counts by season, 2015-2025">
  </div>

  <p>{P['p12']}</p>

  <p class="dt-caption" style="margin-bottom:20px;">Top 10 and bottom 10 team-seasons overall (of 352) &mdash; the Falcons highlighted below appear on both lists.</p>
  <div class="dt-table-wrap">{table_top10}</div>
  <div class="dt-table-wrap">{table_bottom10}</div>

  <p>{P['p13']}</p>

  <div class="dt-figure">
    <img src="{jax_chart_img}" alt="Chart: Jacksonville's decision-quality rank by season, 2015-2025, with head coach era">
  </div>

  <p>{P['p14']}</p>
  <p>{P['p15']}</p>
  <p>{P['p16']}</p>
  <p>{P['p17']}</p>

  <div class="dt-footer">Deepthrow &middot; draft, not yet published</div>
</div>
</body>
</html>"""

open(f"{OUT}/email_version.html", "w", encoding="utf-8").write(html)
print("wrote", f"{OUT}/email_version.html", len(html), "bytes")
