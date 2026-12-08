// Pure bracket logic for the Current Season "Playoff Picture" tab (no React, no I/O).
//
// Inputs:  seeds -- [{ seed, team }, ...] for ONE conference, seeds 1..7;
//          picks -- { [gameId]: winnerTeam } the viewer has clicked so far.
// Outputs: rounds -- { wildCard, divisional, championship } game lists plus `champion`;
//          every game is { id, round, home, away } with home/away = { seed, team } or null
//          while the participants are not decided yet, and `winner` (team) when picked.
// Purpose: NFL 7-team-per-conference format. #1 seed has a bye. Wild Card: 2v7, 3v6, 4v5
//          (higher seed hosts). Divisional is RESEEDED: #1 plays the lowest remaining
//          seed, the other two winners play each other. Conference Championship: higher
//          seed hosts. Picks that no longer fit after an upstream change are dropped,
//          so changing an early pick never leaves a stale winner downstream.

const WILD_CARD_PAIRS = [[2, 7], [3, 6], [4, 5]];

const bySeed = (a, b) => a.seed - b.seed;

// A game between two seeded entries; the better (lower-numbered) seed hosts.
function makeGame(id, round, x, y, picks) {
  if (!x || !y) return { id, round, home: x || null, away: y || null, winner: null };
  const [home, away] = [x, y].sort(bySeed);
  const picked = picks[id];
  const winner = picked === home.team || picked === away.team ? picked : null;
  return { id, round, home, away, winner };
}

const winnerEntry = (game) => (game && game.winner ? [game.home, game.away].find(e => e.team === game.winner) : null);

export function buildConferenceBracket(conf, seeds, picks = {}) {
  const bySeedNo = {};
  seeds.forEach(s => { bySeedNo[s.seed] = s; });

  const wildCard = WILD_CARD_PAIRS.map(([hi, lo]) =>
    makeGame(`${conf}-WC-${hi}v${lo}`, 'Wild Card', bySeedNo[hi], bySeedNo[lo], picks));

  // Divisional round: only once all three wild-card games are decided.
  const wcWinners = wildCard.map(winnerEntry);
  let divisional = [];
  if (wcWinners.every(Boolean)) {
    const remaining = [bySeedNo[1], ...wcWinners].sort(bySeed);
    const top = remaining[0];                       // the #1 seed
    const lowest = remaining[remaining.length - 1]; // lowest remaining seed (largest number)
    const middle = remaining.slice(1, -1);          // the other two wild-card winners
    divisional = [
      makeGame(`${conf}-DIV-A`, 'Divisional', top, lowest, picks),
      makeGame(`${conf}-DIV-B`, 'Divisional', middle[0], middle[1], picks),
    ];
  } else {
    divisional = [
      makeGame(`${conf}-DIV-A`, 'Divisional', bySeedNo[1], null, picks),
      makeGame(`${conf}-DIV-B`, 'Divisional', null, null, picks),
    ];
  }

  const divWinners = divisional.map(winnerEntry);
  const championship = divWinners.every(Boolean)
    ? makeGame(`${conf}-CONF`, 'Conference Championship', divWinners[0], divWinners[1], picks)
    : makeGame(`${conf}-CONF`, 'Conference Championship', null, null, picks);

  return { wildCard, divisional, championship, champion: winnerEntry(championship) };
}

// Super Bowl between the two conference champions (neutral site: no host), plus the
// cleaned pick map (picks that do not fit the current bracket removed).
export function buildBracket(seedsByConf, picks = {}) {
  const afc = buildConferenceBracket('AFC', seedsByConf.AFC || [], picks);
  const nfc = buildConferenceBracket('NFC', seedsByConf.NFC || [], picks);
  const sbId = 'SB';
  const a = afc.champion, n = nfc.champion;
  const sb = { id: sbId, round: 'Super Bowl', home: a, away: n, winner: null };
  if (a && n && (picks[sbId] === a.team || picks[sbId] === n.team)) sb.winner = picks[sbId];

  const games = [...afc.wildCard, ...afc.divisional, afc.championship,
                 ...nfc.wildCard, ...nfc.divisional, nfc.championship, sb];
  const clean = {};
  games.forEach(g => { if (g.winner) clean[g.id] = g.winner; });
  return { AFC: afc, NFC: nfc, superBowl: sb, picks: clean };
}
