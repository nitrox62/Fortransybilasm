#!/usr/bin/env python3
# Vitesse à profondeur fixe : mêmes nœuds pour toutes les versions (même algorithme),
# mesure alternée et répétée, on garde la médiane par version.
import subprocess, sys, statistics, re
FENS = ['r1bqkb1r/pppp1ppp/2n2n2/4p3/2B1P3/5N2/PPPP1PPP/RNBQK2R w KQkq - 4 4',
        'r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P3/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 10',
        'r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1',
        '2r3k1/pp3ppp/2n1b3/3p4/3P4/2N1B3/PP3PPP/2R3K1 w - - 0 1',
        '8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1',
        'r1bq1rk1/pp2bppp/2n1pn2/3p4/2PP4/2N1PN2/PP3PPP/R2QKB1R w KQ - 0 8']
DEPTH = int(sys.argv[1]); REP = int(sys.argv[2]); engines = sys.argv[3:]
def run(eng):
    cmds = ''.join(f'ucinewgame\nposition fen {f}\ngo depth {DEPTH}\nisready\n' for f in FENS)
    p = subprocess.Popen([eng], stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True)
    nodes = tm = 0
    for f in FENS:
        p.stdin.write(f'ucinewgame\nposition fen {f}\ngo depth {DEPTH}\n'); p.stdin.flush()
        last = None
        while True:
            l = p.stdout.readline()
            if l.startswith('info depth'): last = l
            if l.startswith('bestmove'): break
        nodes += int(re.search(r' nodes (\d+)', last).group(1)); tm += int(re.search(r' time (\d+)', last).group(1))
    p.stdin.write('quit\n'); p.stdin.flush(); p.wait()
    return nodes, tm
res = {e: [] for e in engines}; nodes = {}
for r in range(REP):
    for e in engines:
        n, t = run(e); nodes.setdefault(e, n); res[e].append(n * 1000 / max(t, 1))
        if nodes[e] != n: print('ATTENTION nœuds variables', e)
base = statistics.median(res[engines[0]])
for e in engines:
    m = statistics.median(res[e])
    print(f'{e:40s} nœuds {nodes[e]:>10d}   nps médiane {m/1e6:6.3f} M   ({(m/base-1)*100:+.1f} %)')
