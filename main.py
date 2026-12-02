import json, os, urllib.request as U
MAN = 100; KING = 170; ADV = 0, 0, 2, 5, 9, 14, 20, 0
BACK = 10; CEN = 3
DR = 1, 1, -1, -1; DF = -1, 1, -1, 1
DS = {1: (0, 1), 2: (0, 1, 2, 3), -1: (2, 3), -2: (0, 1, 2, 3)}
MV = [0] * 32; KV = [0] * 32
STEP = {p: [()] * 32 for p in DS}; JUMP = {p: [()] * 32 for p in STEP}
for s in range(32):
 r = s >> 2; f = (s & 3) * 2 + (r & 1)
 MV[s] = ADV[r] + (BACK if r == 0 else 0) + (CEN if 2 <= r < 6 and 2 <= f < 6 else 0)
 KV[s] = 3 * (min(f, 7 - f) + min(r, 7 - r)) - 6
 for p in DS:
  u=[];v=[]
  for d in DS[p]:
   a = r + DR[d]; c = f + DF[d]
   if 0 <= a < 8 and 0 <= c < 8:
    u.append(a * 4 + (c >> 1))
    a += DR[d]; c += DF[d]
    if 0 <= a < 8 and 0 <= c < 8: v.append((u[-1], a * 4 + (c >> 1)))
  STEP[p][s] = tuple(u); JUMP[p][s] = tuple(v)
def pos(t):
 t = t.split()
 return [{'b': 1, 'B': 2, 'w': -1, 'W': -2}.get(c, 0) for c in t[0]], 1 if t[1] == 'b' else -1, int(t[2])
def cap(b, sd, p, s, w, c, o):
 a = 0
 for m, j in JUMP[p][s]:
  t = b[m]
  if t * sd < 0 and not b[j]:
   a = 1; b[m] = 0; w.append(j); c.append(m)
   if abs(p) == 1 and (j > 27 if p > 0 else j < 4): o.append((w[:], c[:]))
   else: cap(b, sd, p, j, w, c, o)
   c.pop(); w.pop(); b[m] = t
 if not a and c: o.append((w[:], c[:]))
def mv(b, sd):
 o=[];men=[]
 for s in range(32):
  p = b[s]
  if p * sd > 0:
   men.append(s); b[s] = 0; cap(b, sd, p, s, [s], [], o); b[s] = p
 if o: return o
 for s in men:
  for m in STEP[b[s]][s]:
   if not b[m]: o.append(([s, m], []))
 return o
def ap(b, m):
 c = b[:]; p = c[m[0][0]]; c[m[0][0]] = 0
 for s in m[1]: c[s] = 0
 e = m[0][-1]
 c[e] = p * 2 if abs(p) == 1 and (e > 27 if p > 0 else e < 4) else p
 return c
def ev(b, sd, q):
 s = m = n = 0
 for i in range(32):
  p = b[i]
  if not p: continue
  n += 1; k = 1 if p > 0 else -1; j = i if k > 0 else 31 - i; t = abs(p) - 1
  s += k * ((MAN, KING)[t] + (MV, KV)[t][j]); m += k * (MAN, KING)[t]
  for z in STEP[t + 1][j]:
   if not b[z if k > 0 else 31 - z]: s += 2 * k
 s+=int(m*(24-n)/96);s*=sd
 return s*(40-q)//20 if q>20 else s
T={};N=0;L=10**9
class Stop(Exception):pass
def order(b, sd, ms, tt):
 sc = []
 for m in ms:
  v = 100 * len(m[1])
  for c in m[1]: v += 200 if abs(b[c]) == 2 else 100
  if abs(b[m[0][0]]) == 1 and (m[0][-1] > 27 if sd > 0 else m[0][-1] < 4): v += 60
  if tt and m[0] == tt[0]: v += 1000
  sc.append((-v, m))
 sc.sort()
 return [m for v, m in sc]
def se(b, sd, d, a, bt, pl, q):
 global N
 N+=1
 if N>L:raise Stop
 if q>=40 or pl>=400:return 0
 if d<=0 and not any(m[1] for m in mv(b,sd)):return ev(b,sd,q)
 k = (tuple(b), sd)
 t = T.get(k)
 if t and t[0] >= d:
  if t[2] == 0: return t[1]
  if t[2] == 1: a = max(a, t[1])
  elif t[1] < bt: bt = t[1]
  if a >= bt: return t[1]
 ms = mv(b, sd)
 if not ms: return -9000 + pl
 if len(ms) > 1: ms = order(b, sd, ms, t[3] if t else None)
 bs=-99999;bm=None;fl=2
 for m in ms:
  s = -se(ap(b, m), -sd, d if m[1] else d - 1, -bt, -a, pl + 1, 0 if m[1] else q + 1)
  if s > bs: bs = s
  if s > a:
   a = s; bm = m; fl = 0
   if a >= bt: fl = 1; break
 if d > 0: T[k] = (d, bs, fl, bm)
 return bs
def think(b, sd, lim, pl, q):
 global N, L
 N = 0; L = lim
 ms = mv(b, sd)
 if len(ms) < 2: return ms[0]
 bst = ms[0]
 for d in range(1, 60):
  try:
   a=-99999;bm=None
   for m in order(b, sd, ms, T.get((tuple(b), sd))):
    s = -se(ap(b, m), -sd, d if m[1] else d - 1, -99999, -a, pl + 1, 0 if m[1] else q + 1)
    if s > a: a = s; bm = m
   bst = bm
  except Stop: break
 return bst
def post(p, o):
 r = U.Request(os.environ['MAKEFUN_ENV_URL'] + p, data=json.dumps(o).encode(), headers={'content-type':'application/json'})
 return json.load(U.urlopen(r))
while 1:
 g = post('/game', {})
 if 'position' not in g: break
 while g['status'] == 'your_move':
  b, sd, q = pos(g['position'])
  m = think(b, sd, 1000 * (32 - b.count(0)) + 5000, g['plies'], q)
  g = post('/move', {'game': g['game'], 'move': ''.join('abcdefgh'[(s & 3) * 2 + (s >> 2 & 1)] + str((s >> 2) + 1) for s in m[0])})
