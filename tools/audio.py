"""Makes every sound and the music of the game: python3 audio.py <audio dir>. All of it is synthesized here."""
import array, math, os, random, sys, wave
TAU = math.tau
R = 22050

def save(path, s, rate=R, level=26000):
    peak = max(1e-6, max(abs(v) for v in s))
    with wave.open(path, "wb") as w:
        w.setnchannels(1); w.setsampwidth(2); w.setframerate(rate)
        w.writeframes(array.array("h", [int(v * level / peak) for v in s]).tobytes())

def tone(sec, f0, f1=None, shape="sine", decay=6.0, attack=.004, noise=0.0, seed=1):
    rnd, f1, n, ph, low, out = random.Random(seed), f1 or f0, int(sec * R), 0.0, 0.0, []
    for i in range(n):
        t, u = i / R, i / n
        ph += f0 * (f1 / f0) ** u / R
        p = ph % 1
        v = {"sine": math.sin(TAU * ph), "tri": 4 * abs(p - .5) - 1, "saw": 2 * p - 1, "bell": math.sin(TAU * ph) + .5 * math.sin(TAU * ph * 2.76) + .25 * math.sin(TAU * ph * 5.4)}[shape]
        low += (rnd.uniform(-1, 1) - low) * .35
        v = v * (1 - noise) + low * 2 * noise
        out.append(v * min(1, t / attack) * math.exp(-decay * t) * min(1, (n - i) / 200))
    return out
def mix(*parts):
    n = max(int(at * R) + len(s) for at, s, g in parts)
    out = [0.0] * n
    for at, s, g in parts:
        k = int(at * R)
        for i, v in enumerate(s): out[k + i] += v * g
    return out

def effects(d):
    def w(n, s): save(os.path.join(d, n + ".wav"), s, level=20000)
    w("click", tone(.06, 900, 500, "tri", 50)); w("select", mix((0, tone(.1, 440, 520, "tri", 26), 1), (.04, tone(.1, 660, None, "tri", 26), .6)))
    w("march", mix(*[(i * .13, tone(.1, 150, 70, "sine", 30, noise=.65, seed=i), 1) for i in range(3)]))
    w("clash", mix((0, tone(.35, 1900, 1300, "bell", 13, noise=.25), .8), (.05, tone(.3, 2500, 1800, "bell", 15), .5), (0, tone(.2, 120, 60, "sine", 18, noise=.6), 1)))
    w("shot", mix((0, tone(.4, 260, 50, "saw", 12, noise=.8), 1), (.02, tone(.3, 90, 40, "sine", 10), .8)))
    w("loose", mix((0, tone(.2, 520, 140, "tri", 20, noise=.3), .8), (.12, tone(.2, 180, 80, "sine", 20, noise=.6), 1)))
    w("fall", mix((0, tone(.7, 220, 60, "tri", 5, noise=.35), 1), (.1, tone(.6, 110, 40, "sine", 5), .8)))
    w("found", mix(*[(i * .14, tone(1.2, f, None, "bell", 3), .6) for i, f in enumerate([262, 330, 392, 523])]))
    w("built", mix((0, tone(.14, 300, 200, "tri", 24, noise=.5), 1), (.16, tone(.14, 320, 210, "tri", 24, noise=.5), 1), (.34, tone(.7, 784, None, "bell", 6), .5)))
    w("lore", mix(*[(i * .1, tone(1.4, f, None, "bell", 3.2), .5) for i, f in enumerate([587, 740, 880, 1175])]))
    w("turn", mix((0, tone(.5, 196, None, "bell", 6), 1), (.08, tone(.5, 294, None, "bell", 6), .6)))
    w("night", mix((0, tone(3.2, 73, 69, "saw", 1.1, .3, noise=.35), 1), (.2, tone(3, 110, 104, "tri", 1.1, .4), .7), (.6, tone(2.4, 55, 50, "sine", 1, .4), 1)))
    w("dawn", mix(*[(i * .22, tone(2.4, f, None, "bell", 1.6, .02), .5) for i, f in enumerate([196, 294, 392, 494, 588])]))
    w("war", mix(*[(i * .24, tone(.8, 98, 82, "sine", 5, noise=.3, seed=i), 1) for i in range(4)], (.2, tone(1.3, 147, 139, "saw", 2, .05, noise=.1), .35)))
    w("peace", mix(*[(i * .2, tone(1.4, f, None, "sine", 2.4, .03), .6) for i, f in enumerate([392, 494, 587])]))
    w("warning", mix((0, tone(.3, 330, 311, "tri", 8), 1), (.22, tone(.4, 247, 233, "tri", 7), 1)))
    w("snuff", tone(.8, 500, 90, "sine", 5, noise=.85)); w("win", mix(*[(i * .18, tone(2.6, f, None, "bell", 1.3), .5) for i, f in enumerate([262, 330, 392, 523, 659, 784, 1047])]))
    w("lose", mix(*[(i * .34, tone(2.2, f, f * .97, "tri", 1.4, .03), .7) for i, f in enumerate([294, 277, 233, 147])]))

def music(path, seed, bpm, chords, scale, bars, warm, drums):
    """A bed of slow chords, a wandering melody out of a scale, and low drums if any. It loops."""
    M, rnd = 16000, random.Random(seed)
    beat = 60 / bpm; n = int(bars * 4 * beat * M); out = [0.0] * n
    def add(at, sec, f, gain, kind):
        k, m = int(at * M), int(sec * M)
        for i in range(m):
            t, u = i / M, i / m
            if kind == "pad": v = (math.sin(TAU * f * t) + .5 * math.sin(TAU * f * 1.003 * t + 1) + warm * math.sin(TAU * f * 2 * t) * .3) * math.sin(math.pi * u) ** .8
            elif kind == "pluck": v = (math.sin(TAU * f * t) + .4 * math.sin(TAU * 2 * f * t) * math.exp(-5 * t) + .2 * math.sin(TAU * 3 * f * t) * math.exp(-9 * t)) * math.exp(-2.6 * t) * min(1, t / .006)
            elif kind == "flute": v = (math.sin(TAU * f * t + .16 * math.sin(TAU * 5 * t) * min(1, t)) + .12 * math.sin(TAU * 2 * f * t)) * min(1, t / .09) * min(1, (sec - t) / .15)
            else: v = math.sin(TAU * f * (t + .02 * (1 - math.exp(-20 * t)))) * math.exp(-7 * t)
            out[(k + i) % n] += v * gain
    hz = lambda s: 220 * 2 ** (s / 12)
    note = 4
    for b in range(bars):
        c = chords[b % len(chords)]
        for s in c: add(b * 4 * beat, 4.6 * beat, hz(s - 12), .13, "pad")
        add(b * 4 * beat, 4 * beat, hz(c[0] - 24), .16, "pad")
        for q in range(8):
            if rnd.random() < .5: add((b * 4 + q * .5) * beat, 1.6, hz(rnd.choice(c) + rnd.choice([0, 12])), .06, "pluck")
        if b % 4 != 3:
            t = 0.0
            while t < 4:
                d = rnd.choice([1, 1, 1.5, 2])
                note = max(0, min(len(scale) - 1, note + rnd.choice([-2, -1, -1, 0, 1, 1, 2])))
                if rnd.random() < .68: add((b * 4 + t) * beat, d * beat * .95, hz(scale[note]), .075, "flute")
                t += d
        if drums:
            for q in (0, 1.5, 2, 3.5): add((b * 4 + q) * beat, .5, 62 if q in (0, 2) else 82, .3 * drums, "drum")
    save(path, out, M, 17000)

if __name__ == "__main__":
    d = sys.argv[1]; os.makedirs(d, exist_ok=True); effects(d)
    dor = [-5, -3, 0, 2, 3, 5, 7, 9, 10, 12]
    music(os.path.join(d, "musicTitle.wav"), 11, 58, [[0, 3, 7], [-4, 0, 3], [-2, 2, 5], [-5, -2, 2]], dor, 12, 1.0, 0)
    music(os.path.join(d, "musicLit.wav"), 23, 72, [[0, 3, 7], [5, 9, 12], [-2, 2, 5], [3, 7, 10], [0, 3, 7], [-4, 0, 3], [5, 9, 12], [-2, 2, 5]], dor, 16, .8, .25)
    music(os.path.join(d, "musicDark.wav"), 37, 50, [[0, 3, 6], [-1, 2, 5], [-4, -1, 3], [-5, -2, 1]], [-5, -4, 0, 1, 3, 5, 6, 8, 11, 12], 10, .4, .55)
