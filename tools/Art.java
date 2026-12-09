import java.awt.*;
import java.awt.geom.*;
import java.awt.image.BufferedImage;
import java.io.File;
import java.util.*;
import javax.imageio.ImageIO;

/** Draws every picture of the game, with Portraits.java: compile both, and run Art with where the pictures, Sheet.scala and figures.txt go. */
public class Art {
  static File out; static Graphics2D g; static Random r; static BufferedImage img;
  static final TreeSet<String> names = new TreeSet<>();
  interface Draw { void run() throws Exception; }
  static Color c(int rgb) { return new Color(rgb); }
  static Color a(Color k, double alpha) { return new Color(k.getRed(), k.getGreen(), k.getBlue(), (int) Math.max(0, Math.min(255, alpha * 255))); }
  static Color mix(Color x, Color y, double t) { t = Math.max(0, Math.min(1, t)); return new Color((int) (x.getRed() + (y.getRed() - x.getRed()) * t), (int) (x.getGreen() + (y.getGreen() - x.getGreen()) * t), (int) (x.getBlue() + (y.getBlue() - x.getBlue()) * t)); }
  static Color dark(Color k, double t) { return mix(k, Color.BLACK, t); }
  static Color light(Color k, double t) { return mix(k, Color.WHITE, t); }
  static void sprite(String name, int w, int h, Draw d) throws Exception {
    img = new BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB);
    g = img.createGraphics();
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
    g.setRenderingHint(RenderingHints.KEY_STROKE_CONTROL, RenderingHints.VALUE_STROKE_PURE);
    r = new Random(name.hashCode() * 31L + 7);
    d.run(); g.dispose();
    ImageIO.write(img, "png", new File(out, name + ".png")); names.add(name);
  }
  static Shape circle(double x, double y, double s) { return new Ellipse2D.Double(x - s, y - s, s * 2, s * 2); }
  static Shape oval(double x, double y, double rx, double ry) { return new Ellipse2D.Double(x - rx, y - ry, rx * 2, ry * 2); }
  static Shape rr(double x, double y, double w, double h, double s) { return new RoundRectangle2D.Double(x, y, w, h, s * 2, s * 2); }
  static Shape poly(double... p) { Path2D q = new Path2D.Double(); q.moveTo(p[0], p[1]); for (int i = 2; i < p.length; i += 2) q.lineTo(p[i], p[i + 1]); q.closePath(); return q; }
  static void fill(Shape s, Paint p) { g.setPaint(p); g.fill(s); }
  static void line(Shape s, Color k, double w) { g.setPaint(k); g.setStroke(new BasicStroke((float) w, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND)); g.draw(s); }
  static void seg(double x0, double y0, double x1, double y1, Color k, double w) { line(new Line2D.Double(x0, y0, x1, y1), k, w); }
  static Paint down(double y0, double y1, Color x, Color y) { return new GradientPaint(0, (float) y0, x, 0, (float) y1, y); }
  static Paint glow(double x, double y, double s, Color k) { return new RadialGradientPaint(new Point2D.Double(x, y), (float) s, new float[]{0, .35f, 1}, new Color[]{k, a(k, k.getAlpha() / 255.0 * .45), a(k, 0)}); }
  /** Filled, shaded from the top left, with a dark edge. */
  static void solid(Shape s, Color k) {
    Rectangle2D b = s.getBounds2D();
    fill(s, new GradientPaint((float) b.getX(), (float) b.getY(), light(k, .22), (float) b.getMaxX(), (float) b.getMaxY(), dark(k, .35)));
    line(s, dark(k, .68), 2.2);
  }

  // -------------------------------------------------------------- noise
  static double hash(int x, int y, int s) { long n = x * 374761393L + y * 668265263L + s * 2147483647L; n = (n ^ (n >>> 13)) * 1274126177L; return ((n ^ (n >>> 16)) & 0xffff) / 65535.0; }
  static double smooth(double x, double y, int s) {
    int i = (int) Math.floor(x), j = (int) Math.floor(y); double u = x - i, v = y - j; u = u * u * (3 - 2 * u); v = v * v * (3 - 2 * v);
    return (hash(i, j, s) * (1 - u) + hash(i + 1, j, s) * u) * (1 - v) + (hash(i, j + 1, s) * (1 - u) + hash(i + 1, j + 1, s) * u) * v;
  }
  static double fbm(double x, double y, int s, int o) { double t = 0, w = 0, k = 1; for (int i = 0; i < o; i++) { t += smooth(x, y, s + i) * k; w += k; k *= .55; x *= 2.03; y *= 2.03; } return t / w; }

  // ---------------------------------------------------------------- land
  static final int S = 160;
  /** How far inside of a hexagon a pixel is: 1 at its sides. */
  static double hex(double dx, double dy, double rad) {
    double q = Math.abs(dx) / (rad * .8660254), p = (Math.abs(dy) + Math.abs(dx) * .57735) / rad;
    return Math.max(q, p);
  }
  /** Land fades out past the sides of its hexagon, unevenly, so that it runs into its neighbors. */
  static void ground(String id, int[] ramp, double scale, double grain, int kind) throws Exception {
    for (int v = 0; v < 3; v++) {
      final int seed = id.hashCode() + v * 977;
      sprite(id + v, S, S, () -> {
        for (int y = 0; y < S; y++) for (int x = 0; x < S; x++) {
          double dx = x - S / 2.0 + .5, dy = y - S / 2.0 + .5;
          double edge = hex(dx, dy, 52) + (fbm(x * .06, y * .06, seed + 5, 3) - .5) * .42;
          double alpha = Math.max(0, Math.min(1, (1.36 - edge) / .34));
          if (alpha <= 0) continue;
          double n = fbm(x * scale, y * scale, seed, 5), fine = fbm(x * .33, y * .33, seed + 31, 2);
          double t = n * 1.5 - .25 + (fine - .5) * grain;
          if (kind == 1) t = .5 + .5 * Math.sin((y * .22 + n * 9 + x * .02)) * .55 + (fine - .5) * .2;      // waves
          if (kind == 2) { double k = fbm(x * .05, y * .05, seed + 77, 4); t = Math.abs(k - .5) < .022 ? 0 : t; }  // cracks
          if (kind == 3) t = t * .7 + .3 * fbm(x * .02 + n, y * .11, seed + 3, 3);                         // layers
          t = Math.max(0, Math.min(.999, t)) * (ramp.length - 1);
          Color k = mix(c(ramp[(int) t]), c(ramp[(int) t + 1]), t - (int) t);
          if (kind != 1) {
            // Bumps, lit from the upper left, and a little color that wanders.
            double q = .9, hx = rough(x + q, y, seed, kind) - rough(x - q, y, seed, kind), hy = rough(x, y + q, seed, kind) - rough(x, y - q, seed, kind);
            double lit = Math.max(-.5, Math.min(.5, -(hx * .75 + hy * .9) * (kind == 0 ? .9 : kind == 4 ? 1.1 : 1.3)));
            k = lit > 0 ? mix(k, c(0xfff0c8), lit * .42) : mix(k, c(0x0a0c18), -lit * .8);
            double wander = fbm(x * .022 + seed % 97, y * .022, seed + 55, 2) - .5;
            k = new Color(Math.max(0, Math.min(255, (int) (k.getRed() * (1 + wander * .22)))), k.getGreen(), Math.max(0, Math.min(255, (int) (k.getBlue() * (1 - wander * .25)))));
          }
          img.setRGB(x, y, ((int) (alpha * 255) << 24) | (k.getRGB() & 0xffffff));
        }
        // Tufts and stones.
        for (int i = 0; i < 26; i++) {
          double an = r.nextDouble() * 6.28, d = Math.sqrt(r.nextDouble()) * 44, x = S / 2.0 + Math.cos(an) * d, y = S / 2.0 + Math.sin(an) * d;
          Color k = c(ramp[r.nextInt(ramp.length)]);
          if (kind == 0) { for (int j = -1; j <= 1; j++) seg(x, y, x + j * 2 + r.nextDouble(), y - 4 - r.nextDouble() * 4, a(light(k, .12), .7), 1.1); }
          else if (kind == 2 || kind == 4) { double s = 1 + r.nextDouble() * 2.4; fill(oval(x + 1, y + 1.2, s * 1.2, s), a(Color.BLACK, .3)); fill(oval(x, y, s * 1.2, s * .9), a(light(k, .18), .9)); }
        }
      });
    }
  }
  /** How high ground is, for light to fall on. */
  static double rough(double x, double y, int seed, int kind) {
    double h = fbm(x * .07, y * .07, seed + 7, 4) * 1.1 + fbm(x * .2, y * .2, seed + 17, 2) * .45;
    if (kind == 2) { double k = fbm(x * .05, y * .05, seed + 77, 4); h -= Math.max(0, .03 - Math.abs(k - .5)) * 16; }
    if (kind == 4) { double cx = Math.floor(x / 11), cy = Math.floor(y / 9), best = 9; for (int i = -1; i <= 1; i++) for (int j = -1; j <= 1; j++) { double px = (cx + i + hash((int) cx + i, (int) cy + j, seed)) * 11, py = (cy + j + hash((int) cx + i, (int) cy + j, seed + 1)) * 9; best = Math.min(best, Math.hypot((x - px) / 4.2, (y - py) / 3.2)); } h += Math.max(0, 1 - best) * .6; }
    return h;
  }
  static void land() throws Exception {
    ground("deep", new int[]{0x07101f, 0x0b1a30, 0x102542, 0x15304f}, .03, .1, 1);
    ground("shelf", new int[]{0x123049, 0x1b4560, 0x245a72, 0x33748a}, .035, .15, 1);
    ground("moss", new int[]{0x24382a, 0x31502f, 0x426639, 0x587c44, 0x6c9150}, .035, .3, 0);
    ground("gravel", new int[]{0x4a4438, 0x63594a, 0x7a6f5a, 0x8f836c, 0xa1967e}, .04, .5, 4);
    ground("peat", new int[]{0x1d1a17, 0x2c2620, 0x3d3428, 0x4c4632, 0x57563c}, .04, .35, 0);
    ground("cinder", new int[]{0x251d1e, 0x3a2b29, 0x503a33, 0x694a3c, 0x80593f}, .045, .4, 2);
    ground("frost", new int[]{0x8798a8, 0xa4b4c2, 0xbecbd6, 0xd5dfe7, 0xe9eff4}, .03, .16, 4);
    ground("torbase", new int[]{0x3a3a42, 0x4c4c55, 0x5e5e66, 0x74747a}, .05, .5, 2);
  }

  // ------------------------------------------------------- what is on land
  static void base(double x, double y, double s) { fill(oval(x, y, s, s * .36), a(Color.BLACK, .4)); }
  static void lamp(double x, double y, double s) { fill(circle(x, y, s * 3.2), glow(x, y, s * 3.2, a(c(0xffb84d), .55))); fill(oval(x, y, s * .7, s), c(0xfff0b8)); }
  static void house(double x, double y, double s, Color roof) {
    fill(oval(x + s * .1, y, s * .75, s * .22), a(Color.BLACK, .38));
    fill(poly(x - s * .5, y, x - s * .5, y - s * .42, x + s * .5, y - s * .42, x + s * .5, y), new GradientPaint((float) (x - s * .5), 0, c(0xb9a284), (float) (x + s * .5), 0, c(0x5f5142)));
    fill(poly(x - s * .62, y - s * .4, x, y - s * .95, x + s * .62, y - s * .4), down(y - s * .95, y - s * .4, light(roof, .2), dark(roof, .3))); line(poly(x - s * .62, y - s * .4, x, y - s * .95, x + s * .62, y - s * .4), a(Color.BLACK, .4), 1);
    fill(rr(x - s * .14, y - s * .3, s * .28, s * .3, s * .05), c(0xffd27a)); fill(circle(x, y - s * .15, s * .6), glow(x, y - s * .15, s * .6, a(c(0xffb84d), .4)));
  }
  static void things() throws Exception {
    // Finds, as small tokens.
    find("tallow", c(0xd9c8a4), () -> { fill(oval(32, 36, 14, 9), c(0xe8dcc0)); fill(circle(45, 30, 6), c(0xd0bf98)); for (int i = 0; i < 4; i++) seg(22 + i * 6, 42, 22 + i * 6, 50, c(0x8a7654), 3); line(new QuadCurve2D.Double(46, 26, 54, 22, 52, 16), c(0x6a5840), 2); });
    find("ore", c(0x8f7a9c), () -> { solid(poly(16, 46, 22, 26, 36, 18, 48, 30, 50, 46), c(0x5a4c66)); for (int i = 0; i < 6; i++) fill(circle(24 + r.nextDouble() * 20, 28 + r.nextDouble() * 16, 2.4), c(0xffb37a)); });
    find("riding", c(0x8fb08a), () -> { fill(oval(30, 34, 12, 9), c(0x6f8f78)); line(new QuadCurve2D.Double(38, 30, 46, 24, 44, 14), c(0x6f8f78), 5); fill(circle(45, 14, 4), c(0x88a890)); fill(poly(48, 13, 56, 15, 48, 17), c(0xf0b04a)); seg(27, 42, 24, 54, c(0xc99a4a), 2.4); seg(33, 42, 36, 54, c(0xc99a4a), 2.4); });
    
    find("dayglass", c(0xffe9a8), () -> { fill(circle(32, 32, 24), glow(32, 32, 24, a(c(0xffe9a8), .8))); solid(poly(32, 10, 42, 26, 36, 50, 28, 50, 22, 26), c(0xfff2c8)); seg(32, 10, 32, 50, a(Color.WHITE, .7), 1.4); });
    find("honey", c(0xe0a83a), () -> { for (int i = 0; i < 7; i++) { double x = 32 + (i == 6 ? 0 : Math.cos(i * 1.047) * 13), y = 32 + (i == 6 ? 0 : Math.sin(i * 1.047) * 13); solid(hexagon(x, y, 7.4), c(0xe0a83a)); } });
    find("dye", c(0x7a5ad0), () -> { for (int i = 0; i < 6; i++) { double x = 22 + (i % 3) * 10, y = 28 + (i / 3) * 12; solid(circle(x, y, 6), c(0x5a3fb0)); fill(circle(x - 2, y - 2, 1.6), a(Color.WHITE, .7)); } line(new QuadCurve2D.Double(32, 22, 36, 12, 46, 10), c(0x5f8a4a), 2.6); });
    find("shoalfish", c(0x5fb4c9), () -> { fill(oval(30, 32, 15, 8), down(24, 40, c(0xa8e4f0), c(0x2f7a92))); fill(poly(43, 32, 54, 24, 54, 40), c(0x3f8ea6)); fill(circle(21, 30, 2), c(0x102028)); line(new QuadCurve2D.Double(18, 26, 14, 14, 22, 14), c(0xa8e4f0), 1.6); fill(circle(23, 14, 7), glow(23, 14, 7, a(c(0xfff0a8), .95))); });
    
    find("incense", c(0xd08a5a), () -> { solid(poly(24, 50, 22, 40, 42, 40, 40, 50), c(0xa8603a)); for (int i = 0; i < 3; i++) line(new CubicCurve2D.Double(26 + i * 6, 38, 20 + i * 6, 30, 34 + i * 6, 24, 27 + i * 6, 14), a(c(0xe8dccc), .75), 2); });
  }
  static Shape hexagon(double x, double y, double s) { double[] p = new double[12]; for (int i = 0; i < 6; i++) { p[i * 2] = x + Math.cos(Math.PI / 6 + i * Math.PI / 3) * s; p[i * 2 + 1] = y + Math.sin(Math.PI / 6 + i * Math.PI / 3) * s; } return poly(p); }
  static void flame(double x, double y, double s) {
    Color[] k = {c(0xe8541f), c(0xff9a2d), c(0xffdc6b), c(0xfffbe0)};
    for (int i = 0; i < 4; i++) { double w = s * (.62 - i * .14), h = s * (1.7 - i * .36); Path2D p = new Path2D.Double(); p.moveTo(x, y - h); p.curveTo(x + w * .4, y - h * .6, x + w * 1.1, y - h * .4, x + w * .7, y - s * .05); p.quadTo(x, y + s * .16, x - w * .7, y - s * .05); p.curveTo(x - w * 1.05, y - h * .4, x - w * .1, y - h * .55, x, y - h); fill(p, k[i]); }
  }
  static void find(String id, Color k, Draw d) throws Exception { sprite("f_" + id, 64, 64, () -> { fill(circle(33, 35, 28), a(Color.BLACK, .4)); fill(circle(32, 32, 27), new RadialGradientPaint(26, 24, 40, new float[]{0, 1}, new Color[]{c(0x3c4a58), c(0x141c26)})); line(circle(32, 32, 27), k, 2.6); d.run(); }); }

  // --------------------------------------------------------------- figures
  static void man(double x, double y, double s, Color w, Color d, boolean heavy) {
    fill(oval(x, y, s * .4, s * .14), a(Color.BLACK, .42));
    solid(poly(x - s * .3, y, x - s * (heavy ? .48 : .34), y - s * .95, x + s * (heavy ? .48 : .34), y - s * .95, x + s * .3, y), w);
    fill(poly(x - s * .1, y, x - s * .06, y - s * .9, x + s * .06, y - s * .9, x + s * .1, y), d);
    solid(circle(x, y - s * 1.22, s * .3), heavy ? d : c(0xe0b890)); if (heavy) fill(rr(x - s * .2, y - s * 1.26, s * .4, s * .09, 1), c(0x14161a)); else fill(new Arc2D.Double(x - s * .33, y - s * 1.58, s * .66, s * .6, 0, 180, Arc2D.CHORD), w);
  }
  static void gloom(Shape s) { Rectangle2D b = s.getBounds2D(); fill(oval(b.getCenterX(), b.getMaxY(), b.getWidth() * .5, 6), a(Color.BLACK, .5)); for (int i = 4; i > 0; i--) line(s, a(c(0x3a1f60), .13), i * 5); fill(s, down(b.getY(), b.getMaxY(), c(0x40305c), c(0x0c0814))); line(s, c(0x8a5ac8), 1.6); }
  static void eyes(double x, double y, double s, Color k) { for (int i = -1; i <= 1; i += 2) { fill(circle(x + i * s, y, s * 1.3), glow(x + i * s, y, s * 1.3, a(k, .85))); fill(oval(x + i * s, y, s * .42, s * .3), light(k, .5)); } }

  // ------------------------------------------------------------ solid shapes
  /** Distance to a scene, and what is there: shapes are marched into, and lit by a lamp. */
  interface Scene3 { double at(double x, double y, double z); }
  interface Paint3 { double[] at(double x, double y, double z, double nx, double ny, double nz); }
  static double len(double x, double y, double z) { return Math.sqrt(x * x + y * y + z * z); }
  static double ball(double x, double y, double z, double s) { return len(x, y, z) - s; }
  static double egg(double x, double y, double z, double a, double b, double c) { double k = len(x / a, y / b, z / c); double m = Math.min(a, Math.min(b, c)); return (k - 1) * m; }
  static double box(double x, double y, double z, double a, double b, double c, double s) { double p = Math.abs(x) - a, q = Math.abs(y) - b, w = Math.abs(z) - c; return len(Math.max(p, 0), Math.max(q, 0), Math.max(w, 0)) + Math.min(Math.max(p, Math.max(q, w)), 0) - s; }
  static double rod(double x, double y, double z, double ax, double ay, double az, double bx, double by, double bz, double s) { double px = x - ax, py = y - ay, pz = z - az, dx = bx - ax, dy = by - ay, dz = bz - az; double t = Math.max(0, Math.min(1, (px * dx + py * dy + pz * dz) / (dx * dx + dy * dy + dz * dz))); return len(px - dx * t, py - dy * t, pz - dz * t) - s; }
  /** A cone that stands on y = 0, of some height and radius. */
  static double cone(double x, double y, double z, double h, double rad) { double q = Math.hypot(x, z), k = Math.hypot(h, rad), d = ((q - rad * (1 - y / h)) * h) / k; return Math.max(d, Math.max(-y, y - h)); }
  static double join(double a, double b, double k) { double t = Math.max(k - Math.abs(a - b), 0) / k; return Math.min(a, b) - t * t * k * .25; }
  static double carve(double a, double b, double k) { return -join(-a, b, k); }
  static double[] rgb(int c) { return new double[]{((c >> 16) & 255) / 255.0, ((c >> 8) & 255) / 255.0, (c & 255) / 255.0}; }
  static double[] blend(double[] a, double[] b, double t) { t = Math.max(0, Math.min(1, t)); return new double[]{a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t, a[2] + (b[2] - a[2]) * t}; }
  static double grain(double x, double y, double z) { return fbm(x * 1.7 + z * 1.3 + 40, y * 1.7 - z * .9 + 40, 5, 4); }

  /** Looks at a scene without perspective, from a height; `span` is how much of it is seen across. */
  interface Keep { boolean at(double x, double y, double z); }
  static Keep keep = null;
  /** The part of a picture there is something in, or all of it. */
  static int[] window = null;
  static void march(Scene3 f, Paint3 paint, double span, double tilt, double cx, double cy, double[] lamp, double warm, double sky, boolean ground) {
    int W = img.getWidth(), H = img.getHeight(); double ct = Math.cos(tilt), st = Math.sin(tilt);
    int AA = 2;
    final int[] win = window == null ? new int[]{0, 0, W, H} : window; final BufferedImage into = img; final Keep only = keep;
    java.util.stream.IntStream.range(Math.max(0, win[1]), Math.min(H, win[3])).parallel().forEach(j -> { for (int i = Math.max(0, win[0]); i < Math.min(W, win[2]); i++) {
      double R = 0, G = 0, B = 0, A = 0;
      for (int s = 0; s < AA * AA; s++) {
        double u = ((i + (s % AA + .5) / AA) / W - .5) * span + cx, v = (.5 - (j + (s / AA + .5) / AA) / H) * span * H / W + cy;
        // From in front and above; x goes right, y up, z towards the eye.
        double ox = u, oy = v * ct + 8 * st, oz = -v * st + 8 * ct, dx = 0, dy = -st, dz = -ct, t = 0; boolean hit = false;
        for (int k = 0; k < 110; k++) { double d = f.at(ox, oy + dy * t, oz + dz * t); if (d < .0012) { hit = true; break; } t += d * .8; if (t > 18) break; }
        if (!hit) {
          // What falls on the ground is darker under it.
          if (ground) { double g0 = (oy) / st; double gx = ox, gz = oz + dz * g0; double sh = 0; for (int k = 1; k <= 6; k++) { double h = k * .12; sh += Math.max(0, h - f.at(gx - h * .5, h, gz + h * .15)) / h; } double al = Math.min(.5, Math.max(0, sh / 6 - .08) * .8); double edge = Math.hypot((i + .5) / W - .5, (j + .5) / H - .5) * 2; al *= Math.max(0, Math.min(1, (.92 - edge) / .34)); A += al; }
          continue;
        }
        double x = ox, y = oy + dy * t, z = oz + dz * t, e = .003;
        if (only != null && !only.at(x, y, z)) continue;
        double nx = f.at(x + e, y, z) - f.at(x - e, y, z), ny = f.at(x, y + e, z) - f.at(x, y - e, z), nz = f.at(x, y, z + e) - f.at(x, y, z - e), n = len(nx, ny, nz) + 1e-9; nx /= n; ny /= n; nz /= n;
        double lx = lamp[0] - x, ly = lamp[1] - y, lz = lamp[2] - z, ld = len(lx, ly, lz); lx /= ld; ly /= ld; lz /= ld;
        double shadow = 1; { double q = .04; for (int k = 0; k < 26 && q < ld; k++) { double d = f.at(x + lx * q + nx * .02, y + ly * q + ny * .02, z + lz * q + nz * .02); shadow = Math.min(shadow, 9 * d / q + .1); if (d < .001) { shadow = 0; break; } q += Math.max(.03, d); } shadow = Math.max(0, Math.min(1, shadow)); }
        double ao = 0, w = 1; for (int k = 1; k <= 5; k++) { double h = .05 * k * 1.4; ao += (h - f.at(x + nx * h, y + ny * h, z + nz * h)) * w; w *= .68; } ao = Math.max(.15, Math.min(1, 1 - ao * 2.1));
        double dif = Math.max(0, nx * lx + ny * ly + nz * lz) * shadow * warm, amb = (.5 + .5 * ny) * sky * ao, rim = Math.pow(1 - Math.max(0, nz * ct + ny * st), 3) * .22 * ao;
        double[] c = paint.at(x, y, z, nx, ny, nz); double glow = c.length > 3 ? c[3] : 0;
        R += c[0] * (dif * 1.18 + amb * .78 + glow) + rim * .55; G += c[1] * (dif * .92 + amb * .88 + glow) + rim * .6; B += c[2] * (dif * .62 + amb * 1.1 + glow) + rim * .8; A += 1;
      }
      if (A <= 0) continue;
      double k = AA * AA; double al = A / k; R /= A; G /= A; B /= A;
      int r0 = tone(R), g0 = tone(G), b0 = tone(B); into.setRGB(i, j, ((int) (Math.min(1, al) * 255) << 24) | (r0 << 16) | (g0 << 8) | b0);
    } });
  }
  static int tone(double v) { v = Math.max(0, v); v = v * (1 + v * .16) / (1 + v * .42); return (int) Math.max(0, Math.min(255, Math.pow(v, 1 / 1.35) * 255)); }

  static double hill(double x, double y, double z, double px, double pz, double h, double rad, int seed) {
    double a = Math.atan2(z - pz, x - px), q = Math.hypot(x - px, z - pz);
    double ridge = (fbm(a * 1.6 + 9, y * 1.5 + seed, seed, 3) - .5) * .42 + (fbm(x * 3 + seed, z * 3 + y * 2, seed + 3, 4) - .5) * .2;
    double crag = Math.abs(fbm(x * 5 + seed, y * 4 + z * 5, seed + 9, 4) - .5) * .34;
    return Math.max(cone(x - px, y, z - pz, h, rad) * .72 + (ridge * .8 + crag - .05) * rad * .62 * Math.max(0, 1 - Math.max(0, y) / h * .3) + (q > rad * 1.6 ? (q - rad * 1.6) * .1 : 0), -y);
  }
  static void shapes() throws Exception {
    for (int v = 0; v < 3; v++) { final int n = v; sprite("tor" + v, S, S, () -> {
      double[] px = {-.52 + n * .07, .5 - n * .05, .02}, pz = {-.25, -.18, .28}, h = {1.25 + n * .06, 1.02 + n * .09, 1.38 - n * .08}, q = {.56, .52, .62};
      Scene3 f = (x, y, z) -> { double d = 9; for (int i = 0; i < 3; i++) d = join(d, hill(x, y, z, px[i], pz[i], h[i], q[i], 11 + i * 7 + n * 31), .12); return d; };
      march(f, (x, y, z, nx, ny, nz) -> { double g0 = grain(x * 2, y * 2, z * 2); double[] c = blend(rgb(0x3c3c4a), rgb(0x7a7884), g0); double snow = (y - .46 - (g0 - .5) * .9) * 5 * Math.max(0, ny + .34); return blend(c, rgb(0xeef4ff), snow); }, 2.35, .62, 0, .42, new double[]{-3.2, 3.6, 2.6}, 1.0, .5, true);
    }); }
    for (int v = 0; v < 3; v++) { final int n = v; sprite("ridge" + v, S, S, () -> {
      Scene3 f = (x, y, z) -> { double d = 9; for (int i = 0; i < 5; i++) d = join(d, hill(x, y, z, -.62 + i * .31, Math.sin(i * 2.1 + n) * .42, .34 + .16 * hash(i, n, 3), .34, 5 + i * 13 + n * 71), .16); return d; };
      march(f, (x, y, z, nx, ny, nz) -> blend(blend(rgb(0x51493d), rgb(0x8e836e), grain(x * 2.4, y * 2, z * 2.4)), rgb(0x56663c), Math.max(0, ny - .55) * 1.6 * grain(x + 4, 0, z)), 2.1, .66, 0, .12, new double[]{-3, 3.4, 2.4}, .95, .52, true);
    }); }
    for (int v = 0; v < 3; v++) { final int n = v; sprite("oldwood" + v, S, S, () -> {
      int N = 15; double[] px = new double[N], pz = new double[N], h = new double[N], tint = new double[N];
      for (int i = 0; i < N; i++) { double an = i * 2.399 + n, d = Math.sqrt((i + .5) / N) * .86; px[i] = Math.cos(an) * d; pz[i] = Math.sin(an) * d; h[i] = .46 + r.nextDouble() * .26; tint[i] = r.nextDouble(); }
      Scene3 f = (x, y, z) -> { double d = 9; for (int i = 0; i < N; i++) { double bx = x - px[i], bz = z - pz[i]; if (Math.hypot(bx, bz) > .42) { d = Math.min(d, Math.hypot(bx, bz) - .34); continue; } double fray = (fbm(bx * 11 + i, y * 13 + bz * 9, i, 2) - .5) * .035; double e = Math.min(cone(bx, y - h[i] * .18, bz, h[i] * .5, .2), Math.min(cone(bx, y - h[i] * .4, bz, h[i] * .45, .16), cone(bx, y - h[i] * .62, bz, h[i] * .42, .115))) + fray; d = Math.min(d, Math.min(e, Math.max(Math.hypot(bx, bz) - .035, Math.abs(y - .08) - .1))); } return d * .75; };
      march(f, (x, y, z, nx, ny, nz) -> { int best = 0; double bd = 9; for (int i = 0; i < N; i++) { double d = Math.hypot(x - px[i], z - pz[i]); if (d < bd) { bd = d; best = i; } } if (y < h[best] * .16 && bd < .06) return rgb(0x4a3626); return blend(blend(rgb(0x1f4434), rgb(0x47693a), tint[best]), rgb(0x86985a), Math.max(0, ny - .1) * grain(x * 3, y * 3, z * 3) * .7); }, 2.2, .68, 0, .2, new double[]{-3, 3.8, 2.6}, 1.0, .5, true);
    }); }
    for (int v = 1; v <= 4; v++) { final int n = v; sprite("hold" + v, S, S, () -> {
      int N = 3 + n * 4; double[] px = new double[N], pz = new double[N], rot = new double[N], sz = new double[N]; int[] roof = new int[N]; int made = 0;
      for (int i = 0; made < N && i < 80; i++) { double an = i * 2.399 + .7, d = .3 + Math.sqrt((i + .5) / (N * 1.5)) * (.3 + n * .11); double x = Math.cos(an) * d, z = Math.sin(an) * d * .9; if (z > .16 && Math.abs(x) < .16) continue; px[made] = x; pz[made] = z; rot[made] = r.nextDouble() * 3.14; sz[made] = .085 + r.nextDouble() * .03; roof[made] = new int[]{0x9a4e3c, 0x7c6450, 0x56687a, 0x8a7440}[r.nextInt(4)]; made++; }
      final int M = made; final double wall = .52 + n * .075, th = .52 + n * .12;
      Scene3 f = (x, y, z) -> {
        double d = 9;
        for (int i = 0; i < M; i++) { double bx = x - px[i], bz = z - pz[i], c0 = Math.cos(rot[i]), s0 = Math.sin(rot[i]), hx = bx * c0 + bz * s0, hz = -bx * s0 + bz * c0, k = sz[i]; if (Math.hypot(bx, bz) > .3) { d = Math.min(d, Math.hypot(bx, bz) - .2); continue; } d = Math.min(d, box(hx, y - k * .7, hz, k * 1.15, k * .7, k * .85, .004)); double ry = y - k * 1.4; d = Math.min(d, Math.max(Math.max((Math.abs(hz) * .75 + ry - k * .72) * .8, -ry), Math.abs(hx) - k * 1.28)); }
        double q = Math.hypot(x, z); double tower = Math.max(q - (.115 - y * .035) + .006 * Math.cos(Math.atan2(z, x) * 8), Math.max(-y, y - th)); tower = Math.min(tower, Math.max(q - .135, Math.abs(y - th) - .035)); tower = Math.min(tower, Math.max(Math.abs(q - .1) - .022, Math.abs(y - th - .05) - .05)); d = Math.min(d, tower);
        if (n >= 3) { double a = Math.atan2(z, x); double ring = Math.max(Math.abs(q - wall) - .03, y - .16 - (Math.cos(a * 46) > 0 ? .03 : 0)); d = Math.min(d, Math.max(ring, -y)); double sect = Math.PI / 5, aa = a - sect * Math.round(a / sect); double tx = Math.cos(aa) * q - wall, tz = Math.sin(aa) * q; d = Math.min(d, Math.max(Math.hypot(tx, tz) - .06, Math.max(y - .26, -y))); }
        return d * .8; };
      march(f, (x, y, z, nx, ny, nz) -> { double q = Math.hypot(x, z); if (q < .16 && y > .02) { double a = Math.atan2(z, x); boolean win = Math.abs(Math.sin(a * 2 + .78)) > .93 && (y * 5.2 % 1) > .4 && (y * 5.2 % 1) < .75 && y < th - .1 && y > .16; if (win) return new double[]{1, .75, .35, 1.4}; return blend(rgb(0x8a7d68), rgb(0xcfc1a4), grain(x * 5, y * 5, z * 5)); }
        if (n >= 3 && q > wall - .09) return blend(rgb(0x5c564c), rgb(0x9a9284), grain(x * 6, y * 6, z * 6));
        for (int i = 0; i < M; i++) { double bx = x - px[i], bz = z - pz[i], k = sz[i]; if (Math.hypot(bx, bz) < k * 1.7) { if (y > k * 1.36) return blend(rgb(roof[i]), rgb(0x2a1c18), grain(x * 9, y * 9, z * 9) * .5); double c0 = Math.cos(rot[i]), s0 = Math.sin(rot[i]), hx = bx * c0 + bz * s0, hz = -bx * s0 + bz * c0; boolean win = y > k * .5 && y < k * 1.05 && (Math.abs(Math.abs(hx) - k * .5) < k * .2 || Math.abs(hz) < k * .22); if (win && ny < .4) return new double[]{1, .72, .32, 1.25}; return blend(rgb(0x8f7c62), rgb(0xc2ad8a), grain(x * 7, y * 7, z * 7)); } }
        return rgb(0x8a8070); }, 2.05, .62, 0, .3, new double[]{-1.6, 2.9, 2.2}, 1.0, .46, true);
      double y0 = S / 2.0 - ((th + .06) * Math.cos(.62) - .3) * S / 2.05; fill(circle(S / 2.0, y0 - 4, 32), glow(S / 2.0, y0 - 4, 32, a(c(0xffa53d), .7)));
    }); }
    for (int v = 0; v < 3; v++) { final int n = v; sprite("ruins" + v, S, S, () -> {
      Scene3 f = (x, y, z) -> { double d = 9; for (int i = 0; i < 9; i++) { double an = i * 2.399 + n, q = Math.sqrt((i + .5) / 9) * .78, bx = x - Math.cos(an) * q, bz = z - Math.sin(an) * q, h = .12 + hash(i, n, 8) * .4; double lean = (hash(i, n, 9) - .5) * .16; double cut = (bx + bz) * .5 + (fbm(bx * 8 + i, bz * 8, i, 2) - .5) * .2; d = Math.min(d, Math.max(Math.hypot(bx - y * lean, bz) - .06 + .006 * Math.cos(Math.atan2(bz, bx - y * lean) * 9), Math.max(y - h + cut, -y))); } for (int i = 0; i < 3; i++) d = Math.min(d, box(x - Math.cos(i * 2.1 + n) * .5, y - .04, z - Math.sin(i * 2.1 + n) * .45, .16, .035, .05, .008)); return d * .8; };
      march(f, (x, y, z, nx, ny, nz) -> blend(rgb(0x8e8063), rgb(0xe8dcbe), grain(x * 4, y * 4, z * 4)), 2.1, .66, 0, .14, new double[]{-3, 3.4, 2.4}, 1.0, .5, true);
    }); }
  }
  /** Models made of simple solids, each with its color. Cloth is drawn apart, to be tinted. */
  static final class Kit {
    final ArrayList<double[]> a = new ArrayList<>(); final ArrayList<double[]> col = new ArrayList<>(); final ArrayList<Boolean> cloth = new ArrayList<>(); final ArrayList<double[]> joint = new ArrayList<>(); double ox, oz, oy, rot, k = 1;
    /** The joint that is being built on: three rows of a turn and a move, or null. */
    double[] m = null; final ArrayDeque<double[]> held = new ArrayDeque<>(); static final double[] STILL = {1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0};
    Kit at(double x, double z, double turn, double scale) { ox = x; oz = z; oy = 0; rot = turn; k = scale; m = null; held.clear(); return this; }
    Kit push() { held.push(m == null ? STILL : m); if (m == null) m = STILL; return this; }
    Kit pop() { m = held.pop(); if (m == STILL) m = null; return this; }
    Kit then(double... n) { double[] o = new double[12], b = m == null ? STILL : m; for (int i = 0; i < 3; i++) for (int j = 0; j < 4; j++) { double v = j == 3 ? b[i * 4 + 3] : 0; for (int q = 0; q < 3; q++) v += b[i * 4 + q] * n[q * 4 + j]; o[i * 4 + j] = v; } m = o; return this; }
    Kit move(double x, double y, double z) { return then(1, 0, 0, x, 0, 1, 0, y, 0, 0, 1, z); }
    /** Turns what follows about an axis: forward and down, around, or sideways. */
    Kit pitch(double an) { double c = Math.cos(an), s0 = Math.sin(an); return then(1, 0, 0, 0, 0, c, -s0, 0, 0, s0, c, 0); }
    Kit yaw(double an) { double c = Math.cos(an), s0 = Math.sin(an); return then(c, 0, s0, 0, 0, 1, 0, 0, -s0, 0, c, 0); }
    Kit roll(double an) { double c = Math.cos(an), s0 = Math.sin(an); return then(c, -s0, 0, 0, s0, c, 0, 0, 0, 0, 1, 0); }
    void add(int color, boolean c, double... p) { a.add(p); double[] v = rgb(color & 0xffffff); col.add(v); cloth.add(c); joint.add(m == STILL ? null : m); }
    double[] w(double x, double y, double z) { if (m != null) { double x1 = m[0] * x + m[1] * y + m[2] * z + m[3], y1 = m[4] * x + m[5] * y + m[6] * z + m[7]; z = m[8] * x + m[9] * y + m[10] * z + m[11]; x = x1; y = y1; } double c = Math.cos(rot), s0 = Math.sin(rot); return new double[]{ox + (x * c + z * s0) * k, oy + y * k, oz + (-x * s0 + z * c) * k}; }
    Kit rod(int color, double ax, double ay, double az, double bx, double by, double bz, double r0, double r1) { double[] p = w(ax, ay, az), q = w(bx, by, bz); add(color, false, 0, p[0], p[1], p[2], q[0], q[1], q[2], r0 * k, r1 * k); return this; }
    Kit egg(int color, double x, double y, double z, double rx, double ry, double rz) { double[] p = w(x, y, z); add(color, false, 1, p[0], p[1], p[2], rx * k, ry * k, rz * k, rot); return this; }
    Kit box(int color, double x, double y, double z, double hx, double hy, double hz, double turn, double round) { double[] p = w(x, y, z); add(color, false, 2, p[0], p[1], p[2], hx * k, hy * k, hz * k, rot + (m == null ? turn : 0), round * k); return this; }
    Kit cyl(int color, double x, double y, double z, double h, double r0, double r1) { double[] p = w(x, y, z); add(color, false, 3, p[0], p[1], p[2], h * k, r0 * k, r1 * k, rot); return this; }
    Kit ring(int color, double x, double y, double z, double R, double r0, double tip) { double[] p = w(x, y, z); add(color, false, 4, p[0], p[1], p[2], R * k, r0 * k, tip, rot); return this; }
    /** Half a shell, open above and higher at its ends. */
    Kit hull(int color, double x, double y, double z, double L, double h, double b) { double[] p = w(x, y, z); add(color, false, 5, p[0], p[1], p[2], L * k, h * k, b * k, rot); return this; }
    /** A sheet with three corners: along `x`, and up. It bulges. */
    Kit sail(int color, double x, double y, double z, double wide, double high, double bulge) { double[] p = w(x, y, z); add(color, false, 6, p[0], p[1], p[2], wide * k, high * k, bulge * k, rot); return this; }
    /** The last one is cloth. */
    Kit cloth() { cloth.set(cloth.size() - 1, true); return this; }
    /** The last one glows. */
    Kit glow(double g0) { double[] c = col.get(col.size() - 1); col.set(col.size() - 1, new double[]{c[0], c[1] * .86, c[2] * .6, g0 * .42}); return this; }
    double one(int at, double x, double y, double z) {
      double[] p = a.get(at);
      if (p[0] == 0) { double px = x - p[1], py = y - p[2], pz = z - p[3], dx = p[4] - p[1], dy = p[5] - p[2], dz = p[6] - p[3], t = Math.max(0, Math.min(1, (px * dx + py * dy + pz * dz) / (dx * dx + dy * dy + dz * dz + 1e-9))); return len(px - dx * t, py - dy * t, pz - dz * t) - (p[7] + (p[8] - p[7]) * t); }
      double turn = p[7], px = x - p[1], py = y - p[2], pz = z - p[3], c = Math.cos(turn), s0 = Math.sin(turn), qx = px * c - pz * s0, qy = py, qz = px * s0 + pz * c;
      double[] j = joint.get(at); if (j != null) { double a0 = j[0] * qx + j[4] * qy + j[8] * qz, a1 = j[1] * qx + j[5] * qy + j[9] * qz; qz = j[2] * qx + j[6] * qy + j[10] * qz; qx = a0; qy = a1; }
      switch ((int) p[0]) {
        case 1: return Art.egg(qx, qy, qz, p[4], p[5], p[6]);
        case 2: return Art.box(qx, qy, qz, p[4], p[5], p[6], p[8]);
        case 3: { double t = Math.max(0, Math.min(1, qy / p[4])), q = Math.hypot(qx, qz) - (p[5] + (p[6] - p[5]) * t); return Math.max(q * .9, Math.max(-qy, qy - p[4])); }
        case 5: { double u = qx / p[4], d = (len(u, qy / p[5], qz / (p[6] * (1 - .25 * u * u))) - 1) * p[5] * .55, top = qy - u * u * u * u * p[5] * .55 - .0; return Math.max(Math.max(d, top), -Math.max((len(u / .93, (qy - .03) / p[5] / .86, qz / p[6] / .84) - 1) * p[5] * .5, -qy - p[5] * .5)) * .8 ; }
        case 6: { double u = qx / p[4], v = qy / p[5], s2 = Math.max(0, 1 - u - v), bz = p[6] * 4 * Math.max(0, Math.min(1, u)) * Math.max(0, s2) ; double e = Math.max(Math.max(-qx * Math.signum(p[4]), -qy), -(1 - u - v) * Math.min(Math.abs(p[4]), p[5]) * .7); return Math.max(Math.abs(qz - bz) - .008, e) * .75; }
        default: return p[6] > .5 ? Math.hypot(Math.hypot(qx, qy) - p[4], qz) - p[5] : Math.hypot(Math.hypot(qx, qz) - p[4], qy) - p[5];
      }
    }
    /** A ball around one of them. */
    double[] around(int at) { double[] p = a.get(at); switch ((int) p[0]) { case 0: return new double[]{(p[1] + p[4]) / 2, (p[2] + p[5]) / 2, (p[3] + p[6]) / 2, len(p[4] - p[1], p[5] - p[2], p[6] - p[3]) / 2 + Math.max(p[7], p[8])}; case 1: return new double[]{p[1], p[2], p[3], Math.max(p[4], Math.max(p[5], p[6]))}; case 2: return new double[]{p[1], p[2], p[3], len(p[4], p[5], p[6]) + p[8]}; case 3: return new double[]{p[1], p[2], p[3], p[4] + Math.max(p[5], p[6])}; case 5: return new double[]{p[1], p[2], p[3], p[4] * 1.1}; case 6: return new double[]{p[1], p[2], p[3], Math.max(Math.abs(p[4]), p[5]) + Math.abs(p[6]) + .03}; default: return new double[]{p[1], p[2], p[3], p[4] + p[5]}; } }
    /** Where a picture of it would have something, as `march` sees it. */
    int[] window(int W, int H, double span, double tilt, double cx, double cy) {
      double ct = Math.cos(tilt), st = Math.sin(tilt), x0 = 1e9, y0 = 1e9, x1 = -1e9, y1 = -1e9;
      for (int i = 0; i < a.size(); i++) { double[] b = around(i); double u = b[0] - cx, v = b[1] * ct - b[2] * st - cy, px = (u / span + .5) * W, py = (.5 - v / span * W / H) * H, rad = b[3] / span * W + 2; x0 = Math.min(x0, px - rad); x1 = Math.max(x1, px + rad); y0 = Math.min(y0, py - rad); y1 = Math.max(y1, py + rad); }
      return new int[]{(int) x0, (int) y0, (int) x1 + 1, (int) y1 + 1};
    }
    int nearest(double x, double y, double z) { int b = 0; double bd = 99; for (int i = 0; i < a.size(); i++) { double d = one(i, x, y, z); if (d < bd) { bd = d; b = i; } } return b; }
    double floor = 0;
    Kit floor(double y) { floor = y; return this; }
    double[][] balls;
    double at(double x, double y, double z) {
      double[][] b = balls; if (b == null || b.length != a.size()) { b = new double[a.size()][]; for (int i = 0; i < b.length; i++) b[i] = around(i); balls = b; }
      double d = 99; for (int i = 0; i < b.length; i++) { double[] q = b[i]; if (len(x - q[0], y - q[1], z - q[2]) - q[3] < d) d = Math.min(d, one(i, x, y, z)); } return Math.max(d * .85, floor - y); }
    Paint3 paint(boolean plain) { return (x, y, z, nx, ny, nz) -> { int i = nearest(x, y, z); double[] c = col.get(i); double g0 = c.length > 3 ? c[3] : 0; double[] v = cloth.get(i) ? new double[]{.86, .86, .86} : c; if (plain || g0 > 0) return new double[]{v[0], v[1], v[2], g0}; double t = .16 * grain(x * 7, y * 7, z * 7); return new double[]{v[0] * (1 - t), v[1] * (1 - t), v[2] * (1 - t), 0}; }; }
  }
  static final int SKIN = 0xd8a47c, IRON = 0xb4bcc8, DARK = 0x3a3a44, WOODC = 0x7a5432, LEATHER = 0x6a4a34, BRASSC = 0xd8ac54, BONE = 0xe8dcc0;
  static void render(String id, int w, int h, Kit kit, double span, double tilt, double cx, double cy, boolean ground) throws Exception { sprite(id, w, h, () -> march(kit::at, kit.paint(false), span, tilt, cx, cy, new double[]{-2.4, 3.2, 3.0}, 1.08, .5, ground)); }
  /** What is done, as a part of a step or of a blow. */
  static final class Pose { double step = 0, stride = 0, blow = -1; }
  /** What is in a hand, which is where it begins. The hand points up, and forward is `z`. `beat` is 0 to 3 in a blow, or -1. */
  static void held(Kit q, String arm, int beat) {
    switch (arm) {
      case "clubs": q.rod(WOODC, 0, -.1, 0, 0, .26, .03, .018, .052); for (int i = 0; i < 4; i++) q.egg(IRON, Math.cos(i * 1.57) * .045, .2 + (i % 2) * .04, .03 + Math.sin(i * 1.57) * .045, .018, .018, .018); break;
      case "blades": q.rod(LEATHER, 0, -.07, 0, 0, .04, 0, .016, .016).egg(BRASSC, 0, -.08, 0, .022, .022, .022).box(BRASSC, 0, .05, 0, .012, .012, .06, 0, .004).rod(0xdce4f0, 0, .06, 0, 0, .46, .03, .028, .006); break;
      case "pikes": q.rod(WOODC, 0, -.34, 0, 0, .78, 0, .014, .014).rod(0xdce4f0, 0, .76, 0, 0, .96, 0, .036, .002).rod(0xdce4f0, 0, .76, 0, 0, .8, .1, .016, .012).rod(0xdce4f0, 0, .8, .1, 0, .72, .11, .012, .003); break;
      case "firepots": if (beat != 2 && beat != 3) q.egg(0x8a5238, 0, .1, 0, .085, .09, .085).cyl(0x5a3424, 0, .17, 0, .04, .04, .045).egg(0xffa040, 0, .25, 0, .04, .065, .04).glow(1.6); break;
      case "guns": q.rod(WOODC, 0, -.16, 0, 0, .08, 0, .032, .024).rod(0x565c68, 0, .04, .005, 0, .46, .02, .018, .015).box(BRASSC, 0, .06, 0, .022, .03, .022, 0, .004); if (beat == 2) q.egg(0xfff0b0, 0, .56, .02, .06, .1, .06).glow(2.2).egg(0xffb040, 0, .68, .02, .035, .07, .035).glow(1.8); else q.egg(0xfff0b0, 0, .08, .03, .02, .02, .02).glow(1.3); break;
      case "none": q.rod(WOODC, 0, -.12, 0, 0, .34, 0, .016, .016).box(IRON, 0, .34, .03, .03, .03, .09, 0, .01); break;
      default: break;
    }
  }
  static void bow(Kit q, double draw, boolean nocked) {
    for (int i = 0; i < 8; i++) { double t0 = -1.15 + i * .2875, t1 = t0 + .2875; q.rod(WOODC, 0, Math.sin(t0) * .34, Math.cos(t0) * .14 - .07, 0, Math.sin(t1) * .34, Math.cos(t1) * .14 - .07, .016, .016); }
    q.rod(BONE, 0, -.31, -.01, 0, 0, -.02 - draw, .006, .006).rod(BONE, 0, .31, -.01, 0, 0, -.02 - draw, .006, .006);
    if (nocked) q.rod(BONE, 0, 0, -.02 - draw, 0, 0, .34 - draw, .009, .009).rod(IRON, 0, 0, .34 - draw, 0, 0, .4 - draw, .02, .002);
  }
  /** Both arms and what they hold, from shoulders at a height. `swing` is of a step. */
  static void arms(Kit q, String arm, int beat, double swing, double lean, double sy, double wide, double size) {
    double l = .17 * size, x = wide;
    double[] right = {-.35 - swing * .5, -.55}, left = {-.2 + swing * .6, -.5}, hand = {.5, 0}; // shoulder, elbow; then how the thing in it is held
    boolean two = arm.equals("pikes") || arm.equals("guns");
    switch (arm) {
      case "clubs": case "blades": case "none": if (beat >= 0) { right = new double[][]{{-2.6, -.9}, {-1.9, -.4}, {-.75, -.1}, {-.5, -.4}}[beat]; hand[0] = new double[]{-.5, .5, 1.35, .9}[beat]; } else hand[0] = .55 + swing * .1; break;
      case "pikes": if (beat >= 0) { right = new double[][]{{-.2, -1.5}, {-.5, -1.2}, {-1.35, -.15}, {-.7, -1}}[beat]; hand[0] = 1.5; left = new double[]{-1.1, -.4}; } else { right = new double[]{-.5, -.9}; hand[0] = .06; } break;
      case "firepots": if (beat >= 0) { right = new double[][]{{.6, -1.2}, {-2.4, -1.1}, {-1.5, -.2}, {-.8, -.3}}[beat]; hand[0] = beat == 0 ? -.4 : 0; } else { right = new double[]{-.6, -1}; hand[0] = .1; } break;
      case "guns": if (beat >= 0) { right = new double[]{-.9, beat == 3 ? -1.3 : -1.1}; left = new double[]{-1.3, -.35}; hand[0] = beat == 3 ? 1.15 : 1.55; } else { right = new double[]{-.4, -1.1}; left = new double[]{-.9, -.9}; hand[0] = .75; } break;
      default: break;
    }
    if (arm.equals("bows")) { boolean up = beat >= 0; double draw = beat == 1 ? .2 : beat == 0 ? .08 : 0; left = up ? new double[]{-1.5, -.06} : new double[]{-.8, -.8}; right = up ? new double[][]{{-1.3, -.5}, {-1.0, -2.0}, {-1.0, -2.2}, {-.8, -.9}}[beat] : new double[]{-.5 - swing * .3, -.9}; }
    for (int s = -1; s <= 1; s += 2) {
      double[] an = s > 0 ? right : left;
      q.push().move(s * x, sy, 0).pitch(an[0]).rod(0xffffff, 0, 0, 0, 0, -l, 0, .05 * size, .042 * size).cloth(); q.move(0, -l, 0).pitch(an[1]).rod(0xffffff, 0, 0, 0, 0, -l * .9, 0, .042 * size, .036 * size).cloth(); q.egg(SKIN, 0, -l * 1.08, 0, .04 * size, .042 * size, .04 * size); q.move(0, -l * 1.08, 0).pitch(-an[0] - an[1]);
      if (s > 0 && !arm.equals("bows") && !arm.equals("mortars")) { q.pitch(hand[0] - lean); held(q, arm, beat); }
      if (s < 0 && arm.equals("bows")) { q.pitch((beat >= 0 ? 0 : .35) - lean); bow(q, beat == 1 ? .2 : beat == 0 ? .06 : 0, beat == 0 || beat == 1); }
      q.pop();
    }
  }
  /** A soldier, arm and all, who faces right. `step` goes around once in two paces, `stride` is how long they are. */
  static void soldier(Kit q, double turn, boolean heavy, String arm, Pose p) {
    q.at(0, 0, turn, 1); double w = heavy ? 1.2 : 1, sw = Math.sin(p.step) * p.stride; int beat = (int) p.blow;
    double bob = p.stride * (Math.abs(Math.cos(p.step)) * .035 - .02), lean = p.stride * .12 + (beat == 2 ? .22 : beat == 1 ? .05 : beat == 0 ? -.16 : 0), down = beat == 2 ? -.02 : 0;
    q.push().move(0, bob + down, 0);
    for (int s = -1; s <= 1; s += 2) { // legs
      double an = -s * sw * .62 + (beat >= 0 ? -s * .38 : 0), knee = p.stride * Math.max(0, Math.cos(p.step) * s) * .95 + (beat >= 0 ? .22 : 0);
      q.push().move(s * .066 * w, .3, 0).pitch(an).rod(0x4a3a30, 0, 0, 0, 0, -.13, 0, .058 * w, .05 * w).move(0, -.13, 0).pitch(knee).rod(LEATHER, 0, 0, 0, 0, -.13, 0, .05 * w, .046 * w).egg(heavy ? 0x5a5e68 : 0x3a2a20, 0, -.148, .024, .048 * w, .034, .078 * w).pop();
    }
    q.move(0, .2, 0).pitch(lean).move(0, -.2, 0);
    q.move(0, .04, 0); q.cyl(0xffffff, 0, .18, 0, .18, .14 * w, .1 * w).cloth(); q.egg(0xffffff, 0, .19, -.01, .14 * w, .04, .13 * w).cloth();
    q.egg(heavy ? IRON : 0xffffff, 0, .41, 0, .13 * w, .115, .105 * w); if (!heavy) q.cloth(); else q.box(0xffffff, 0, .37, .1, .06, .1, .012, 0, .008).cloth();
    q.ring(LEATHER, 0, .29, 0, .112 * w, .02, 0).egg(BRASSC, 0, .29, .125 * w, .026, .024, .012);
    if (heavy) { for (int s = -1; s <= 1; s += 2) q.egg(IRON, s * .15, .485, 0, .075, .055, .08).egg(BRASSC, s * .15, .5, .07, .014, .014, .014); } else { q.ring(0xffffff, 0, .505, .005, .07, .036, 0).cloth(); q.box(LEATHER, 0, .4, -.13, .075, .085, .035, 0, .02); }
    arms(q, arm, beat, sw, beat >= 0 ? lean : 0, .47, .135 * w, 1);
    // The head keeps level.
    q.push().move(0, .5, 0).pitch(-lean * .7 - .1).yaw(-.42).move(0, -.5, 0);
    q.egg(SKIN, 0, .61, .012, .085, .09, .086).egg(SKIN, 0, .6, .098, .014, .016, .016);
    for (int s = -1; s <= 1; s += 2) q.egg(0x1a1210, s * .034, .622, .087, .015, .02, .011);
    if (heavy) { q.egg(IRON, 0, .675, -.012, .098, .074, .1).ring(0x8a909c, 0, .662, -.008, .094, .014, 0).box(IRON, 0, .61, .1, .01, .04, .008, 0, .003).rod(0xffffff, 0, .72, -.03, 0, .78, -.1, .03, .012).cloth(); q.rod(0xffffff, 0, .78, -.1, 0, .72, -.17, .03, .01).cloth(); }
    else { q.egg(0xffffff, 0, .685, -.026, .092, .062, .094).cloth(); q.rod(0xffffff, 0, .68, -.06, 0, .62, -.14, .05, .02).cloth(); q.ring(0xffffff, 0, .662, -.016, .08, .019, 0).cloth(); }
    q.pop().pop();
  }
  /** A walking bird with a rider. */
  static void bird(Kit q, String arm, Pose p) {
    q.at(0, 0, .62, .92); double sw = Math.sin(p.step) * p.stride, bob = p.stride * (Math.abs(Math.cos(p.step)) * .06 - .03); int beat = (int) p.blow;
    q.push().move(0, bob, beat == 2 ? .05 : 0).pitch(beat == 2 ? .12 : beat == 0 ? -.14 : 0);
    for (int s = -1; s <= 1; s += 2) { double an = -s * sw * .6, knee = p.stride * Math.max(0, Math.cos(p.step) * s); q.push().move(s * .07, .4, 0).pitch(an - .2 - knee * .5).rod(0x7a8468, 0, 0, 0, 0, -.18, 0, .07, .034).move(0, -.18, 0).pitch(.45 + knee).rod(BRASSC, 0, 0, 0, 0, -.2, 0, .024, .02).move(0, -.2, 0).pitch(-.25 - knee * .5 - an * .6); for (int t = -1; t <= 1; t++) q.rod(BRASSC, 0, 0, 0, t * .05, -.012, .1, .02, .008); q.rod(BRASSC, 0, 0, 0, 0, -.01, -.06, .016, .008).pop(); }
    q.egg(0x8f9a78, 0, .48, 0, .15, .16, .25).egg(0x6f7a5c, 0, .52, -.2, .09, .09, .16); for (int t = -1; t <= 1; t++) q.rod(0x5a644a, t * .04, .54, -.28, t * .08, .62, -.44, .04, .012); for (int s = -1; s <= 1; s += 2) q.egg(0x76815f, s * .13, .5, -.04, .05, .1, .18);
    double neck = sw * .06 + (beat == 2 ? .3 : beat == 0 ? -.2 : 0);
    q.push().move(0, .54, .17).pitch(neck).rod(0x8f9a78, 0, 0, 0, 0, .32, .13, .08, .046).egg(0xa8b48c, 0, .35, .17, .066, .068, .08).rod(0xf0a840, 0, .34, .22, 0, .31, .34, .036, .008); for (int s = -1; s <= 1; s += 2) q.egg(0x14100c, s * .058, .37, .195, .014, .016, .014); q.rod(0xd06040, 0, .4, .15, 0, .48, .08, .03, .008).rod(LEATHER, -.05, .33, .22, .05, .33, .22, .014, .014).pop();
    q.egg(0xffffff, 0, .58, -.02, .165, .09, .15).cloth(); q.ring(BRASSC, 0, .56, -.02, .15, .014, 0);
    for (int s = -1; s <= 1; s += 2) q.rod(0xffffff, s * .1, .62, .02, s * .17, .48, .08, .05, .04).cloth().rod(LEATHER, s * .17, .48, .08, s * .17, .36, .04, .04, .036).egg(0x3a2a20, s * .17, .35, .07, .036, .028, .06);
    q.push().move(0, .2, -.02); q.cyl(0xffffff, 0, .4, 0, .22, .11, .09).cloth(); q.egg(0xffffff, 0, .62, 0, .11, .08, .09).cloth(); q.ring(0xffffff, 0, .7, .005, .06, .032, 0).cloth();
    arms(q, arm.equals("mortars") ? "guns" : arm.equals("none") ? "x" : arm, beat, sw * .3, beat == 2 ? .12 : beat == 0 ? -.14 : 0, .66, .115, .9);
    q.egg(SKIN, 0, .79, .012, .07, .078, .072).egg(SKIN, 0, .78, .084, .012, .014, .014); for (int s = -1; s <= 1; s += 2) q.egg(0x1a1210, s * .028, .8, .076, .013, .017, .01); q.egg(0xffffff, 0, .845, -.024, .078, .054, .08).cloth(); q.rod(0xffffff, 0, .85, -.05, 0, .79, -.13, .044, .016).cloth();
    q.pop().pop();
  }
  /** What is sailed, driven or flown; `t` goes around as it moves. */
  static void craft(Kit q, String body, String arm, double t) {
    double s1 = Math.sin(t), c1 = Math.cos(t);
    switch (body) {
      case "boats":
        q.at(0, 0, -.25, 1); q.hull(0x8a6040, 0, .24, 0, .68, .24, .24).hull(0x5a3c26, 0, .255, 0, .69, .05, .25).box(0x6a4a30, 0, .17, 0, .46, .012, .14, 0, .01); for (int i = -1; i <= 1; i++) q.box(0x7a5436, i * .2, .23, 0, .03, .012, .2, 0, .004);
        q.rod(WOODC, .5, .2, 0, .7, .44, 0, .035, .02).rod(WOODC, -.02, .1, 0, -.02, 1.16, 0, .026, .016).rod(WOODC, -.02, .42, .02, .46, .44, .02, .014, .012).rod(BONE, -.02, 1.12, 0, .66, .42, 0, .005, .005).rod(BONE, -.02, 1.12, 0, -.62, .3, 0, .005, .005);
        q.sail(0xffffff, .0, .45, .02, .46, .66, .09 + .035 * s1).cloth(); q.sail(0xffffff, -.04, .42, .02, -.42, .56, .07 - .03 * s1).cloth();
        q.box(0xffffff, .05 + .01 * c1, 1.2, .02 * s1, .07, .035, .006, 0, .004).cloth(); q.egg(0xffd27a, .7, .5, 0, .045, .055, .045).glow(1.6); for (int j = -1; j <= 1; j += 2) for (int i = 0; i < 3; i++) q.rod(WOODC, -.26 + i * .22, .24, j * .2, -.34 + i * .22 + .1 * c1, .04 + .06 * Math.max(0, s1), j * .42, .012, .02);
        q.egg(SKIN, -.44, .56, .04, .055, .06, .055).egg(0xffffff, -.44, .4, .04, .075, .12, .075).cloth(); q.egg(0xffffff, -.45, .6, .04, .06, .04, .06).cloth(); q.rod(WOODC, -.5, .42, .06, -.66, .3, .1, .014, .014); prow(q, arm); break;
      case "wheels":
        q.at(0, 0, .35, 1); q.box(0xffffff, 0, .36, 0, .42, .14, .25, 0, .03).cloth(); q.box(0x50545e, 0, .2, 0, .46, .06, .28, 0, .02).box(0x6a6e78, .28, .38, 0, .16, .1, .24, 0, .02).box(0x50545e, -.1, .58, 0, .2, .1, .18, 0, .03); q.box(0x3a3e48, .3, .42, .25, .1, .03, .01, 0, .004).egg(0xffd27a, .3, .42, .26, .08, .02, .008).glow(.9);
        for (int i = 0; i < 3; i++) for (int j = -1; j <= 1; j += 2) { double x = -.34 + i * .34; q.ring(0x3a3430, x, .17, j * .3, .13, .05, 1).egg(BRASSC, x, .17, j * .34, .04, .04, .03); for (int u = 0; u < 5; u++) { double an = u * 1.2566 - t; q.rod(0x8a6a44, x, .17, j * .325, x + Math.cos(an) * .12, .17 + Math.sin(an) * .12, j * .325, .02, .016); } }
        q.cyl(DARK, -.36, .5, -.12, .32, .05, .045).ring(BRASSC, -.36, .8, -.12, .05, .014, 0).egg(0xffd27a, .48, .34, .2, .05, .05, .05).glow(1.5).egg(0xffd27a, .48, .34, -.2, .05, .05, .05).glow(1.5); for (int i = 0; i < 7; i++) q.egg(BRASSC, -.3 + i * .1, .46, .262, .014, .014, .014);
        if (arm.equals("mortars")) q.rod(0x565c68, -.1, .66, 0, .16, .98, 0, .08, .1); else if (arm.equals("guns") || arm.equals("clubs")) q.rod(0x565c68, .05, .58, 0, .6, .66, 0, .045, .035); else if (arm.equals("firepots")) q.egg(0x8a5238, -.1, .76, 0, .12, .1, .12).egg(0xffa040, -.1, .9, 0, .06, .1, .06).glow(1.5); else if (arm.equals("bows")) q.rod(WOODC, -.1, .72, -.34, -.1, .72, .34, .025, .025).rod(WOODC, -.3, .72, 0, .3, .74, 0, .025, .02).rod(IRON, .3, .74, 0, .4, .745, 0, .03, .003); else if (!arm.equals("none")) for (int i = -1; i <= 1; i++) q.rod(0xdce4f0, .42, .3, i * .16, .74, .28, i * .2, .04, .004); break;
      case "iron":
        q.at(0, 0, -.2, 1); q.hull(0x5c626c, 0, .26, 0, .76, .26, .25).hull(0x3c4048, 0, .28, 0, .77, .06, .26).box(0x4a4e58, -.02, .24, 0, .5, .02, .17, 0, .01); for (int i = 0; i < 9; i++) q.egg(0x8a909c, -.5 + i * .13, .23, .24 - Math.pow((i - 4) / 5.0, 2) * .06, .012, .012, .012);
        q.box(0xffffff, -.06, .32, 0, .3, .08, .15, 0, .02).cloth(); q.box(0x6a6e78, -.1, .44, 0, .16, .08, .11, 0, .02).cyl(DARK, -.2, .5, 0, .36, .075, .065).ring(BRASSC, -.2, .8, 0, .07, .016, 0).rod(WOODC, .16, .3, 0, .16, .84, 0, .016, .01); q.box(0xffffff, .25, .76 + .012 * s1, .01 * c1, .09, .055, .006, 0, .004).cloth(); q.egg(0xffd27a, .74, .44, 0, .045, .05, .045).glow(1.6);
        for (int j = -1; j <= 1; j++) q.egg(BRASSC, -.3 + j * .16, .14, .24, .03, .03, .02); q.ring(0x7a5434, -.42, .2, .24, .17, .02, 1).egg(BRASSC, -.42, .2, .25, .04, .04, .03); for (int u = 0; u < 8; u++) { double an = u * .7854 - t * .125; q.rod(0x8a6240, -.42, .2, .24, -.42 + Math.cos(an) * .17, .2 + Math.sin(an) * .17, .24, .012, .012).box(0x9a7048, -.42 + Math.cos(an) * .17, .2 + Math.sin(an) * .17, .24, .03, .03, .05, 0, .006); } prow(q, arm); break;
      default:
        q.at(0, 0, .3, 1); q.oy = .42; for (int j = -1; j <= 1; j += 2) { q.push().move(0, .1, 0).pitch(-j * .2 * s1); q.rod(WOODC, 0, 0, 0, .06, .08, j * .78, .03, .012).rod(WOODC, -.26, 0, 0, -.26, .06, j * .7, .016, .01); q.push().pitch(-j * .05); q.box(0xffffff, -.1, .03, j * .38, .2, .012, .34, 0, .006).cloth(); q.pop().pop(); } q.egg(0x8a6040, .0, 0, 0, .44, .1, .1).rod(WOODC, -.38, .02, 0, -.74, .14, 0, .04, .02); q.box(0xffffff, -.72, .2, 0, .1, .1, .008, 0, .006).cloth(); q.box(0xffffff, -.72, .13 + .02 * c1, 0, .1, .008, .18, 0, .006).cloth(); q.egg(SKIN, .08, .2, 0, .06, .07, .06).egg(LEATHER, .07, .24, 0, .068, .05, .068).egg(DARK, .13, .2, 0, .02, .025, .05).ring(BRASSC, .46, .02, 0, .05, .014, 0).rod(WOODC, .5, -.24 * c1, -.24 * s1, .5, .24 * c1, .24 * s1, .02, .02).egg(0xffd27a, .42, -.1, 0, .045, .045, .045).glow(1.6);
        if (arm.equals("guns") || arm.equals("mortars")) q.rod(0x565c68, 0, -.06, .12, .5, -.04, .12, .025, .02).rod(0x565c68, 0, -.06, -.12, .5, -.04, -.12, .025, .02); else if (arm.equals("firepots")) for (int i = 0; i < 3; i++) q.egg(0x8a5238, -.2 + i * .18, -.14, 0, .06, .06, .06).egg(0xffa040, -.2 + i * .18, -.07, .02, .03, .03, .03).glow(1.4); else if (arm.equals("bows")) q.rod(WOODC, .06, .2, -.2, .06, .2, .2, .016, .016).rod(BONE, 0, .2, 0, .26, .22, 0, .01, .01); else if (!arm.equals("none")) q.rod(0xdce4f0, .4, -.02, 0, .78, -.04, 0, .03, .003);
    }
  }
  /** Pixels to a unit, and where the ground is in a frame: what is empty around it is cut away, and where it was is written down. */
  static final int UNIT = 120, FRAME = 264, FOOT = 200; static final StringBuilder frames = new StringBuilder();
  static void frame(String id, double tilt, Draw d) throws Exception {
    img = new BufferedImage(FRAME, FRAME, BufferedImage.TYPE_INT_ARGB); g = img.createGraphics(); d.run(); g.dispose();
    int x0 = FRAME, y0 = FRAME, x1 = -1, y1 = -1; for (int y = 0; y < FRAME; y++) for (int x = 0; x < FRAME; x++) if ((img.getRGB(x, y) >>> 24) > 3) { x0 = Math.min(x0, x); y0 = Math.min(y0, y); x1 = Math.max(x1, x); y1 = Math.max(y1, y); }
    if (x1 < 0) { x0 = FRAME / 2; y0 = FOOT; x1 = x0 + 1; y1 = y0 + 1; }
    BufferedImage o = new BufferedImage(x1 - x0 + 1, y1 - y0 + 1, BufferedImage.TYPE_INT_ARGB); o.createGraphics().drawImage(img, -x0, -y0, null); ImageIO.write(o, "png", new File(out, id + ".png")); names.add(id);
    frames.append(id + " " + (x0 - FRAME / 2) + " " + (y0 - FOOT) + " " + o.getWidth() + " " + o.getHeight() + "\n");
  }
  static void posed(String id, Kit q, double tilt) throws Exception {
    double span = FRAME / (double) UNIT, cy = (FOOT - FRAME / 2.0) / UNIT; double[] lamp = {-2.4, 3.2, 3.0}; int[] win = q.window(FRAME, FRAME, span, tilt, 0, cy); q.at(0, 0, 0);
    for (int layer = 0; layer < 2; layer++) { final boolean c = layer == 1; frame((c ? "t_" : "c_") + id, tilt, () -> { window = win; keep = (x, y, z) -> q.cloth.get(q.nearest(x, y, z)) == c; march(q::at, q.paint(false), span, tilt, 0, cy, lamp, 1.12, .54, false); window = null; keep = null; }); }
  }
  static void company(String body, String arm) throws Exception {
    boolean walks = body.equals("foot") || body.equals("heavy"), rides = body.equals("birds");
    if (walks || rides) {
      for (int f = -1; f < 10; f++) { Pose p = new Pose(); if (f >= 0 && f < 6) { p.step = f * Math.PI / 3; p.stride = 1; } if (f >= 6) p.blow = f - 6; if (p.blow >= 0 && (arm.equals("mortars") && walks)) continue; Kit q = new Kit().floor(-.02); if (walks) soldier(q, .85, body.equals("heavy"), arm, p); else bird(q, arm, p); posed(body + "_" + arm + (f < 0 ? "_i" : f < 6 ? "_w" + f : "_b" + (f - 6)), q, .42); }
    } else for (int f = 0; f < 4; f++) { Kit q = new Kit(); if (body.equals("wings")) q.floor(-9); craft(q, body, arm, f * Math.PI / 2 * (body.equals("wheels") ? .2 : 1)); posed(body + "_" + arm + "_w" + f, q, body.equals("wings") ? .56 : .44); }
  }
  static void prow(Kit q, String arm) {
    if (arm.equals("guns") || arm.equals("mortars")) for (int j = -1; j <= 1; j += 2) q.rod(0x3c4048, .2, .3, j * .06, .62, .38 + (arm.equals("mortars") ? .18 : 0), j * .1, .05, .042); else if (arm.equals("firepots")) q.egg(0x8a5238, .34, .34, 0, .09, .09, .09).egg(0xffa040, .34, .47, 0, .05, .08, .05).glow(1.6); else if (arm.equals("bows")) q.rod(WOODC, .4, .34, -.24, .4, .34, .24, .02, .02).rod(BONE, .24, .34, 0, .6, .36, 0, .014, .012); else if (!arm.equals("none")) q.rod(0xb4bcc8, .6, .16, 0, .9, .2, 0, .06, .006);
  }
  static void gear(String id) throws Exception {
    Kit q = new Kit().at(0, 0, .2, 1);
    switch (id) {
      case "torch": q.rod(WOODC, 0, 0, 0, .03, .62, 0, .03, .036).rod(0x3a2a20, .03, .58, 0, .035, .72, 0, .06, .055).egg(0xffb040, .04, .84, 0, .07, .14, .07).glow(1.7).egg(0xfff0b0, .04, .8, .05, .035, .07, .035).glow(2); break;
      case "packs": q.box(0x8a6a48, 0, .2, 0, .16, .18, .1, 0, .05).rod(0xb8a888, -.2, .44, 0, .2, .44, 0, .075, .075).rod(LEATHER, -.09, .04, .13, -.09, .4, .13, .02, .02).rod(LEATHER, .09, .04, .13, .09, .4, .13, .02, .02); break;
      case "veils": q.cyl(0x5a4a8a, 0, 0, 0, .62, .24, .06).egg(0x6a58a0, 0, .6, 0, .13, .14, .13).egg(0x0c0818, 0, .58, .07, .08, .09, .07).egg(0xd8c8ff, -.03, .6, .125, .016, .012, .01).glow(1.4).egg(0xd8c8ff, .03, .6, .125, .016, .012, .01).glow(1.4); break;
      case "shields": q.box(0xa08a60, 0, .34, 0, .2, .32, .03, 0, .05).box(BRASSC, 0, .34, .06, .03, .3, .012, 0, .01).box(BRASSC, 0, .4, .06, .18, .03, .012, 0, .01).egg(BRASSC, 0, .4, .08, .07, .07, .04); break;
      case "banner": q.rod(WOODC, 0, 0, 0, 0, 1.06, 0, .024, .02).egg(BRASSC, 0, 1.1, 0, .04, .05, .04).box(0xffc764, .2, .86, 0, .2, .15, .012, 0, .01).egg(0xd9653b, .2, .86, .02, .07, .09, .02); break;
      case "tools": q.rod(WOODC, -.14, 0, .04, .12, .62, 0, .028, .028).rod(IRON, -.08, .66, 0, .32, .52, 0, .034, .012).rod(WOODC, .2, 0, .08, -.06, .5, .02, .026, .026).box(IRON, -.09, .56, .02, .08, .1, .02, 0, .01); break;
      case "coals": q.cyl(DARK, 0, .2, 0, .16, .13, .2).rod(DARK, -.12, 0, .08, -.08, .22, .04, .018, .018).rod(DARK, .12, 0, .08, .08, .22, .04, .018, .018).rod(DARK, 0, 0, -.12, 0, .22, -.06, .018, .018); for (int i = 0; i < 8; i++) q.egg(i % 2 == 0 ? 0xff7a2d : 0xffc46b, Math.cos(i * .785) * .11, .37, Math.sin(i * .785) * .11, .06, .05, .06).glow(1.5); q.egg(0xffd27a, 0, .5, 0, .06, .12, .06).glow(1.8); break;
      case "salves": q.box(0xd8e0dc, 0, .16, 0, .18, .14, .11, 0, .03).box(0xc8483c, 0, .18, .13, .03, .09, .01, 0, .004).box(0xc8483c, 0, .18, .13, .09, .03, .01, 0, .004).rod(LEATHER, -.14, .3, 0, 0, .44, 0, .02, .02).rod(LEATHER, 0, .44, 0, .14, .3, 0, .02, .02); break;
      default: q.box(0xa87a48, -.06, .16, 0, .18, .15, .14, 0, .02).box(0x8a6238, .14, .1, .18, .12, .1, .1, .4, .02).egg(0xd8c08a, -.06, .42, 0, .12, .12, .12).egg(0xc8a868, .16, .28, .18, .09, .1, .09);
    }
    render("g_" + id, 96, 96, q, 1.24, .5, 0, .42, true);
    if (id.equals("torch") || id.equals("coals")) { BufferedImage m = ImageIO.read(new File(out, "g_" + id + ".png")); sprite("g_" + id, 96, 96, () -> { fill(circle(50, 30, 30), glow(50, 30, 30, a(c(0xffa53d), .7))); g.drawImage(m, 0, 0, null); }); }
  }
  static void horrors() throws Exception {
    String[] ids = {"wisp", "lurk", "spitter", "snuffer", "colossus", "choir"}; int[] eye = {0xd8b0ff, 0xff6aa8, 0x9dff7a, 0x7ab8ff, 0xffa84a, 0xf0e0ff};
    for (int i : new int[]{0, 1, 2, 4}) for (int f0 = 0; f0 < 6; f0++) { final int n = i; final double t = f0 * Math.PI / 3, beat = Math.sin(t), off = Math.cos(t); Kit e = new Kit().at(0, 0, 0, 1); Scene3 flesh;
      switch (n) {
        case 0: { double sx = Math.sin(.62 * 7 + t) * .04, lid = f0 == 4 ? .3 : 1; e.egg(eye[n], sx - .08, .62, .2, .04, .05 * lid, .03).glow(1.8).egg(eye[n], sx + .08, .62, .2, .04, .05 * lid, .03).glow(1.8); flesh = (x, y, z) -> { double q = Math.sin(y * 7 + t) * .07 * (1.2 - y); return join(Art.egg(x - q, y - .56, z, .24, .26 + .02 * beat, .22), Art.rod(x - q, y, z, 0, .5, 0, .1 * off, .06, .04 * beat, .13), .25) + (fbm(x * 7 + 3 + off * .2, y * 7 + z * 5 + beat * .2, 4, 3) - .5) * .08; }; break; }
        case 1: for (int j = 0; j < 5; j++) e.egg(eye[n], -.16 + j * .08, .46 + (j % 2) * .06, .3, .03, .03, .025).glow(1.8); flesh = (x, y, z) -> { double d = join(Art.egg(x, y - .4, z - .05, .36, .22, .3), Art.egg(x, y - .34, z + .28, .3 + .015 * beat, .26 + .02 * beat, .26), .2); for (int j = 0; j < 3; j++) { double bx = Math.abs(x), ph = t + j * 2.1 + (x < 0 ? 3.14 : 0), up = Math.max(0, Math.sin(ph)) * .16, fz = Math.cos(ph) * .1; d = join(d, Art.rod(bx, y, z, .26, .4, -.2 + j * .22, .52, .6 + up * .6, -.26 + j * .28 + fz * .5, .05), .06); d = join(d, Art.rod(bx, y, z, .52, .6 + up * .6, -.26 + j * .28 + fz * .5, .66, up, -.2 + j * .34 + fz, .034), .04); } return d + (fbm(x * 8 + 3, y * 8 + z * 6, 4, 3) - .5) * .05; }; break;
        case 2: e.egg(eye[n], -.07, .72, .22, .04, .045, .03).glow(1.6).egg(eye[n], .09, .74, .22, .04, .045, .03).glow(1.6).egg(0x9dff7a, .3 + .02 * off, .52 + .03 * beat, .3, .1 + .015 * beat, .1 + .015 * beat, .1).glow(1.3); flesh = (x, y, z) -> { double d = join(Art.egg(x, y - .34, z, .3 - .02 * beat, .34 + .02 * beat, .26), Art.egg(x - .02 * off, y - .7 - .02 * beat, z + .02, .2, .2, .22), .2); d = join(d, Art.rod(x, y, z, .16, .56, .1, .3 + .02 * off, .46 + .03 * beat, .28, .07), .1); d = join(d, Art.rod(x, y, z, -.2, .5, .05, -.34, .2, .2, .06), .1); return d + (fbm(x * 8 + 9, y * 8 + z * 6, 4, 3) - .5) * .07; }; break;
        case 3: e.egg(0x05030a, 0, .86, .16, .13, .16, .08).egg(eye[n], -.06, .9, .24, .036, .04, .024).glow(1.8).egg(eye[n], .06, .9, .24, .036, .04, .024).glow(1.8); flesh = (x, y, z) -> { double d = cone(x, y, z, 1.3, .36) + .03 * Math.sin(Math.atan2(z, x) * 7 + y * 3 + t) + .02 * beat * (1 - y); d = join(d, Math.hypot(Math.hypot(x, y - .86) - .2, z - .1) - .06, .1); for (int j = -1; j <= 1; j += 2) d = join(d, Art.rod(x, y, z, j * .2, .6, .1, j * (.44 + .04 * off), .34 + .08 * beat * j, .3, .05), .1); return d * .8 + (fbm(x * 8, y * 8 + z * 5, 4, 3) - .5) * .05; }; break;
        case 4: for (int j = 0; j < 3; j++) e.egg(eye[n], -.12 + j * .12, 1.0 - Math.abs(j - 1) * .04, .34, .04, .04, .05).glow(1.9); for (int j = 0; j < 5; j++) e.rod(0xb060ff, -.26 + j * .13, .4 + (j % 2) * .12, .34, -.2 + j * .1, .62, .34, .02, .012).glow(1.0); flesh = (x, y, z) -> { double bx = Math.abs(x); double d = join(Art.egg(x, y - .66, z, .42, .38, .32), Art.egg(x, y - 1.0, z + .08, .24, .22, .24), .2); d = join(d, Art.rod(bx, y, z, .4, .8, 0, .62, .42 + (x < 0 ? -1 : 1) * .06 * beat, .12, .13), .16); d = join(d, Art.rod(bx, y, z, .62, .42 + (x < 0 ? -1 : 1) * .06 * beat, .12, .58, .06 + (x < 0 ? -1 : 1) * .07 * beat, .22, .12), .1); d = join(d, Art.rod(bx, y, z, .2, .4, 0, .26, .04 + Math.max(0, (x < 0 ? -1 : 1) * off) * .12, .04 + (x < 0 ? -1 : 1) * .08 * beat, .15), .12); double plate = Math.max(Math.abs(Art.egg(x, y - .72, z, .5, .44, .4)) - .03, -(y - .8)); return Math.min(d, plate + (fbm(x * 6, y * 6, 8, 2) - .5) * .16) + (fbm(x * 7 + 3, y * 7 + z * 6, 4, 3) - .5) * .09; }; break;
        default: for (int j = -1; j <= 1; j++) { double h = (j == 0 ? .16 : 0) + .025 * Math.sin(t + j * 2.1); e.egg(0x05030a, j * .4, .66 + h, .2, .05, .085 * (.55 + .45 * Math.max(0, Math.sin(t + j * 2.1))) + .012, .04).egg(eye[n], j * .4 - .05, .8 + h, .17, .022, .022, .02).glow(1.8).egg(eye[n], j * .4 + .05, .8 + h, .17, .022, .022, .02).glow(1.8); } flesh = (x, y, z) -> { double d = 9; for (int j = -1; j <= 1; j++) { double h = (j == 0 ? .16 : 0) + .025 * Math.sin(t + j * 2.1); d = join(d, join(cone(x - j * .4, y, z, 1.0 + h, .26) + .02 * Math.sin(Math.atan2(z, x - j * .4) * 8), Art.egg(x - j * .4, y - .74 - h, z + .02, .14, .18, .15), .1), .05); } return d * .8 + (fbm(x * 9, y * 5 + z * 5, 4, 3) - .5) * .04; };
      }
      final Scene3 f = flesh;
      frame("m_" + ids[n] + "_w" + f0, .46, () -> { march((x, y, z) -> Math.min(f.at(x, y, z) * .8, e.at(x, y, z)), (x, y, z, nx, ny, nz) -> { if (e.at(x, y, z) < f.at(x, y, z) * .8) return e.paint(true).at(x, y, z, nx, ny, nz); double v = grain(x * 4, y * 4, z * 4); double vein = Math.abs(fbm(x * 5 + 7, y * 5 + z * 3, 12, 3) - .5) < .02 ? .5 : 0; return new double[]{.07 + v * .07 + vein * .34, .05 + v * .045 + vein * .12, .12 + v * .1 + vein * .6, vein * .5}; }, FRAME / (double) UNIT * .9, .46, 0, (FOOT - FRAME / 2.0) / UNIT * .9, new double[]{-2, 2.6, 2.4}, .85, .75, false); }); }
    
  }
  /** What tenders raise. */
  static void works() throws Exception {
    Kit q = new Kit(); for (int i = 0; i < 4; i++) { double z = -.52 + i * .34, y = .24 - i * .07; q.at(0, 0, 0, 1); q.box(0x6a5a48, 0, y / 2, z, .78 - Math.abs(i - 1.5) * .06, y / 2 + .03, .13, 0, .02); for (int j = 0; j < 11; j++) q.egg(j % 2 == 0 ? 0x8fae48 : 0xb8b84c, -.68 + j * .136, y + .06, z, .062, .075 + hash(i, j, 4) * .03, .07); } for (int i = 0; i < 3; i++) { double x = -.6 + i * .6; q.rod(WOODC, x, 0, .64, x, .6, .62, .022, .018).egg(0xffd27a, x, .6, .62, .055, .07, .055).glow(1.7); } render("r_terrace", S, S, q, 2.1, .66, 0, .14, true);
    q = new Kit().at(0, 0, 0, 1); for (int i = 0; i < 14; i++) q.egg(0x6c6258 - (i % 3) * 0x0a0a0a, Math.cos(i * .449) * .56, .03, Math.sin(i * .449) * .44, .16, .12, .14); q.egg(0x120e0c, 0, -.02, 0, .46, .06, .36).rod(WOODC, -.46, 0, .1, 0, .92, 0, .036, .03).rod(WOODC, .46, 0, .1, 0, .92, 0, .036, .03).rod(WOODC, 0, 0, -.46, 0, .92, 0, .036, .03).ring(IRON, 0, .86, .05, .1, .024, 1).rod(0x2a2018, 0, .8, .06, 0, .1, .06, .012, .012).cyl(0x7a5a3c, 0, .22, .06, .14, .08, .1).egg(0xffd27a, .36, .34, .16, .05, .06, .05).glow(1.7).box(0x7a5a3c, .56, .1, .42, .14, .08, .1, .4, .02); for (int i = 0; i < 4; i++) q.egg(0x8f7a9c, .52 + (i % 2) * .09, .22, .38 + (i / 2) * .08, .05, .045, .05); render("r_pit", S, S, q, 2.0, .62, 0, .24, true);
    q = new Kit().at(0, 0, 0, 1); q.egg(0x5a4a3a, 0, 0, 0, .46, .5, .44).cyl(0x3a2c22, 0, .44, 0, .13, .09, .07).egg(0xff8a2d, 0, .1, .37, .14, .14, .1).glow(1.4).egg(0xffe0a0, 0, .08, .43, .07, .08, .05).glow(1.8); for (int i = 0; i < 7; i++) q.rod(i % 2 == 0 ? 0x6a4a30 : 0x7a5838, .52, .06 + (i / 3) * .1, .1 + (i % 3) * .11, .86, .06 + (i / 3) * .1, .14 + (i % 3) * .11, .052, .052); for (int i = 0; i < 16; i++) q.egg(0x4a5a30, Math.cos(i * .7) * (.42 - (i % 4) * .085), .1 + (i % 4) * .105, Math.sin(i * .7) * (.39 - (i % 4) * .08), .09, .05, .09); render("r_burner", S, S, q, 2.1, .62, 0, .22, true);
    q = new Kit().at(0, 0, 0, 1); for (int i = 0; i < 12; i++) q.egg(0x6a5a42, Math.cos(i * .524) * .64, .02, Math.sin(i * .524) * .5, .17, .1, .15); q.egg(0x2a2218, 0, -.03, 0, .52, .06, .4); for (int i = 0; i < 3; i++) q.cyl(BONE, -.24 + i * .24, 0, -.08 + (i % 2) * .16, .2 + i * .1, .075, .065).ring(BONE, -.24 + i * .24, .02, -.08 + (i % 2) * .16, .085, .022, 0); q.box(BONE, .1, .05, .26, .24, .05, .06, .3, .02).rod(WOODC, -.66, 0, .36, -.66, .5, .36, .02, .02).rod(WOODC, .66, 0, .36, .66, .5, .36, .02, .02).rod(0x9a8a6a, -.66, .46, .36, .66, .46, .36, .01, .01).egg(0xffd27a, -.66, .54, .36, .05, .06, .05).glow(1.7).egg(0xffd27a, .66, .54, .36, .05, .06, .05).glow(1.7); render("r_dig", S, S, q, 2.1, .62, 0, .12, true);
    q = new Kit().at(0, 0, 0, 1); int[] bloom = {0xd5a3ff, 0x8fd8ff, 0xfff0c0, 0xffa8c8}; for (int i = 0; i < 22; i++) { double an = i * 2.399, d = Math.sqrt((i + .5) / 22) * .78, x = Math.cos(an) * d, z = Math.sin(an) * d * .85, h = .16 + hash(i, 2, 6) * .18; q.rod(0x3c5c3a, x, 0, z, x, h, z, .016, .014).egg(bloom[i % 4], x, h + .03, z, .065, .045, .065).glow(.55).egg(0x47683c, x + .05, h * .4, z, .07, .03, .05); } q.rod(WOODC, 0, 0, -.1, 0, .66, -.1, .022, .02).egg(0xfff0c0, 0, .68, -.1, .06, .07, .06).glow(1.7); render("r_garden", S, S, q, 2.1, .64, 0, .14, true);
    q = new Kit().at(0, 0, .3, 1); for (int i = 0; i < 4; i++) { double cx = i % 2 == 0 ? -1 : 1, cz = i < 2 ? -1 : 1; q.rod(WOODC, cx * .26, 0, cz * .26, cx * .12, .86, cz * .12, .04, .032); } for (int i = 0; i < 2; i++) { double y = .3 + i * .28, w = .21 - i * .05; q.rod(0x6b4a30, -w, y, w, w, y, w, .02, .02).rod(0x6b4a30, -w, y, -w, w, y, -w, .02, .02).rod(0x6b4a30, w, y, -w, w, y, w, .02, .02).rod(0x6b4a30, -w, y, -w, -w, y, w, .02, .02).rod(0x6b4a30, -w, y, w, w * .8, y + .28, w * .8, .014, .014); } q.box(0x5a4030, 0, .88, 0, .2, .025, .2, 0, .01).cyl(DARK, 0, .9, 0, .12, .12, .19); for (int i = 0; i < 6; i++) q.egg(0xff8a3c, Math.cos(i * 1.047) * .1, 1.04, Math.sin(i * 1.047) * .1, .07, .06, .07).glow(1.6); render("r_beacon", S, S, q, 2.0, .5, 0, .56, true); over("r_beacon", 80, 44, 20);
    for (int v = 0; v < 3; v++) { Kit k = new Kit().at(0, 0, 0, 1); for (int i = 0; i < 15; i++) { double an = i * 2.399 + v, d = Math.sqrt((i + .5) / 15) * .82, x = Math.cos(an) * d, z = Math.sin(an) * d * .86, h = .14 + hash(i, v, 5) * .34; k.rod(0xd8f0e4, x, 0, z, x + .02, h, z, .035 + h * .05, .026).egg(0x2aa49a, x + .02, h + .02, z, .09 + h * .22, .05 + h * .12, .09 + h * .22).glow(.55).egg(0xb9fff0, x - .02, h + .07 + h * .07, z + .05, .025, .016, .025).glow(1.2).egg(0xb9fff0, x + .07, h + .06 + h * .05, z + .03, .018, .012, .018).glow(1.2); } render("glowcap" + v, S, S, k, 2.2, .6, 0, .2, true);
      Kit m = new Kit().at(0, 0, 0, 1); for (int i = 0; i < 46; i++) { double an = i * 2.399 + v, d = Math.sqrt((i + .5) / 46) * .86, x = Math.cos(an) * d, z = Math.sin(an) * d * .86, h = .22 + hash(i, v, 5) * .3, lean = (hash(i, v, 6) - .5) * .24; m.rod(i % 3 == 0 ? 0xa59a55 : 0x6f7c3c, x, 0, z, x + lean, h, z + .03, .016, .009); if (i % 4 == 0) m.rod(0x6a4a30, x + lean * .9, h * .9, z + .03, x + lean * 1.1, h + .08, z + .03, .026, .022); } render("reeds" + v, S, S, m, 2.2, .6, 0, .18, true); }
  }
  /** A flame, as it licks. */
  static void fires() throws Exception {
    for (int i = 0; i < 6; i++) { final int f = i; final double t = f * Math.PI / 3; sprite("fire" + f, 48, 72, () -> {
      fill(circle(24, 44, 24), glow(24, 44, 24, a(c(0xff9a30), .55)));
      for (int l = 0; l < 4; l++) { double k = 1 - l * .22, w = 13 * k, h = (46 + 5 * Math.sin(t + l)) * k, sway = 5 * Math.sin(t + l * .8) * (1 - l * .2), tip = 4 * Math.cos(t * 1 + l);
        Path2D p = new Path2D.Double(); p.moveTo(24, 64 - l); p.curveTo(24 - w * 1.5, 62 - l, 24 - w * 1.2, 64 - h * .5, 24 + sway * .5, 64 - h * .62); p.curveTo(24 + sway, 64 - h * .8, 24 + sway - tip, 64 - h * .9, 24 + sway + tip * .6, 64 - h); p.curveTo(24 + w * .9 + sway, 64 - h * .7, 24 + w * 1.6, 62 - l, 24, 64 - l); p.closePath();
        fill(p, down(64 - h, 64, a(new Color[]{c(0xd8401a), c(0xff7a24), c(0xffb83c), c(0xfff0b0)}[l], .62 + l * .1), new Color[]{c(0xff6a1e), c(0xff9a30), c(0xffd668), c(0xfffbe0)}[l])); }
      if (f % 2 == 0) fill(circle(24 + 9 * Math.sin(t * 2), 14 + f, 1.6), c(0xffd27a));
    }); }
  }
  static void over(String id, double x, double y, double size) throws Exception { BufferedImage m = ImageIO.read(new File(out, id + ".png")); sprite(id, m.getWidth(), m.getHeight(), () -> { fill(circle(x, y - size, size * 2.4), glow(x, y - size, size * 2.4, a(c(0xffa53d), .75))); g.drawImage(m, 0, 0, null); }); }
  static void models() throws Exception {
    // Those of the troops of game.json.
    for (String id : new String[]{"foot_clubs", "foot_bows", "foot_guns", "foot_pikes", "foot_none", "heavy_blades", "birds_blades", "boats_bows"})
      company(id.split("_")[0], id.split("_")[1]);
    for (String g0 : new String[]{"torch", "packs", "tools"}) gear(g0);
    horrors(); works(); fires();
  }
  // -------------------------------------------------------------- interface
  static void icon(String id, Draw d) throws Exception { sprite(id, 64, 64, d); }
  static void ui() throws Exception {
    sprite("white", 4, 4, () -> fill(new Rectangle(4, 4), Color.WHITE));
    sprite("soft", 128, 128, () -> fill(circle(64, 64, 64), new RadialGradientPaint(64, 64, 64, new float[]{0, .25f, .55f, 1}, new Color[]{Color.WHITE, a(Color.WHITE, .62), a(Color.WHITE, .2), a(Color.WHITE, 0)})));
    sprite("spark", 32, 32, () -> fill(circle(16, 16, 16), glow(16, 16, 16, Color.WHITE)));
    
    sprite("hexring", S, S, () -> line(hexagon2(80, 80, 49), Color.WHITE, 4));
    sprite("hexfill", S, S, () -> fill(hexagon2(80, 80, 51), Color.WHITE));
    
    sprite("fog", S, S, () -> { for (int y = 0; y < S; y++) for (int x = 0; x < S; x++) { double e = hex(x - 79.5, y - 79.5, 52) + (fbm(x * .05, y * .05, 99, 3) - .5) * .3; double al = Math.max(0, Math.min(1, (1.42 - e) / .42)); img.setRGB(x, y, ((int) (al * 255) << 24) | 0xffffff); } });
    sprite("mist", S, S, () -> { for (int y = 0; y < S; y++) for (int x = 0; x < S; x++) { double d = Math.hypot(x - 79.5, y - 79.5) / 80; double al = Math.max(0, 1 - d) * fbm(x * .04, y * .04, 12, 4); img.setRGB(x, y, ((int) (Math.min(1, al) * 220) << 24) | 0xffffff); } });
    panel("panel", c(0x1c2733), c(0x101821), c(0x7d6a44), true); panel("inset", c(0x0c121a), c(0x121b26), c(0x2f3b48), false);
    panel("button", c(0x35485c), c(0x223040), c(0x6f849a), false); panel("buttonhover", c(0x4a627c), c(0x2f435a), c(0xffc764), false); panel("buttondown", c(0x1c2936), c(0x27374a), c(0xffc764), false);
    panel("buttonoff", c(0x20272f), c(0x1a2027), c(0x3a434d), false); panel("buttonon", c(0x8a6a30), c(0x5a431c), c(0xffd98a), false); panel("tooltip", c(0x131a23), c(0x0b1017), c(0x9a8450), true);
    icon("bread", () -> { solid(oval(32, 36, 22, 14), c(0xd9a05a)); for (int i = 0; i < 3; i++) line(new QuadCurve2D.Double(20 + i * 10, 42, 22 + i * 10, 34, 28 + i * 10, 28), c(0xf6d9a0), 3); });
    icon("craft", () -> { seg(20, 54, 40, 24, c(0x8a5f36), 7); solid(poly(26, 14, 40, 6, 58, 24, 46, 32), c(0xa8b4c2)); });
    
    icon("lore", () -> { solid(poly(8, 18, 30, 24, 30, 54, 8, 48), c(0x4f8ad0)); solid(poly(56, 18, 34, 24, 34, 54, 56, 48), c(0x3f74b4)); for (int i = 0; i < 3; i++) { seg(13, 28 + i * 7, 25, 31 + i * 7, c(0xdcebff), 2); seg(39, 31 + i * 7, 51, 28 + i * 7, c(0xdcebff), 2); } });
    
    icon("people", () -> { solid(circle(32, 20, 10), c(0xe8c49a)); solid(new Arc2D.Double(12, 32, 40, 48, 0, 180, Arc2D.CHORD), c(0x7a93b0)); });
    icon("dread", () -> { solid(poly(32, 6, 54, 24, 48, 56, 16, 56, 10, 24), c(0x5a3f80)); eyes(32, 30, 8, c(0xff8ab8)); fill(oval(32, 46, 6, 7), c(0x120a1c)); });
    
    icon("wall", () -> { solid(poly(10, 54, 10, 16, 18, 16, 18, 24, 26, 24, 26, 16, 38, 16, 38, 24, 46, 24, 46, 16, 54, 16, 54, 54), c(0x9a948a)); for (int i = 0; i < 3; i++) seg(10, 32 + i * 8, 54, 32 + i * 8, c(0x5c574f), 1.6); });
    icon("might", () -> { for (int i = -1; i <= 1; i += 2) { seg(32 - i * 20, 52, 32 + i * 18, 10, c(0xd0d8e4), 5); seg(32 - i * 20 - 4, 42, 32 - i * 8 - 2, 52, c(0xb8903c), 4); } });
    icon("vigor", () -> { Path2D p = new Path2D.Double(); p.moveTo(32, 56); p.curveTo(0, 34, 10, 4, 32, 20); p.curveTo(54, 4, 64, 34, 32, 56); solid(p, c(0xd9483c)); });
    icon("steps", () -> { solid(poly(18, 10, 34, 10, 34, 34, 52, 42, 52, 52, 16, 52), c(0xa8794a)); });
    icon("light", () -> { fill(circle(32, 32, 30), glow(32, 32, 30, a(c(0xffd27a), .8))); for (int i = 0; i < 8; i++) { double an = i * .785; seg(32 + Math.cos(an) * 16, 32 + Math.sin(an) * 16, 32 + Math.cos(an) * 26, 32 + Math.sin(an) * 26, c(0xffc764), 4); } solid(circle(32, 32, 11), c(0xfff0b8)); });
    
    
    
    icon("fallen", () -> { seg(32, 8, 32, 56, c(0x8a7a6a), 6); seg(18, 22, 46, 22, c(0x8a7a6a), 6); solid(circle(32, 14, 9), c(0x6a7484)); });
    icon("nestmark", () -> { gloom(poly(32, 6, 54, 40, 48, 58, 16, 58, 10, 40)); eyes(32, 38, 8, c(0xd8a0ff)); }); icon("warning", () -> { solid(poly(32, 6, 60, 56, 4, 56), c(0xe8843c)); seg(32, 24, 32, 40, c(0x2a1810), 6); fill(circle(32, 49, 3.6), c(0x2a1810)); });
    icon("hour", () -> { solid(poly(14, 8, 50, 8, 34, 32, 50, 56, 14, 56, 30, 32), c(0xd0b88a)); fill(poly(22, 52, 42, 52, 33, 40, 31, 40), c(0xffc764)); }); icon("marvel", () -> { solid(poly(8, 54, 32, 8, 56, 54), c(0xd9b04a)); fill(circle(32, 38, 8), c(0xfff4cc)); line(poly(8, 54, 32, 8, 56, 54), c(0xfff0b8), 1.5); });
    
    icon("conquest", () -> { seg(18, 58, 18, 6, c(0x8a6a48), 5); solid(poly(20, 8, 54, 14, 42, 24, 54, 36, 20, 38), c(0xc83c3c)); }); icon("war", () -> { for (int i = -1; i <= 1; i += 2) seg(32 - i * 20, 52, 32 + i * 18, 10, c(0xe05a4c), 6); }); icon("peace", () -> { line(new QuadCurve2D.Double(10, 54, 30, 40, 54, 10), c(0x8a9a5a), 3); for (int i = 0; i < 5; i++) { double t = .2 + i * .18; fill(oval(10 + 44 * t - 6, 52 - 42 * t - 2, 8, 4), c(0x9fd07a)); fill(oval(10 + 44 * t + 7, 54 - 42 * t + 3, 8, 4), c(0x7ab05a)); } });
    
    icon("sun", () -> { fill(circle(32, 32, 32), glow(32, 32, 32, a(c(0xffd27a), .9))); for (int i = 0; i < 12; i++) { double an = i * .5236; fill(poly(32 + Math.cos(an - .16) * 16, 32 + Math.sin(an - .16) * 16, 32 + Math.cos(an) * 30, 32 + Math.sin(an) * 30, 32 + Math.cos(an + .16) * 16, 32 + Math.sin(an + .16) * 16), c(0xffb43c)); } solid(circle(32, 32, 15), c(0xffe08a)); });
    icon("gear", () -> { for (int i = 0; i < 8; i++) { double an = i * .785; seg(32, 32, 32 + Math.cos(an) * 24, 32 + Math.sin(an) * 24, c(0x9aa4b0), 10); } solid(circle(32, 32, 17), c(0xa8b4c0)); fill(circle(32, 32, 7), c(0x1a222c)); }); 
    icon("council", () -> { for (int i = 0; i < 4; i++) solid(circle(14 + i * 12, 24 + (i % 3 == 0 ? 8 : 0), 8), new Color[]{c(0xffb347), c(0x9fb4c9), c(0xc98be0), c(0x7fd0a0)}[i]); solid(poly(4, 44, 60, 44, 52, 58, 12, 58), c(0x8a6a48)); }); icon("flagicon", () -> { seg(16, 58, 16, 6, c(0x8a7a5a), 4); solid(poly(18, 8, 54, 14, 18, 34), c(0xffc764)); });
    icon("trade", () -> { solid(circle(24, 36, 16), c(0xe0b040)); solid(circle(42, 28, 14), c(0xf0cc6a)); }); 
    
    
    icon("undo", () -> { line(new Arc2D.Double(12, 14, 40, 40, 250, 250, Arc2D.OPEN), c(0xf0e4c8), 7); fill(poly(8, 10, 30, 14, 12, 32), c(0xf0e4c8)); });
    icon("banner", () -> fill(poly(8, 4, 56, 4, 56, 46, 32, 62, 8, 46), Color.WHITE)); icon("disc", () -> fill(circle(32, 32, 30), Color.WHITE)); icon("ring", () -> line(circle(32, 32, 27), Color.WHITE, 5)); icon("arrow", () -> fill(poly(10, 24, 34, 24, 34, 10, 58, 32, 34, 54, 34, 40, 10, 40), Color.WHITE)); icon("target", () -> { line(circle(32, 32, 22), Color.WHITE, 4); for (int i = 0; i < 4; i++) { double an = i * 1.5708; seg(32 + Math.cos(an) * 14, 32 + Math.sin(an) * 14, 32 + Math.cos(an) * 30, 32 + Math.sin(an) * 30, Color.WHITE, 4); } });
    icon("skip", () -> { for (int i = 0; i < 2; i++) fill(poly(10 + i * 22, 12, 32 + i * 22, 32, 10 + i * 22, 52), c(0xf0e4c8)); }); icon("sleep", () -> { for (int i = 0; i < 3; i++) { double x = 12 + i * 13, y = 46 - i * 13, s = 10 + i * 2; seg(x, y - s, x + s, y - s, c(0x9fc0f0), 3); seg(x + s, y - s, x, y, c(0x9fc0f0), 3); seg(x, y, x + s, y, c(0x9fc0f0), 3); } });
    icon("holdicon", () -> { solid(poly(32, 4, 56, 14, 52, 42, 32, 60, 12, 42, 8, 14), c(0x5f7f9f)); fill(poly(32, 10, 32, 54, 16, 40, 13, 17), a(Color.WHITE, .25)); }); icon("roam", () -> { line(circle(32, 32, 24), c(0xd0b88a), 4); fill(poly(32, 10, 38, 32, 32, 54, 26, 32), c(0xe8e0d0)); fill(poly(32, 10, 38, 32, 26, 32), c(0xd9483c)); }); icon("foundicon", () -> { house(32, 56, 34, c(0x8a4638)); flame(32, 24, 10); }); icon("raiseicon", () -> { seg(14, 54, 40, 22, c(0x8a5f36), 6); line(new Arc2D.Double(20, 6, 34, 28, 20, 150, Arc2D.OPEN), c(0xa8b4c2), 7); }); icon("disband", () -> { seg(14, 14, 50, 50, c(0xd9584c), 7); seg(50, 14, 14, 50, c(0xd9584c), 7); });
    // Emblems of the nations, one shape each, on their own color.
    for (int i = 0; i < 8; i++) { final int n = i; sprite("e_" + n, 96, 96, () -> { Color w = Color.WHITE; switch (n) { case 0: flame2(48, 78, 34); break; case 1: for (int j = 0; j < 3; j++) line(new CubicCurve2D.Double(12, 34 + j * 18, 32, 14 + j * 18, 62, 54 + j * 18, 84, 30 + j * 18), w, 8); break; case 2: fill(poly(8, 80, 34, 24, 46, 48, 60, 14, 88, 80), w); break; case 3: fill(oval(28, 38, 22, 18), w); fill(oval(68, 38, 22, 18), w); fill(oval(34, 64, 14, 14), w); fill(oval(62, 64, 14, 14), w); fill(rr(44, 22, 8, 56, 4), w); break; case 4: seg(34, 84, 48, 18, w, 7); seg(62, 84, 48, 18, w, 7); fill(circle(48, 16, 10), w); break; case 5: fill(poly(48, 8, 78, 40, 48, 88, 18, 40), w); seg(18, 40, 78, 40, c(0x444444), 3); break; case 6: for (int j = -1; j <= 1; j += 2) seg(48 - j * 32, 80, 48 + j * 30, 16, w, 9); fill(circle(48, 48, 14), w); break; default: fill(poly(10, 74, 14, 26, 32, 50, 48, 16, 64, 50, 82, 26, 86, 74), w); } }); }
    sprite("titleart", 1280, 720, () -> title());
  }
  static Point2D corner(double x, double y, double s, int i) { double an = -Math.PI / 6 + i * Math.PI / 3; return new Point2D.Double(x + Math.cos(an) * s, y + Math.sin(an) * s); }
  static Shape hexagon2(double x, double y, double s) { return hexagon(x, y, s); }
  static void panel(String id, Color top, Color bottom, Color edge, boolean rich) throws Exception { sprite("p_" + id, 48, 48, () -> {
    fill(rr(1, 1, 46, 46, 6), down(0, 48, top, bottom)); for (int i = 0; i < 160; i++) fill(circle(2 + r.nextDouble() * 44, 2 + r.nextDouble() * 44, .6), a(i % 2 == 0 ? Color.WHITE : Color.BLACK, .035));
    line(rr(1.5, 1.5, 45, 45, 6), dark(edge, .55), 3); line(rr(2, 2, 44, 44, 5.4), edge, 1.4); if (rich) { line(rr(5, 5, 38, 38, 3.4), a(edge, .4), 1); for (int i = 0; i < 4; i++) { double x = i % 2 == 0 ? 6 : 42, y = i < 2 ? 6 : 42; fill(poly(x, y - 4, x + 4, y, x, y + 4, x - 4, y), edge); } } }); }
  static void flame2(double x, double y, double s) { Path2D p = new Path2D.Double(); p.moveTo(x, y - s * 1.9); p.curveTo(x + s * .4, y - s, x + s, y - s * .6, x + s * .6, y); p.quadTo(x, y + s * .2, x - s * .6, y); p.curveTo(x - s, y - s * .6, x - s * .1, y - s * .9, x, y - s * 1.9); fill(p, Color.WHITE); }
  static void title() {
    int W = 1280, H = 720; fill(new Rectangle(W, H), down(0, H, c(0x05070e), c(0x1a1a2e)));
    for (int i = 0; i < 260; i++) { double b = r.nextDouble(); fill(circle(r.nextDouble() * W, r.nextDouble() * 330, .4 + b), a(c(0xbfd0ff), b * .5)); }
    // Where the sun was.
    fill(circle(900, 250, 360), glow(900, 250, 360, a(c(0x8a4a3a), .34))); line(circle(900, 250, 92), a(c(0xffb46b), .35), 3); fill(circle(900, 250, 90), c(0x05060c));
    for (int k = 0; k < 5; k++) { Path2D p = new Path2D.Double(); p.moveTo(0, H); for (int x = 0; x <= W; x += 4) p.lineTo(x, 300 + k * 72 - (fbm(x * (.004 + k * .0007), k * 9, 40 + k, 5) - .4) * (230 - k * 26)); p.lineTo(W, H); p.closePath(); fill(p, down(260 + k * 70, 480 + k * 90, mix(c(0x2a2c48), c(0x0b0d16), k / 4.0), mix(c(0x1a1c30), c(0x05060a), k / 4.0)));
      if (k >= 1) for (int i = 0; i < 5 + k * 5; i++) { double x = r.nextDouble() * W, y = 300 + k * 72 - (fbm(x * (.004 + k * .0007), k * 9, 40 + k, 5) - .4) * (230 - k * 26) + 12 + r.nextDouble() * 40, s = 1 + k * .55; fill(circle(x, y, s * 10), glow(x, y, s * 10, a(c(0xffa53d), .4))); fill(circle(x, y, s * .8), c(0xffe6a8)); }
      fill(new Rectangle(W, H), a(c(0x3a3f66), .025)); }
    // A keeper, with a lamp.
    double x = 330, y = 690; fill(circle(x + 62, y - 190, 330), glow(x + 62, y - 190, 330, a(c(0xffa53d), .62)));
    Path2D p = new Path2D.Double(); p.moveTo(0, H); p.curveTo(140, 640, 260, 650, 330, 676); p.curveTo(440, 664, 560, 690, 660, H); p.closePath(); fill(p, down(630, H, c(0x2a2018), c(0x060508)));
    Path2D m = new Path2D.Double(); m.moveTo(x - 62, y); m.curveTo(x - 50, y - 120, x - 46, y - 190, x - 18, y - 222); m.curveTo(x - 22, y - 270, x + 26, y - 272, x + 24, y - 224); m.curveTo(x + 44, y - 190, x + 46, y - 90, x + 52, y); m.closePath(); fill(m, new GradientPaint((float) x + 50, 0, c(0x7a4a2a), (float) x - 50, 0, c(0x0a0a12)));
    seg(x + 22, y - 178, x + 62, y - 208, c(0x6a4026), 13); seg(x + 62, y - 208, x + 62, y - 192, c(0x2a2018), 3); solid(rr(x + 50, y - 194, 24, 34, 5), c(0x5a4428)); fill(rr(x + 54, y - 190, 16, 26, 4), c(0xffe6a0)); fill(circle(x + 62, y - 178, 60), glow(x + 62, y - 178, 60, a(c(0xffe6a0), .9)));
    for (int i = 0; i < 70; i++) { double an = r.nextDouble() * 6.28, q = 20 + r.nextDouble() * 230; fill(circle(x + 62 + Math.cos(an) * q, y - 190 + Math.sin(an) * q * .8, .7 + r.nextDouble() * 1.3), a(c(0xffd98a), .7)); }
    fill(new Rectangle(W, H), new RadialGradientPaint(W / 2f, H / 2f, 820, new float[]{.5f, 1}, new Color[]{a(Color.BLACK, 0), a(Color.BLACK, .7)}));
  }

  static String camel(String n) { StringBuilder b = new StringBuilder(); boolean up = false; for (char ch : n.toCharArray()) { if (ch == '_') up = true; else { b.append(up ? Character.toUpperCase(ch) : ch); up = false; } } return b.toString(); }
  public static void main(String[] args) throws Exception {
    out = new File(args[0]); out.mkdirs(); for (File f : out.listFiles()) f.delete();
    land(); things(); ui(); shapes(); models(); Portraits.draw(out, names);
    StringBuilder b = new StringBuilder("package kindlemark.core\n\nimport sgl.assets.DrawableAsset\n\n/** Every picture by its name. Written by tools/Art.java. */\ntrait Sheet {\n  this: AssetsProvider =>\n\n  def sheet: Vector[(String, DrawableAsset)] = Vector(\n");
    int i = 0; for (String n : names) b.append("    \"" + n + "\" -> Assets.drawable." + camel(n) + (++i < names.size() ? "," : "") + "\n");
    java.nio.file.Files.writeString(new File(args[1]).toPath(), b + "  )\n}\n"); java.nio.file.Files.writeString(new File(args[2]).toPath(), frames.toString()); System.out.println(names.size() + " pictures");
  }
}
