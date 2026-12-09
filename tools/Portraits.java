import java.awt.*;
import java.awt.geom.*;
import java.awt.image.BufferedImage;
import java.io.File;
import java.util.Random;
import java.util.stream.IntStream;
import javax.imageio.ImageIO;

/** Paints the leaders: each in layers, so that they can breathe, blink, look away, speak and take things ill. */
public class Portraits {
  static final int W = 320, H = 400, SS = 2;
  /** What is cut out of other faces, to be laid over the first: left, top, width and height. */
  static final int[] EYES = {84, 118, 152, 74}, MOUTH = {104, 206, 112, 56};

  // ------------------------------------------------------------ colors
  static Color c(int rgb) { return new Color(rgb); }
  static Color a(Color k, double alpha) { return new Color(k.getRed(), k.getGreen(), k.getBlue(), (int) Math.max(0, Math.min(255, alpha * 255))); }
  static Color mix(Color x, Color y, double t) {
    t = Math.max(0, Math.min(1, t));
    return new Color((int) (x.getRed() + (y.getRed() - x.getRed()) * t), (int) (x.getGreen() + (y.getGreen() - x.getGreen()) * t), (int) (x.getBlue() + (y.getBlue() - x.getBlue()) * t));
  }
  static final Color NIGHT = c(0x140c1e), LAMP = c(0xffc878);

  // ------------------------------------------------------------ brushes
  BufferedImage img; Graphics2D g; Random r = new Random(1);
  void start() {
    img = new BufferedImage(W * SS, H * SS, BufferedImage.TYPE_INT_ARGB_PRE);
    g = brush(img);
  }
  static Graphics2D brush(BufferedImage m) {
    Graphics2D q = m.createGraphics();
    q.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
    q.setRenderingHint(RenderingHints.KEY_STROKE_CONTROL, RenderingHints.VALUE_STROKE_PURE);
    q.setRenderingHint(RenderingHints.KEY_ALPHA_INTERPOLATION, RenderingHints.VALUE_ALPHA_INTERPOLATION_QUALITY);
    q.scale(SS, SS);
    return q;
  }
  void fill(Shape s, Paint p) { g.setPaint(p); g.fill(s); }
  static Paint glow(double x, double y, double s, Color k) { return new RadialGradientPaint(new Point2D.Double(x, y), (float) s, new float[]{0, .4f, 1}, new Color[]{k, a(k, k.getAlpha() / 255.0 * .45), a(k, 0)}); }
  static Paint across(double x0, double y0, Color k0, double x1, double y1, Color k1) { return new GradientPaint((float) x0, (float) y0, k0, (float) x1, (float) y1, k1); }
  /** A shape with soft edges, only where it lies on another. */
  void soft(Shape on, Shape s, Color k, double alpha, double blur) {
    int pad = (int) (blur * 3 + 3);
    Rectangle b = s.getBounds(); b.grow(pad, pad); b = b.intersection(new Rectangle(W, H));
    if (on != null) b = b.intersection(on.getBounds());
    if (b.isEmpty()) return;
    BufferedImage m = new BufferedImage(b.width * SS + pad * 2 * SS, b.height * SS + pad * 2 * SS, BufferedImage.TYPE_INT_ARGB_PRE);
    Graphics2D q = brush(m); q.translate(pad - b.x, pad - b.y); q.setPaint(a(k, alpha)); q.fill(s);
    if (blur > 0) blur(m, (int) Math.round(blur * SS * .6));
    if (on != null) { q.setComposite(AlphaComposite.DstIn); BufferedImage mask = new BufferedImage(m.getWidth(), m.getHeight(), BufferedImage.TYPE_INT_ARGB_PRE); Graphics2D z = brush(mask); z.translate(pad - b.x, pad - b.y); z.setPaint(Color.BLACK); z.fill(on); z.dispose(); q.setTransform(new AffineTransform()); q.drawImage(mask, 0, 0, null); }
    q.dispose();
    AffineTransform t = g.getTransform(); g.setTransform(new AffineTransform()); g.drawImage(m, (b.x - pad) * SS, (b.y - pad) * SS, null); g.setTransform(t);
  }
  static void blur(BufferedImage m, int rad) {
    if (rad < 1) return;
    int w = m.getWidth(), h = m.getHeight(); int[] p = ((java.awt.image.DataBufferInt) m.getRaster().getDataBuffer()).getData(), q = new int[p.length];
    for (int pass = 0; pass < 3; pass++) { run(p, q, w, h, rad); run(q, p, h, w, rad); }
  }
  /** Rows of one become columns of the other. */
  static void run(int[] p, int[] q, int w, int h, int rad) {
    int n = rad * 2 + 1;
    for (int y = 0; y < h; y++) {
      int A = 0, R = 0, G = 0, B = 0;
      for (int x = -rad; x < w; x++) {
        if (x + rad < w) { int v = p[y * w + x + rad]; A += v >>> 24; R += (v >> 16) & 255; G += (v >> 8) & 255; B += v & 255; }
        if (x - rad - 1 >= 0) { int v = p[y * w + x - rad - 1]; A -= v >>> 24; R -= (v >> 16) & 255; G -= (v >> 8) & 255; B -= v & 255; }
        if (x >= 0) q[x * h + y] = (A / n << 24) | (R / n << 16) | (G / n << 8) | B / n;
      }
    }
  }
  static Shape oval(double x, double y, double rx, double ry) { return new Ellipse2D.Double(x - rx, y - ry, rx * 2, ry * 2); }
  static Shape meet(Shape x, Shape y) { Area q = new Area(x); q.intersect(new Area(y)); return q; }
  static Shape less(Shape x, Shape y) { Area q = new Area(x); q.subtract(new Area(y)); return q; }
  /** A smooth curve through points. */
  static Path2D through(boolean closed, double[][] p) {
    Path2D s = new Path2D.Double(); int n = p.length; s.moveTo(p[0][0], p[0][1]);
    for (int i = 0; i < (closed ? n : n - 1); i++) {
      double[] p0 = p[closed ? (i + n - 1) % n : Math.max(0, i - 1)], p1 = p[i], p2 = p[(i + 1) % n], p3 = p[closed ? (i + 2) % n : Math.min(n - 1, i + 2)];
      s.curveTo(p1[0] + (p2[0] - p0[0]) / 6, p1[1] + (p2[1] - p0[1]) / 6, p2[0] - (p3[0] - p1[0]) / 6, p2[1] - (p3[1] - p1[1]) / 6, p2[0], p2[1]);
    }
    if (closed) s.closePath(); return s;
  }
  static double[][] pairs(double... v) { double[][] p = new double[v.length / 2][]; for (int i = 0; i < p.length; i++) p[i] = new double[]{v[i * 2], v[i * 2 + 1]}; return p; }
  static Path2D shape(double... v) { return through(true, pairs(v)); }
  /** A point along a smooth curve. */
  static double[] on(double[][] p, double t) {
    double u = Math.max(0, Math.min(.9999, t)) * (p.length - 1); int i = (int) u; u -= i;
    double[] p0 = p[Math.max(0, i - 1)], p1 = p[i], p2 = p[i + 1], p3 = p[Math.min(p.length - 1, i + 2)]; double[] o = new double[2];
    for (int k = 0; k < 2; k++) o[k] = .5 * (2 * p1[k] + (p2[k] - p0[k]) * u + (2 * p0[k] - 5 * p1[k] + 4 * p2[k] - p3[k]) * u * u + (3 * p1[k] - p0[k] - 3 * p2[k] + p3[k]) * u * u * u);
    return o;
  }
  /** A stroke of a brush: thin where it begins and ends. */
  void stroke(double[][] p, double w0, double peak, Paint k) {
    int n = 14; Path2D s = new Path2D.Double(); double[][] left = new double[n + 1][], right = new double[n + 1][];
    for (int i = 0; i <= n; i++) {
      double t = i / (double) n; double[] o = on(p, t), b = on(p, Math.min(1, t + .02)), z = on(p, Math.max(0, t - .02)); double dx = b[0] - z[0], dy = b[1] - z[1], l = Math.hypot(dx, dy) + 1e-9;
      double w = w0 * .5 * Math.pow(Math.sin(Math.PI * (t < peak ? t / peak * .5 : .5 + (t - peak) / (1 - peak) * .5)), .7) + .12;
      left[i] = new double[]{o[0] - dy / l * w, o[1] + dx / l * w}; right[i] = new double[]{o[0] + dy / l * w, o[1] - dx / l * w};
    }
    s.moveTo(left[0][0], left[0][1]); for (int i = 1; i <= n; i++) s.lineTo(left[i][0], left[i][1]); for (int i = n; i >= 0; i--) s.lineTo(right[i][0], right[i][1]); s.closePath();
    fill(s, k);
  }
  /** Strands of hair between two curves, lit in a band along them. */
  void hair(double[][] one, double[][] two, int n, double width, double wild, Color base, double lit0, double lit1) {
    for (int i = 0; i < n; i++) {
      double u = (i + r.nextDouble()) / n, pick = r.nextGaussian();
      double[][] p = new double[one.length][];
      for (int j = 0; j < p.length; j++) { double k = wild * (.35 + j / (double) p.length); p[j] = new double[]{one[j][0] + (two[j][0] - one[j][0]) * u + pick * k * .6 + r.nextGaussian() * k * .5, one[j][1] + (two[j][1] - one[j][1]) * u + r.nextGaussian() * k * .4}; }
      double light = lit0 + (lit1 - lit0) * u; light *= .55 + r.nextDouble() * .7;
      Color dark = mix(base, NIGHT, .6 - .25 * light), mid = mix(base, NIGHT, Math.max(0, .34 - .4 * light)), hi = mix(base, LAMP, Math.max(0, light * .62 - .04));
      double t0 = r.nextDouble() * .12; double[] s = on(p, 0), e = on(p, 1);
      Paint k = new LinearGradientPaint((float) s[0], (float) s[1], (float) e[0] + .01f, (float) e[1] + .01f, new float[]{0, (float) (.2 + t0), (float) (.42 + t0), (float) (.68 + t0), 1}, new Color[]{dark, mid, hi, mid, dark});
      stroke(p, width * (.5 + r.nextDouble()), .35, k);
    }
  }

  // ------------------------------------------------------------ who they are
  static class Who {
    double yaw = .3, tilt = 0, cx = 158, cy = 172, size = 1;
    Color skin, hair, iris, cloth, trim, back;
    double jaw = 1, chin = 1, wide = 1, long_ = 1, nose = 1, noseLong = 1, lips = 1, brow = 1, browTilt = 0, age = 0, eye = 1, lash = .4, cheek = .5, neck = 1, rouge = .4;
    int hairStyle, beard, garb;
  }
  Who w; double openL, openR, gaze, glad, speak;
  /** Where a point of a face lies, the head being turned. */
  double[] P(double x, double y, double out) {
    x *= w.wide; y *= w.long_;
    double z = 46 * Math.sqrt(Math.max(0, 1 - x * x / 4700 - y * y / 18000)) + out, s = Math.sin(w.yaw) * .8, X = x * Math.cos(w.yaw) + z * s - 24 * s, ct = Math.cos(w.tilt), st = Math.sin(w.tilt);
    X *= w.size; y *= w.size;
    return new double[]{w.cx + X * ct - y * st, w.cy + X * st + y * ct};
  }
  double[][] face(double out, double... v) { double[][] p = new double[v.length / 2][]; for (int i = 0; i < p.length; i++) p[i] = P(v[i * 2], v[i * 2 + 1], out); return p; }
  /** The same, with how far out for each. */
  double[][] face3(double... v) { double[][] p = new double[v.length / 3][]; for (int i = 0; i < p.length; i++) p[i] = P(v[i * 3], v[i * 3 + 1], v[i * 3 + 2]); return p; }
  Color lit(double t) { return mix(w.skin, c(0xffe6b8), t); }
  Color shade(double t) { return mix(mix(w.skin, c(0x8a2e2a), Math.min(.5, t * .7)), NIGHT, t * .72); }

  Path2D skull; Shape faceShape;
  void outline() {
    double j = w.jaw, k = w.chin;
    double[][] o = face3(
        0, -97, -60, 34, -90, -58, 57, -66, -60, 63.5, -30, -58, 62, -4, -54, 60, 18, -48, 54 * (.5 + .5 * j), 44, -40, 44 * j, 64, -30, 26 * j, 84 + 4 * (k - 1), -12, 10 * k, 92 + 6 * (k - 1), -2,
        -10 * k, 92 + 6 * (k - 1), -2, -28 * j, 83 + 4 * (k - 1), -14, -47 * j, 61, -34, -57 * (.5 + .5 * j), 38, -52, -62, 12, -60, -63.5, -30, -60, -57, -66, -60, -34, -90, -58);
    for (int i = 1; i < 9; i++) o[i][0] += 24 * Math.sin(w.yaw) * (i < 5 ? .7 : .45);
    skull = through(true, o);
    faceShape = skull;
  }

  // ------------------------------------------------------------ heads
  void neck() {
    double n = 33 * w.neck; double[] j = P(0, 70, -40);
    Path2D s = shape(j[0] - n, j[1] - 40, j[0] + n * .86, j[1] - 40, j[0] + n * .86, j[1] + 30, j[0] + n * 1.2, j[1] + 62, j[0] + n * 2.6, j[1] + 96, j[0] - n * 2.7, j[1] + 96, j[0] - n * 1.3, j[1] + 58, j[0] - n, j[1] + 26);
    fill(s, across(j[0] - n, 0, shade(.8), j[0] + n, 0, shade(.28)));
    // What the jaw keeps the lamp from.
    soft(s, shape(j[0] - 70, j[1] - 60, j[0] + 70, j[1] - 60, j[0] + 42, j[1] + 18, j[0] + 6, j[1] + 36, j[0] - 40, j[1] + 26), shade(1), .78, 7);
    for (int i = 0; i < 2; i++) soft(s, stripe(new double[][]{{j[0] - 24 + i * 36, j[1] + 6}, {j[0] - 12 + i * 20, j[1] + 40}, {j[0] - 5 + i * 8, j[1] + 72}}, 7), shade(.95), .45, 4);
    soft(s, oval(j[0] + 6, j[1] + 74, 10, 7), shade(1), .5, 5);
    soft(s, oval(j[0] + n * .7, j[1] + 36, 8, 30), lit(.2), .5, 7);
  }
  static Shape stripe(double[][] p, double w) { return new BasicStroke((float) w, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND).createStrokedShape(through(false, p)); }
  void ear(int side) {
    double x = 61 * side; Path2D e = through(true, face3(x, -10, -62, x + 9 * side, -20, -66, x + 15 * side, -10, -68, x + 13 * side, 10, -66, x + 6 * side, 28, -62, x, 26, -58));
    fill(e, side < 0 ? shade(.62) : shade(.2));
    soft(e, through(true, face3(x + 3 * side, -8, -62, x + 9 * side, -12, -64, x + 9 * side, 4, -64, x + 4 * side, 16, -60)), shade(1), .6, 2);
    stroke(face3(x + 2 * side, -12, -62, x + 10 * side, -18, -66, x + 14 * side, -6, -68, x + 10 * side, 14, -64), 2, .5, a(lit(.1), side < 0 ? .25 : .7));
  }
  void skin() {
    Shape f = faceShape;
    fill(f, w.skin);
    Rectangle2D b = f.getBounds2D(); double l = b.getX(), t = b.getY(), x2 = b.getMaxX(), y2 = b.getMaxY();
    // Warm light from the right, and what turns away from it.
    soft(f, oval(x2 - 26, t + 92, 46, 92), lit(.42), .55, 26);
    soft(f, through(true, face(0, -80, -110, -30, -100, -40, -60, -36, -28, -33, 0, -40, 24, -30, 50, -20, 80, -8, 110, -90, 110)), shade(.5), .62, 15);
    soft(f, through(true, face(0, -90, -100, -50, -90, -56, -40, -50, 0, -56, 30, -46, 60, -36, 100, -100, 100)), shade(.95), .72, 12);
    // Brow, sockets, and under the cheekbones.
    for (int s = -1; s <= 1; s += 2) {
      soft(f, through(true, face(0, s * 10, -14, s * 26, -17, s * 46, -10, s * 45, 8, s * 28, 13, s * 13, 8)), shade(.72), s < 0 ? .5 : .42, 6);
      soft(f, through(true, face(0, s * 59, 14, s * 46, 24, s * 33, 44, s * 34, 66, s * 52, 52)), shade(.66), .28 + .3 * w.age + .12 * w.cheek, 10);
      soft(f, oval(P(s * 36, 24, 0)[0], P(s * 36, 24, 0)[1], 15, 10), mix(w.skin, c(0xd04a3a), .6), .2 * w.rouge + .06, 9);
      soft(f, oval(P(s * 39, 14, 0)[0], P(s * 39, 14, 0)[1], 14, 6), lit(.55), s > 0 ? .55 : .12, 6);
    }
    // Forehead and temples.
    soft(f, oval(P(16, -50, 0)[0], P(16, -50, 0)[1], 30, 17), lit(.5), .42, 14);
    soft(f, through(true, face(0, -70, -100, 70, -100, 62, -72, 30, -66, 0, -68, -30, -64, -60, -60)), shade(.6), .5, 8);
    // The chin, and the hollow over it.
    soft(f, oval(P(0, 67, 0)[0], P(0, 67, 0)[1], 14, 5), shade(.75), .42, 5);
    soft(f, oval(P(4, 78, 4)[0], P(4, 78, 4)[1], 13 * w.chin, 8), lit(.4), .4, 6);
    soft(f, through(true, face(0, -50, 78, -20, 86, 0, 92, 24, 86, 44, 68, 50, 110, -60, 110)), shade(.8), .45, 7);
    // Light that comes back from the shoulders.
    soft(f, through(true, face(-20, -60, 0, -50, 40, -40, 66, -24, 86, -34, 86, -56, 60, -68, 20)), mix(w.cloth, c(0x8090c0), .5), .3, 4);
    nose();
    if (w.age > 0) wrinkles();
  }
  void nose() {
    Shape f = faceShape; double n = w.nose, e = 36 + 4 * (w.noseLong - 1) * 10; 
    // The side of it that is away from the lamp.
    soft(f, through(true, face3(-7, -14, 0, -3, -8, 4, -3 * n, 10, 12, -4 * n, e - 9, 22, -11 * n, e - 2, 10, -17 * n, e - 4, 2, -15 * n, e - 14, 2, -11, 8, 0, -12, -6, 0)), shade(.75), .6, 3.4);
    // Along the top, and the tip.
    soft(f, stripe(face3(3, -18, 3, 3, 0, 9, 3, e - 14, 18), 5.4 * n), lit(.6), .55, 3.2);
    soft(f, oval(P(4, e - 6, 24)[0], P(4, e - 6, 24)[1], 6 * n, 5), lit(.7), .7, 3);
    soft(f, oval(P(-1, e - 6, 20)[0], P(-1, e - 6, 20)[1], 12 * n, 9), mix(w.skin, c(0xc8403a), .6), .2 * w.rouge + .08, 5);
    stroke(face3(-9, -16, 0, -5, -6, 6, -4 * n, 6, 12, -5 * n, e - 14, 18), 2.6, .3, a(shade(.9), .5)); soft(f, stripe(face3(8, -12, 2, 6, 2, 8, 6.5 * n, e - 16, 14), 3), shade(.4), .32, 2.4);
    // Under it.
    soft(f, through(true, face3(-17 * n, e - 1, 2, -6, e + 1, 16, 4, e + 4, 20, 16 * n, e - 1, 6, 22 * n, e + 8, -4, 3, e + 12, 0, -20 * n, e + 9, -4)), shade(.9), .5, 3.6);
    for (int s = -1; s <= 1; s += 2) {
      stroke(face3(s * 5 * n, e + 1, 13, s * 8 * n, e - 1.6, 11, s * 12 * n, e + .5, 6), 4, .5, a(shade(1.25), .9));
      stroke(face3(s * 14 * n, e - 12, 5, s * 18.5 * n, e - 6, 2, s * 16 * n, e + 2, 3), 2.2, .5, a(shade(.95), s < 0 ? .55 : .6));
      soft(f, oval(P(s * 12.5 * n, e - 6, 9)[0], P(s * 12.5 * n, e - 6, 9)[1], 4, 4), lit(.4), s > 0 ? .5 : .12, 2.4);
    }
  }
  void wrinkles() {
    double q = w.age;
    for (int s = -1; s <= 1; s += 2) {
      stroke(face(0, s * 19, 34, s * 26, 46, s * 27, 60), 2.4, .4, a(shade(.95), .75 * q)); soft(faceShape, stripe(face(0, s * 24, 34, s * 31, 46, s * 32, 58), 5), lit(.4), .25 * q, 2.5);
      for (int i = 0; i < 3; i++) stroke(face(0, s * 45, 4 + i * 2, s * 51, 3 + i * 5, s * 55, 4 + i * 8), 1.1, .4, a(shade(.95), .6 * q));
      stroke(face(0, s * 15, 12, s * 25, 17, s * 37, 13), 1.6, .5, a(shade(.9), .6 * q)); soft(faceShape, stripe(face(0, s * 16, 16, s * 26, 20, s * 36, 17), 3), lit(.3), .25 * q, 2);
    }
    for (int i = 0; i < 3; i++) stroke(face(0, -32 + i * 5, -44 - i * 9, -8, -47 - i * 9, 12, -46 - i * 9, 34 - i * 5, -42 - i * 9), 1.5, .5, a(shade(.85), .5 * q));
    for (int s = -1; s <= 1; s += 2) stroke(face(0, s * 5, -26, s * 4, -18, s * 6, -10), 1.6, .5, a(shade(.9), .55 * q));
  }
  void eye(int s) {
    double o = s < 0 ? openL : openR, x = 27 * s, k = w.eye, ex = 16.5 * k, up = 9.6 * k * o + 1.5, low = 5.2 * k * (.45 + .55 * o), sink = (1 - o) * 4.6, droop = w.age * 1.4;
    double in = x - s * ex, out = x + s * ex;
    if (glad > 0) { low -= 2.2 * glad; up -= 1 * glad; }
    double cut = glad < 0 ? -glad * 2.8 : 0;
    double[][] top = face(2, in, 3.4, x - s * 7, -up + 3.2 + sink + cut, x + s * 2, -up + .6 + sink + cut * .6, x + s * 10, -up + 3.4 + sink + droop, out, -1.6 + droop + sink * .4);
    double[][] bottom = face(2, out, -1.6 + droop + sink * .4, x + s * 8, low - .6 + sink * .35, x - s * 2, low + .4 + sink * .2, in + s * 4, 4.4, in, 3.4);
    // The lid over it.
    Path2D lid = through(true, face(1, in - s, 1, x - s * 8, -12.5 * k, x + s * 4, -14.5 * k, x + s * 14, -9.5 * k + droop, out + s * 2, -2 + droop, x + s * 9, 5, x - s * 4, 6, in, 4));
    soft(faceShape, lid, mix(w.skin, shade(.4), s < 0 ? .75 : .35), .75, 2);
    soft(faceShape, oval(P(x + s * 2, -up * .5 - 5 + sink, 2)[0], P(x + s * 2, -up * .5 - 5 + sink, 2)[1], 8, 2.4), lit(.45), s > 0 ? .5 : .16, 2.2);
    if (o > .12) {
      Path2D white = new Path2D.Double(through(false, top)); white.append(through(false, bottom), true); white.closePath();
      fill(white, mix(c(0xf0e6da), NIGHT, s < 0 ? .38 : .12));
      Shape clip = g.getClip(); g.clip(white);
      double[] m = P(x + gaze * 6 + 1.2, -1.6 + sink * .3, 2); double q = 9.3 * k;
      fill(oval(m[0], m[1], q, q * 1.03), mix(w.iris, NIGHT, .72));
      fill(oval(m[0], m[1], q * .9, q * .93), new RadialGradientPaint(new Point2D.Double(m[0] - 1.6, m[1] + 2.6), (float) q, new float[]{.1f, .6f, 1}, new Color[]{mix(w.iris, c(0xfff0c0), .42), w.iris, mix(w.iris, NIGHT, .5)}));
      for (int i = 0; i < 20; i++) { double an = i * .314; g.setStroke(new BasicStroke(.5f)); g.setPaint(a(i % 2 == 0 ? mix(w.iris, c(0xfff0c0), .5) : mix(w.iris, NIGHT, .5), .4)); g.draw(new Line2D.Double(m[0] + Math.cos(an) * q * .42, m[1] + Math.sin(an) * q * .42, m[0] + Math.cos(an) * q * .84, m[1] + Math.sin(an) * q * .84)); }
      fill(oval(m[0], m[1], q * .42, q * .44), c(0x0a0608));
      soft(white, stripe(face(2, in, -1, x - s * 7, -up + 4 + sink, x + s * 2, -up + 1.5 + sink, x + s * 10, -up + 4 + sink, out, -2), 7), c(0x100a14), .62, 2);
      fill(oval(m[0] + 3, m[1] - 3.2, 2.1, 2.3), a(c(0xfff8e8), .96)); fill(oval(m[0] - 3, m[1] + 3.4, 1.2, 1), a(c(0xffe0b0), .5));
      g.setClip(clip);
      fill(oval(P(in + s * 1.6, 3.4, 2)[0], P(in + s * 1.6, 3.4, 2)[1], 1.7, 1.5), mix(w.skin, c(0xc04848), .5));
      stroke(bottom, 1.3, .4, a(shade(1.05), .75));
      soft(faceShape, stripe(face(2, out - s * 4, low + 1.5, x, low + 3.4, in + s * 5, 6.6), 1.8), lit(.5), s > 0 ? .5 : .18, 1.2);
    }
    // Lashes, and the fold over them.
    Color ink = mix(c(0x120a0c), w.hair, .18);
    stroke(top, 3.1 + w.lash * 1.1, .6, ink);
    if (w.lash > .3) for (int i = 0; i < 4; i++) { double[] p = on(top, .62 + i * .11); stroke(new double[][]{p, {p[0] + s * (1.6 + i * .7), p[1] - 2 + i * .25}, {p[0] + s * (3 + i * 1.2) * (.6 + w.lash), p[1] - 3.4 + i * .5}}, 1.4, .2, ink); }
    stroke(face(1.5, in + s * 3, -4 + sink * .3, x - s * 6, -up - 1.8 + sink * .6 + cut, x + s * 4, -up - 3.4 + sink * .6 + cut * .5, out, -5 + droop), 1.7, .55, a(shade(1.0), .8));
    brow(s);
  }
  void brow(int s) {
    r = new Random(40 + s);
    double lift = glad > 0 ? -2.4 * glad : 0, frown = glad < 0 ? -glad : 0, th = 5.2 * w.brow, tilt = w.browTilt;
    double[][] low = face(4, s * 9, -15 + lift + frown * 5.5 - tilt, s * 20, -20 + lift + frown * 2 - tilt * .4, s * 34, -22 + lift - frown * .5 + tilt * .3, s * 50, -14 + lift + tilt);
    double[][] high = face(4, s * 10, -19 - th * .4 + lift + frown * 5 - tilt, s * 21, -22.5 - th + lift + frown * 2 - tilt * .4, s * 36, -24.5 - th * .8 + lift + tilt * .3, s * 51, -15 + lift + tilt);
    Path2D mass = new Path2D.Double(through(false, low)); double[][] back = new double[4][]; for (int i = 0; i < 4; i++) back[i] = high[3 - i]; mass.append(through(false, back), true); mass.closePath();
    Color k = mix(w.hair, NIGHT, .42);
    soft(faceShape, mass, k, .62, 1.6);
    for (int i = 0; i < 64 * Math.sqrt(w.brow); i++) {
      double t = r.nextDouble(), q = r.nextDouble(); double[] l = on(low, t), h = on(high, t), l2 = on(low, Math.min(1, t + .16)), h2 = on(high, Math.min(1, t + .16));
      double qq = Math.min(1, q + .32 * (1 - t)); double x0 = l[0] + (h[0] - l[0]) * q, y0 = l[1] + (h[1] - l[1]) * q, x1 = l2[0] + (h2[0] - l2[0]) * qq, y1 = l2[1] + (h2[1] - l2[1]) * qq;
      stroke(new double[][]{{x0, y0}, {(x0 + x1) / 2, (y0 + y1) / 2 - .5}, {x1, y1}}, 1.3, .4, a(mix(w.hair, r.nextDouble() < .3 ? LAMP : NIGHT, s > 0 ? .22 : .5), .85));
    }
    if (frown > 0) for (int i = -1; i <= 1; i += 2) stroke(face(3, i * 4, -27, i * 3, -19, i * 5, -10), 2, .5, a(shade(1), .7));
  }
  void mouth() {
    Shape f = faceShape; double y = 54, m = 23 + 2.6 * Math.max(0, glad), cor = -4.6 * glad - (w.age > .5 ? -.8 : 0), k = w.lips, gap = speak * 8;
    Color lip = mix(mix(w.skin, c(0xa8323a), .42), NIGHT, .12);
    double[][] line = face(4, -m, y + cor, -m * .5, y + .8, -3, y - .4, 0, y + .7, 3, y - .4, m * .5, y + .8, m, y + cor);
    double[][] lineUp = face(4, -m, y + cor, -m * .5, y + .4 - gap * .15, 0, y + .3 - gap * .2, m * .5, y + .4 - gap * .15, m, y + cor), lineLow = face(4, m, y + cor, m * .5, y + 1 + gap * .9, 0, y + 1.2 + gap, -m * .5, y + 1 + gap * .9, -m, y + cor);
    double uh = 6.2 * k, lh = 8.2 * k;
    // Shade at the corners and under it all.
    for (int s = -1; s <= 1; s += 2) soft(f, oval(P(s * (m + 1), y + cor + .5, 2)[0], P(s * (m + 1), y + cor + .5, 2)[1], 4.4, 4), shade(.85), .5, 3);
    soft(f, through(true, face(2, -15, y + lh + 2 + gap, 0, y + lh + 3.4 + gap, 15, y + lh + 2 + gap, 10, y + lh + 8 + gap, -10, y + lh + 8 + gap)), shade(.75), .5, 3.2);
    soft(f, oval(P(1, y - 12, 4)[0], P(1, y - 12, 4)[1], 3, 5), shade(.6), .4, 2);
    Path2D upper = through(true, face(4, -m, y + cor, -m * .5, y - uh * .62 - gap * .15, -5, y - uh - gap * .2, 0, y - uh * .78 - gap * .2, 5, y - uh - gap * .2, m * .5, y - uh * .62 - gap * .15, m, y + cor, m * .5, y + 1.4, 0, y + 1.4, -m * .5, y + 1.4));
    Path2D lower = through(true, face(4, -m * .96, y + cor + .4, -m * .5, y + gap * .9, 0, y + 1 + gap, m * .5, y + gap * .9, m * .96, y + cor + .4, m * .55, y + lh * .8 + gap, 0, y + lh + gap, -m * .55, y + lh * .8 + gap));
    soft(f, upper, mix(lip, NIGHT, .26), .85, .9); soft(f, lower, lip, .78, 1.1);
    soft(lower, oval(P(6, y + lh * .5 + gap, 6)[0], P(6, y + lh * .5 + gap, 6)[1], 7, 2), lit(.75), .62, 1.6);
    soft(lower, through(true, face(4, -m, y, -6, y, -10, y + lh + gap, -m, y + lh + gap)), shade(.9), .45, 3);
    soft(upper, through(true, face(4, -m, y - 8, -4, y - 8, -4, y + 4, -m, y + 4)), shade(1), .35, 3);
    if (gap > .5) {
      Path2D in = new Path2D.Double(through(false, lineUp)); in.append(through(false, lineLow), true); in.closePath(); fill(in, c(0x240a0e));
      soft(in, through(true, face(4, -m * .6, y - 3, m * .6, y - 3, m * .5, y + 2.4, -m * .5, y + 2.4)), c(0xe8dccc), .75, .7);
    } else stroke(line, 2.5, .5, mix(c(0x2a0c10), w.skin, .12));
    for (int s = -1; s <= 1; s += 2) stroke(face(4, s * (m - 3), y + cor * .7 + .2, s * m, y + cor, s * (m + 2), y + cor - 1.2 * Math.signum(glad + .01)), 2, .5, a(c(0x2a0c10), .75));
  }

  // ------------------------------------------------------------ garb
  static final Shape ALL = new Rectangle(0, 0, W, H);
  /** Cloth that falls in folds, between a dark and a lit side. */
  void cloth(Shape s, Color k, int folds, double x0, double x1, double y0, double y1) {
    fill(s, across(x0, 0, mix(k, NIGHT, .78), x1, 0, mix(k, NIGHT, .12)));
    for (int i = 0; i < folds; i++) {
      double t = (i + .3 + r.nextDouble() * .4) / folds, x = x0 + (x1 - x0) * t, bend = (t - .5) * 46 + r.nextGaussian() * 5, l = .1 + .5 * t;
      double[][] p = {{160 + (x - 160) * .5, y0}, {x - bend * .12, y0 + (y1 - y0) * .4}, {x + bend * .3, y1}};
      soft(s, stripe(p, 5 + r.nextDouble() * 8), mix(k, NIGHT, .88), .6, 5);
      double[][] q = {{p[0][0] + 5, p[0][1]}, {p[1][0] + 8, p[1][1]}, {p[2][0] + 9, p[2][1]}};
      soft(s, stripe(q, 3 + r.nextDouble() * 4), mix(k, LAMP, .45), l * .55, 3.5);
    }
    // A weave.
    Shape clip = g.getClip(); g.clip(s); g.setStroke(new BasicStroke(.4f)); Rectangle b = s.getBounds();
    for (int i = b.y; i < b.y + b.height; i += 2) { g.setPaint(a(i % 4 == 0 ? Color.BLACK : Color.WHITE, .035)); g.draw(new Line2D.Double(b.x, i, b.x + b.width, i + 3)); }
    for (int i = b.x; i < b.x + b.width; i += 2) { g.setPaint(a(i % 4 == 0 ? Color.BLACK : Color.WHITE, .03)); g.draw(new Line2D.Double(i, b.y, i + 2, b.y + b.height)); }
    g.setClip(clip);
  }
  void edge(double[][] p, double width, Color k, double alpha) { soft(null, stripe(p, width), k, alpha, 1.1); }
  /** Metal along a line: dark, then bright. */
  void band(double[][] p, double width, Color k) {
    fill(stripe(p, width + 1.6), mix(k, NIGHT, .85));
    fill(stripe(p, width), across(p[0][0], 0, mix(k, NIGHT, .55), p[p.length - 1][0], 0, mix(k, NIGHT, .02)));
    double[][] q = new double[p.length][]; for (int i = 0; i < p.length; i++) q[i] = new double[]{p[i][0], p[i][1] - width * .22};
    soft(null, stripe(q, width * .26), c(0xfff4d0), .75, .7);
  }
  void jewel(double x, double y, double s, Color k) {
    fill(oval(x, y, s * 1.35, s * 1.35), mix(c(0xd8a848), NIGHT, .5)); fill(oval(x + .4, y - .4, s * 1.2, s * 1.2), c(0xe0b458));
    fill(oval(x, y, s, s), new RadialGradientPaint(new Point2D.Double(x - s * .2, y + s * .4), (float) (s * 1.3), new float[]{0, .55f, 1}, new Color[]{mix(k, c(0xfff0d0), .6), k, mix(k, NIGHT, .7)}));
    fill(oval(x + s * .3, y - s * .4, s * .26, s * .2), a(Color.WHITE, .95));
  }
  static final double[][] SHOULDERS = pairs(-20, 410, -6, 360, 30, 330, 84, 312, 118, 300, 160, 296, 204, 300, 240, 314, 288, 332, 326, 362, 340, 410);
  Path2D mantle(double wide, double up) { double[][] p = new double[SHOULDERS.length][]; for (int i = 0; i < p.length; i++) p[i] = new double[]{160 + (SHOULDERS[i][0] - 160) * wide, SHOULDERS[i][1] - up}; return through(true, p); }
  /** Fur: many short hairs that stand off a line. */
  void fur(double[][] p, double out, int n, Color k) {
    for (int i = 0; i < n; i++) {
      double t = r.nextDouble(), off = (r.nextDouble() - .5) * out; double[] o = on(p, t); double an = Math.PI / 2 + r.nextGaussian() * .6 + (t - .5) * 1.4, l = out * (.35 + r.nextDouble() * .45);
      double x = o[0] + r.nextGaussian() * 2, y = o[1] + off; double light = Math.max(0, Math.min(1, (x - 60) / 240)) * (off < 0 ? 1 : .5);
      stroke(new double[][]{{x, y}, {x + Math.cos(an) * l * .5 + 1, y + Math.sin(an) * l * .5}, {x + Math.cos(an) * l, y + Math.sin(an) * l}}, 2.6, .3, mix(mix(k, NIGHT, .75 - .6 * light), LAMP, r.nextDouble() * light * .4));
    }
  }
  /** Plates of armor, lit from the right. */
  void plate(Shape s, Color k, double x0, double y0, double x1, double y1) {
    fill(s, new LinearGradientPaint((float) x0, (float) y0, (float) x1, (float) y1, new float[]{0, .35f, .62f, .78f, 1}, new Color[]{mix(k, NIGHT, .85), mix(k, NIGHT, .55), mix(k, NIGHT, .2), mix(k, c(0xfff0d8), .6), mix(k, NIGHT, .35)}));
    Shape rim = new BasicStroke(2.4f).createStrokedShape(s); soft(s, rim, NIGHT, .8, 1); 
    for (int i = 0; i < 12; i++) { Rectangle b = s.getBounds(); double x = b.x + r.nextDouble() * b.width, y = b.y + r.nextDouble() * b.height, an = r.nextDouble() * 3; Shape cl = g.getClip(); g.clip(s); g.setStroke(new BasicStroke(.5f)); g.setPaint(a(r.nextBoolean() ? Color.WHITE : Color.BLACK, .25)); g.draw(new Line2D.Double(x, y, x + Math.cos(an) * 9, y + Math.sin(an) * 9)); g.setClip(cl); }
  }
  double[] hp(double x, double y) { return P(x, y, -40); }
  /** Curves that follow the head. */
  double[][] head(double... v) { double[][] p = new double[v.length / 2][]; for (int i = 0; i < p.length; i++) p[i] = P(v[i * 2], v[i * 2 + 1], -34); return p; }
  void rim(Shape s, double alpha) { // What is behind them shines along their edge.
    Shape line = new BasicStroke(3.4f).createStrokedShape(s); soft(meet(s, new Rectangle(0, 0, W, H)), meet(line, new Rectangle(0, 0, 150, H)), c(0x7a90d8), alpha, 1.6); soft(s, meet(line, new Rectangle(170, 0, 150, H)), LAMP, alpha * .8, 1.4);
  }

  // ------------------------------------------------------------ the eight of them
  /** What is behind the face. */
  void behind(int n) {
    r = new Random(900 + n);
    switch (n) {
      case 0: { Path2D s = through(true, head(0, -110, 52, -96, 78, -50, 80, 10, 74, 70, 60, 110, -60, 112, -84, 70, -86, 0, -78, -60, -48, -98)); fill(s, mix(w.hair, NIGHT, .72));
        hair(head(-50, -60, -80, 0, -82, 60, -66, 116), head(-64, -40, -90, 10, -96, 70, -88, 122), 60, 3.2, 6, w.hair, .05, .2); hair(head(54, -60, 76, 0, 78, 50, 58, 104), head(62, -50, 86, 0, 88, 60, 74, 112), 50, 3.2, 6, w.hair, .5, .8); break; }
      case 2: { Path2D s = through(true, head(0, -108, 50, -96, 68, -54, 60, -10, -74, 0, -76, -54, -50, -96)); fill(s, mix(w.hair, NIGHT, .6)); break; }
      case 3: { Path2D s = shape(160, 44, 226, 66, 258, 140, 262, 230, 300, 310, 320, 410, 0, 410, 20, 310, 60, 230, 62, 140, 92, 66); fill(s, across(40, 0, mix(w.cloth, NIGHT, .9), 280, 0, mix(w.cloth, NIGHT, .55)));
        fill(shape(160, 60, 212, 82, 238, 150, 240, 250, 210, 330, 110, 330, 78, 250, 80, 150, 108, 82), mix(w.cloth, NIGHT, .92)); break; }
      case 4: { // Locs, behind.
        for (int i = 0; i < 15; i++) { double t = i / 14.0, x = -78 + 156 * t; lock(head(x * .7, -70, x * 1.02, -10, x * 1.06, 50, x * .98 + r.nextGaussian() * 5, 108 + r.nextDouble() * 22), 8.5, t); } break; }
      case 6: { Path2D s = through(true, head(0, -106, 50, -94, 66, -54, 60, 0, -70, 0, -72, -54, -50, -94)); fill(s, mix(w.hair, NIGHT, .6)); break; }
      case 7: { Path2D s = through(true, head(0, -112, 56, -98, 84, -50, 90, 20, 96, 100, 92, 190, -100, 200, -104, 100, -94, 10, -84, -50, -54, -98)); fill(s, mix(w.hair, NIGHT, .75));
        hair(head(-40, -80, -84, -10, -92, 90, -96, 200), head(-64, -60, -96, 0, -108, 100, -116, 200), 90, 2.8, 5, w.hair, .04, .2); hair(head(44, -80, 78, -10, 80, 80, 70, 190), head(60, -70, 92, 0, 100, 90, 100, 196), 90, 2.8, 5, w.hair, .45, .95); break; }
      default:
    }
  }
  /** A lock, bound as it goes. */
  void lock(double[][] p, double width, double light) {
    Color k = w.hair; fill(stripe(p, width), mix(k, NIGHT, .8));
    for (int i = 0; i < 26; i++) { double t = i / 26.0; double[] o = on(p, t), q = on(p, Math.min(1, t + .03)); double an = Math.atan2(q[1] - o[1], q[0] - o[0]) + .9; stroke(new double[][]{{o[0] - Math.cos(an) * width * .46, o[1] - Math.sin(an) * width * .46}, {o[0] + 1, o[1]}, {o[0] + Math.cos(an) * width * .46, o[1] + Math.sin(an) * width * .46}}, 2.2, .6, mix(mix(k, NIGHT, .5 - .35 * light), LAMP, light * (.1 + r.nextDouble() * .25))); }
  }
  /** A braid along a curve. */
  void braid(double[][] p, double width, double light) {
    fill(stripe(p, width * 1.04), mix(w.hair, NIGHT, .82)); int n = 13;
    for (int i = 0; i < n; i++) for (int s = -1; s <= 1; s += 2) {
      double t = (i + (s > 0 ? .5 : 0)) / n; double[] o = on(p, t), q = on(p, Math.min(1, t + .5 / n)), z = on(p, Math.min(1, t + 1.3 / n)); double an = Math.atan2(q[1] - o[1], q[0] - o[0]), nx = -Math.sin(an) * width * .5, ny = Math.cos(an) * width * .5;
      for (int j = 0; j < 7; j++) { double u = j / 6.0; stroke(new double[][]{{o[0] + nx * s * (1 - u * .4), o[1] + ny * s * (1 - u * .4)}, {q[0] + nx * s * (.72 - u * .5), q[1] + ny * s * (.72 - u * .5)}, {z[0] - nx * s * .2, z[1] - ny * s * .2}}, width * .16, .4, mix(mix(w.hair, NIGHT, .72 - .5 * light - .12 * u), LAMP, (u > .2 && u < .6 ? .34 : .08) * light)); }
    }
  }
  /** Shoulders, and what they wear on them. */
  void body(int n) {
    r = new Random(700 + n); Path2D m = mantle(1, 0); Color k = w.cloth;
    switch (n) {
      case 0: cloth(m, k, 13, -10, 330, 300, 410); rim(m, .7);
        { Path2D v = shape(120, 300, 160, 352, 206, 300, 196, 340, 168, 400, 152, 400, 124, 340); fill(v, mix(c(0x2b1a16), NIGHT, .3)); cloth(v, c(0x5a4034), 4, 120, 206, 300, 400); }
        fur(pairs(20, 344, 66, 322, 104, 306, 122, 320, 142, 362, 154, 404), 26, 420, c(0x50423c)); fur(pairs(306, 350, 262, 326, 222, 308, 204, 320, 182, 360, 168, 404), 26, 420, c(0x6a5448)); break;
      case 1: cloth(m, k, 9, -10, 330, 300, 410); rim(m, .7);
        for (int s = -1; s <= 1; s += 2) { Path2D lap = s < 0 ? shape(112, 300, 92, 322, 84, 360, 108, 410, 152, 410, 150, 352) : shape(210, 300, 236, 322, 246, 360, 224, 410, 168, 410, 170, 352); cloth(lap, mix(k, NIGHT, .2), 3, s < 0 ? 84 : 168, s < 0 ? 152 : 246, 300, 410); double[][] e = s < 0 ? pairs(112, 302, 92, 324, 84, 360, 106, 408) : pairs(210, 302, 236, 324, 246, 360, 226, 408); band(e, 2.6, c(0xe0b458)); }
        { Path2D v = shape(118, 300, 160, 346, 204, 300, 186, 410, 140, 410); cloth(v, c(0xd8d0bc), 3, 118, 204, 300, 410); }
        for (int s = -1; s <= 1; s += 2) { double x = s < 0 ? 34 : 286; band(pairs(x - 34, 338 + (s < 0 ? 8 : -6), x, 328, x + 34, 338 + (s < 0 ? -6 : 8)), 11, c(0xd8a848)); for (int i = 0; i < 16; i++) { double q = x - 34 + i * 4.5; stroke(new double[][]{{q, 340 + Math.abs(i - 8) * .4}, {q + r.nextGaussian(), 356}, {q + r.nextGaussian() * 2, 372}}, 3, .3, mix(c(0xd8a848), NIGHT, s < 0 ? .6 : .15 + r.nextDouble() * .3)); } }
        for (int i = 0; i < 2; i++) { jewel(122 - i * 2, 362 + i * 30, 4.2, c(0xe0b458)); jewel(206 + i * 2, 362 + i * 30, 4.2, c(0xe0b458)); } break;
      case 2: cloth(m, k, 10, -10, 330, 300, 410); rim(m, .7); { Path2D v = shape(112, 302, 160, 340, 210, 302, 204, 410, 116, 410); cloth(v, c(0x6a7088), 4, 112, 210, 300, 410); for (int i = 0; i < 4; i++) band(pairs(120 + i * 2, 348 + i * 16, 160, 360 + i * 16, 202 - i * 2, 348 + i * 16), 3, c(0x9098a8)); }
        fur(pairs(-10, 366, 30, 338, 76, 316, 110, 304, 130, 320, 122, 360, 112, 410), 40, 700, c(0x8a8884)); fur(pairs(330, 366, 290, 340, 244, 318, 212, 304, 194, 322, 200, 360, 210, 410), 40, 700, c(0xb0a89c)); break;
      case 3: cloth(m, k, 14, -10, 330, 300, 410); rim(m, .7); { Path2D v = shape(130, 298, 160, 330, 192, 298, 190, 410, 130, 410); cloth(v, c(0xe8def4), 6, 130, 192, 298, 410); }
        for (int s = -1; s <= 1; s += 2) { double x = 160 + s * 78; Path2D wing = shape(160 + s * 34, 312, 160 + s * 84, 322, 160 + s * 120, 350, 160 + s * 112, 388, 160 + s * 78, 404, 160 + s * 46, 376); soft(m, wing, mix(c(0xf0e4ff), NIGHT, s < 0 ? .6 : .1), .55, 1.5); soft(m, new BasicStroke(2.4f).createStrokedShape(wing), c(0x3a2350), .6, 1); fill(oval(x + s * 8, 360, 12, 12), a(c(0x3a2350), .85)); fill(oval(x + s * 8, 360, 8, 8), a(c(0xd8a0ff), .9)); fill(oval(x + s * 8, 360, 3.6, 3.6), a(c(0x1c1028), .95)); for (int i = 0; i < 4; i++) soft(m, stripe(pairs(160 + s * 40, 320, 160 + s * (70 + i * 10), 346 + i * 12, 160 + s * (92 + i * 4), 372 + i * 8), 1.2), c(0x3a2350), .5, .6); } break;
      case 4: cloth(m, c(0x6a4a30), 7, -10, 330, 300, 410); rim(m, .7); for (int i = 0; i < 2; i++) { Path2D strap = i == 0 ? shape(0, 300, 40, 296, 196, 420, 150, 420) : shape(262, 290, 300, 290, 268, 430, 238, 430); fill(strap = new Path2D.Double(meet(strap, m)), across(40, 0, c(0x2a1a10), 290, 0, c(0x7a5230))); soft(null, new BasicStroke(1.2f).createStrokedShape(strap), c(0x140a06), .7, .6); }
        { Path2D s = shape(96, 296, 160, 282, 222, 296, 246, 318, 232, 344, 186, 356, 150, 362, 104, 348, 80, 322); cloth(s, k, 9, 80, 246, 290, 360); for (int i = 0; i < 4; i++) { double[][] f = pairs(90 + i * 4, 304 + i * 12, 130, 320 + i * 11, 180, 322 + i * 10, 234 - i * 4, 304 + i * 10); soft(s, stripe(f, 4.5), mix(k, NIGHT, .85), .7, 2.6); for (int j = 0; j < 3; j++) f[j][1] -= 4; soft(s, stripe(f, 2), mix(k, LAMP, .5), .5, 1.6); } double[][] hem = pairs(82, 326, 106, 346, 150, 358, 186, 352, 230, 341, 244, 320); for (int i = 0; i < 26; i++) { double[] q = on(hem, i / 25.0); fill(oval(q[0], q[1], 1.8, 1.8), mix(c(0xf0dc9c), NIGHT, .5 - i / 52.0)); } } break;
      case 5: cloth(m, k, 11, -10, 330, 300, 410); rim(m, .7); { Path2D v = shape(122, 300, 160, 330, 200, 300, 206, 410, 118, 410); cloth(v, c(0xd0f0ea), 4, 118, 206, 300, 410); }
        for (int s = -1; s <= 1; s += 2) { double[][] e = s < 0 ? pairs(118, 296, 104, 330, 112, 410) : pairs(204, 296, 222, 330, 212, 410); band(e, 8, c(0x2c6a70)); for (int i = 0; i < 7; i++) { double[] q = on(e, .1 + i * .135); Path2D d = new Path2D.Double(); d.moveTo(q[0], q[1] - 5); d.lineTo(q[0] + 4, q[1]); d.lineTo(q[0], q[1] + 5); d.lineTo(q[0] - 4, q[1]); d.closePath(); fill(d, mix(c(0x9ff4ea), NIGHT, s < 0 ? .5 : .05)); } }
        { band(pairs(128, 318, 144, 350, 160, 362, 180, 350, 194, 318), 2, c(0xd8c080)); Path2D lens = new Path2D.Double(oval(161, 378, 15, 15)); fill(lens, c(0x1a3a40)); fill(oval(161, 378, 14, 14), new RadialGradientPaint(new Point2D.Double(157, 384), 18, new float[]{0, .5f, 1}, new Color[]{c(0xe8fffa), c(0x58c9c0), c(0x0f3038)})); fill(oval(167, 371, 4, 3), a(Color.WHITE, .9)); g.setStroke(new BasicStroke(2.6f)); g.setPaint(c(0xd8b460)); g.draw(oval(161, 378, 15, 15)); } break;
      case 6: cloth(m, k, 8, -10, 330, 300, 410); rim(m, .7); { Path2D cu = shape(84, 330, 120, 306, 160, 318, 204, 306, 242, 330, 250, 410, 74, 410); plate(cu, c(0x8a8e98), 80, 320, 250, 400); soft(cu, stripe(pairs(160, 318, 162, 410), 3), NIGHT, .7, 2); for (int i = 0; i < 7; i++) { jewel(92 + i * 24, 334 + Math.abs(i - 3) * -2 + 4, 2, c(0xd8b060)); } }
        for (int s = -1; s <= 1; s += 2) for (int i = 2; i >= 0; i--) { double x = 160 + s * 116; Path2D pl = shape(x - 54, 372 - 12 + i * 16, x - 44, 336 + i * 15, x, 318 + i * 15, x + 44, 336 + i * 15, x + 54, 360 + i * 16, x, 350 + i * 17); plate(pl, s < 0 ? c(0x6a6e78) : c(0xa0a4ae), x - 50, 340, x + 50, 360); band(s < 0 ? pairs(x - 50, 358 + i * 16, x - 4, 347 + i * 16, x + 50, 358 + i * 16) : pairs(x - 50, 358 + i * 16, x + 4, 347 + i * 16, x + 50, 358 + i * 16), 2, c(0xc09850)); }
        { Path2D go = shape(104, 284, 160, 300, 218, 284, 228, 316, 198, 338, 160, 346, 122, 338, 94, 316); plate(go, c(0x9a9ea8), 100, 290, 226, 330); band(pairs(96, 316, 124, 338, 160, 346, 198, 338, 226, 316), 2.6, c(0xd0a858)); } break;
      default: cloth(m, c(0x3a2a56), 11, -10, 330, 300, 410); rim(m, .7); for (int s = -1; s <= 1; s += 2) { Path2D lap = s < 0 ? shape(116, 296, 76, 314, 34, 338, 40, 410, 132, 410, 148, 352) : shape(206, 296, 250, 314, 290, 338, 286, 410, 188, 410, 174, 352); cloth(lap, k, 5, s < 0 ? 34 : 174, s < 0 ? 148 : 290, 296, 410); double[][] e = s < 0 ? pairs(118, 298, 136, 326, 148, 356, 134, 408) : pairs(204, 298, 188, 326, 174, 356, 186, 408); band(e, 3.4, c(0xf0cc70)); for (int i = 0; i < 9; i++) { double x = s < 0 ? 52 + (i % 3) * 26 : 208 + (i % 3) * 26, y = 344 + (i / 3) * 24; stroke(new double[][]{{x - 7, y + 4}, {x, y - 5}, {x + 7, y + 4}}, 2, .5, a(c(0xf8e0a0), s < 0 ? .25 : .55)); stroke(new double[][]{{x, y - 6}, {x + 1, y}, {x, y + 8}}, 2, .4, a(c(0xf8e0a0), s < 0 ? .2 : .45)); } }
        jewel(161, 352, 8, c(0x7a4ad0)); band(pairs(130, 306, 148, 336, 161, 342, 176, 336, 194, 306), 1.8, c(0xf0cc70));
    }
  }
  /** Collars, which stand before the neck. */
  void collar(int n) {
    r = new Random(500 + n); Color k = w.cloth;
    switch (n) {
      case 0: { Path2D s = shape(96, 274, 104, 262, 128, 290, 160, 312, 194, 292, 222, 262, 234, 276, 226, 306, 196, 330, 160, 350, 124, 330, 98, 308); cloth(s, k, 8, 92, 236, 270, 346); for (int i = 0; i < 3; i++) { double[][] f = pairs(98 + i * 5, 280 + i * 10, 130, 304 + i * 10, 162, 320 + i * 9, 196, 304 + i * 10, 230 - i * 4, 280 + i * 10); soft(s, stripe(f, 5), mix(k, NIGHT, .85), .65, 3); for (double[] q : f) q[1] -= 4; soft(s, stripe(f, 2), mix(k, LAMP, .5), .45, 1.6); } jewel(160, 342, 8, c(0xff7a2d)); rim(s, .5); break; }
      case 1: { for (int s = -1; s <= 1; s += 2) { Path2D q = s < 0 ? shape(112, 262, 122, 300, 152, 328, 138, 346, 100, 316, 96, 280) : shape(206, 262, 198, 300, 170, 328, 184, 346, 226, 316, 224, 280); cloth(q, mix(k, NIGHT, .1), 2, 96, 226, 262, 346); band(s < 0 ? pairs(112, 264, 122, 300, 151, 328) : pairs(206, 264, 198, 300, 171, 328), 2.4, c(0xe0b458)); } Path2D kn = shape(142, 300, 160, 296, 182, 300, 178, 320, 160, 326, 146, 320); cloth(kn, c(0xe8e0cc), 3, 142, 182, 296, 326); break; }
      case 5: { Path2D s = shape(104, 250, 118, 292, 160, 320, 206, 292, 218, 250, 230, 276, 222, 312, 160, 344, 102, 312, 94, 276); cloth(s, mix(k, NIGHT, .15), 6, 94, 230, 250, 344); band(pairs(104, 252, 119, 292, 160, 320, 205, 292, 217, 252), 2.6, c(0xd8c080)); break; }
      case 7: { Path2D s = shape(96, 238, 120, 296, 138, 312, 128, 322, 98, 306, 78, 260); fill(s, across(78, 0, c(0x1a1228), 138, 0, c(0x6a5228))); Path2D s2 = shape(226, 238, 202, 296, 184, 312, 194, 322, 226, 306, 248, 260); fill(s2, across(184, 0, c(0x8a6a2c), 248, 0, c(0xe8c468))); band(pairs(97, 240, 121, 296, 138, 312), 2.4, c(0xf0cc70)); band(pairs(225, 240, 201, 296, 184, 312), 2.4, c(0xf8dc90)); break; }
      case 3: { Path2D s = shape(112, 276, 134, 298, 160, 308, 188, 298, 210, 276, 214, 296, 188, 320, 160, 330, 132, 320, 108, 296); cloth(s, c(0xe8def4), 7, 108, 214, 276, 330); jewel(160, 320, 6, c(0xa060e0)); break; }
      default:
    }
  }
  /** Hair, beards and whatever is on the head. */
  void before(int n) {
    r = new Random(300 + n); Color h = w.hair;
    switch (n) {
      case 0: { Path2D cap = through(true, head(0, -110, 42, -102, 72, -66, 74, -20, 66, -6, 60, -44, 40, -62, 12, -68, -16, -56, -44, -40, -60, -16, -62, 20, -76, 24, -80, -30, -66, -76, -34, -104)); fill(cap, mix(h, NIGHT, .62));
        hair(head(8, -104, -24, -78, -58, -40, -66, 24, -62, 58), head(-20, -112, -66, -80, -84, -20, -84, 40, -74, 76), 120, 2.6, 3, h, .18, .05); hair(head(8, -104, 36, -84, 58, -50, 64, -4, 60, 30), head(10, -113, 60, -92, 82, -40, 80, 20, 70, 60), 110, 2.6, 3, h, .55, .95); hair(head(8, -105, -14, -86, -40, -62, -58, -34), head(6, -104, 4, -86, -30, -56, -56, -22), 60, 2.2, 2, h, .5, .3);
        r = new Random(4); hair(head(10, -105, 40, -88, 62, -46, 64, 10), head(12, -106, 46, -86, 66, -44, 67, 12), 5, 1.7, 2, c(0xb89080), .5, .7); 
        for (int i = 0; i < 5; i++) soft(faceShape, stripe(face(2, -46 + i * 5, 24 + i * 5, -38 + i * 5, 30 + i * 4), 4 - i * .4), c(0x1a1210), .13, 2.4); break; }
      case 1: beard(1); cap(); break;
      case 2: { Path2D capS = through(true, head(0, -108, 46, -98, 70, -60, 66, -14, 58, -46, 36, -70, 4, -74, -30, -66, -54, -42, -62, -8, -72, -14, -74, -60, -46, -98)); fill(capS, mix(h, NIGHT, .55)); hair(head(2, -108, 2, -92, 2, -74), head(-64, -14, -66, -50, -60, -30), 10, 2, 1, h, .2, .1);
        hair(head(2, -108, -30, -92, -56, -56, -64, -10), head(0, -74, -24, -72, -46, -52, -60, -12), 70, 2.4, 1.6, h, .25, .35); hair(head(2, -108, 36, -96, 60, -56, 64, -12), head(2, -74, 30, -72, 52, -50, 60, -14), 70, 2.4, 1.6, h, .8, .75);
        braid(head(-70, -18, -66, -62, -40, -92, 0, -102, 42, -92, 66, -60, 68, -16), 17, .62); braid(new double[][]{P(67, -34, -46), P(72, 36, -30), P(76, 90, -6), {250, 330}, {246, 400}}, 19, .95);
        { double[][] e = {P(70, 66, -20), P(76, 70, -16), P(82, 66, -14)}; band(e, 6, c(0xa8b0c0)); } double[][] ci = face(6, -58, -44, -34, -58, 0, -62, 34, -58, 58, -42); band(ci, 4, c(0xa8b0c0)); double[] j = P(2, -60, 8); Path2D gem = new Path2D.Double(); gem.moveTo(j[0], j[1] - 9); gem.lineTo(j[0] + 8, j[1]); gem.lineTo(j[0], j[1] + 12); gem.lineTo(j[0] - 8, j[1]); gem.closePath(); fill(gem, c(0x2a3a4a)); Path2D g2 = new Path2D.Double(); g2.moveTo(j[0], j[1] - 7); g2.lineTo(j[0] + 6, j[1]); g2.lineTo(j[0], j[1] + 9); g2.closePath(); fill(g2, c(0x9fc4e0)); break; }
      case 3: { Path2D capS = through(true, head(0, -106, 46, -96, 66, -60, 64, 0, 56, 30, 58, -20, 40, -56, 4, -80, -34, -56, -56, -18, -58, 40, -70, 40, -70, -50, -44, -96)); fill(capS, mix(h, NIGHT, .45)); hair(head(2, -104, -24, -80, -50, -36, -60, 44), head(-6, -106, -50, -84, -72, -30, -74, 60), 90, 2.2, 2, h, .2, .1); hair(head(4, -104, 30, -80, 52, -30, 58, 34), head(8, -106, 54, -84, 70, -30, 70, 50), 90, 2.2, 2, h, .7, .95);
        Path2D hood = new Path2D.Double(shape(160, 34, 216, 50, 252, 110, 258, 190, 268, 260, 300, 330, 252, 330, 232, 270, 236, 190, 228, 128, 206, 84, 164, 64, 118, 84, 92, 130, 84, 190, 86, 270, 64, 330, 20, 330, 52, 260, 62, 190, 66, 110, 104, 50)); cloth(hood, w.cloth, 12, 40, 284, 40, 330); band(pairs(64, 328, 86, 270, 84, 190, 92, 130, 118, 84, 164, 64, 206, 84, 228, 128, 236, 190, 232, 270, 252, 328), 3, c(0xe8def4)); rim(hood, .9);
        for (int s = -1; s <= 1; s += 2) { double[][] an = s < 0 ? pairs(150, 62, 132, 34, 104, 14, 70, 10) : pairs(178, 62, 196, 34, 224, 14, 258, 10); fill(stripe(an, 2.4), c(0xd8c4a0)); for (int i = 0; i < 22; i++) { double t = .12 + i * .04; double[] o = on(an, t); for (int q = -1; q <= 1; q += 2) stroke(new double[][]{o, {o[0] + s * 5, o[1] + q * 5 - 2}, {o[0] + s * 8, o[1] + q * (12 - i * .3) - 2}}, 1.6, .4, mix(c(0xe8d8f8), NIGHT, s < 0 ? .45 : .05)); } }
        double[] j = P(2, -62, 6); jewel(j[0], j[1], 6, c(0xb070f0)); for (int i = -2; i <= 2; i++) if (i != 0) { double[] q = P(2 + i * 13, -60 + Math.abs(i) * 4, 4); fill(oval(q[0], q[1], 2, 2), c(0xf8f0ff)); }
        for (int s = -1; s <= 1; s += 2) for (int i = 0; i < 3; i++) { double[] q = P(s * (26 + i * 8), 22 + i * 2 - i * i, 2); fill(oval(q[0], q[1], 2.2 - i * .4, 2.2 - i * .4), a(c(0x8a50c8), .75)); } break; }
      case 4: { Path2D wrap = through(true, head(0, -116, 48, -106, 76, -70, 76, -36, 60, -44, 34, -62, 2, -68, -32, -60, -58, -42, -74, -34, -78, -70, -50, -106)); cloth(wrap, w.cloth, 2, 90, 240, 60, 130); for (int i = 0; i < 5; i++) { double[][] f = head(-74 + i * 2, -40 - i * 12, -36, -66 - i * 9, 4, -74 - i * 8, 40, -68 - i * 9, 74 - i * 2, -40 - i * 13); soft(wrap, stripe(f, 4), mix(w.cloth, NIGHT, .85), .7, 2.4); for (double[] q : f) q[1] -= 4; soft(wrap, stripe(f, 2.2), mix(w.cloth, LAMP, .5), .55, 1.4); } double[][] hem = head(-74, -36, -56, -42, -32, -60, 2, -68, 34, -62, 60, -44, 74, -37); band(hem, 3, c(0xf0dc9c)); for (int i = 0; i < 15; i++) { double[] q = on(head(-72, -50, -50, -58, -28, -74, 4, -80, 36, -74, 60, -58, 74, -50), i / 14.0); Path2D d = new Path2D.Double(); d.moveTo(q[0], q[1] - 4); d.lineTo(q[0] + 3.4, q[1] + 2.4); d.lineTo(q[0] - 3.4, q[1] + 2.4); d.closePath(); fill(d, mix(c(0xf0dc9c), NIGHT, .55 - i * .035)); } rim(wrap, .7);
        for (int s = -1; s <= 1; s += 2) { double x = s < 0 ? -72 : 70; for (int i = 0; i < 3; i++) lock(head(x + s * i * 4, -40, x + s * (4 + i * 5), 10, x + s * (2 + i * 4), 60, x - s * 2 + s * i * 5, 104 + i * 8), 8, s < 0 ? .12 : .9); for (int i = 0; i < 2; i++) { double[] q = P(x + s * (4 + i * 5), 52 + i * 20, -34); band(new double[][]{{q[0] - 5, q[1]}, {q[0], q[1] + .5}, {q[0] + 5, q[1]}}, 5, c(0xe0b458)); } }
        for (int s = -1; s <= 1; s += 2) for (int i = 0; i < (s > 0 ? 3 : 4); i++) { double[] q = P(s * (20 + i * 8.5), 21 + i * 1.2 - i * i * .9, 2); fill(oval(q[0], q[1], 1.7, 1.7), a(c(0xfff0d0), s < 0 ? .55 : .92)); } { double[] q = P(2, -42, 4); for (int i = 0; i < 3; i++) fill(oval(q[0], q[1] + i * 7 - 6, 1.9, 1.9), a(c(0xfff0d0), .85)); } double[] er = P(-66, 34, -60); g.setStroke(new BasicStroke(2.2f)); g.setPaint(c(0xd8a848)); g.draw(oval(er[0], er[1] + 8, 7, 9)); break; }
      case 5: { soft(faceShape, oval(P(18, -74, 0)[0], P(18, -74, 0)[1], 22, 11), c(0xfff4e0), .6, 8); soft(faceShape, oval(P(22, -78, 0)[0], P(22, -78, 0)[1], 8, 4), c(0xffffff), .6, 3); for (int s = -1; s <= 1; s += 2) hair(head(s * 64, -30, s * 66, -6, s * 62, 20), head(s * 58, -34, s * 58, -8, s * 57, 18), 46, 1.6, 2, h, s < 0 ? .1 : .6, s < 0 ? .1 : .5); beard(2); specs(); break; }
      case 6: { Path2D capS = through(true, head(0, -110, 48, -100, 66, -62, 62, -22, 60, -14, 58, -46, 42, -66, 14, -64, -8, -72, -36, -62, -56, -44, -60, -8, -70, -12, -74, -60, -48, -100)); fill(capS, mix(h, NIGHT, .55)); hair(head(0, -70, 0, -90, 8, -106, 30, -110), head(-58, -40, -70, -60, -62, -86, -34, -108), 90, 3, 4, h, .3, .12); hair(head(4, -66, 10, -88, 24, -104, 44, -104), head(58, -40, 70, -56, 72, -78, 58, -98), 90, 3, 4, h, .8, .95); for (int s = -1; s <= 1; s += 2) hair(head(s * 58, -44, s * 62, -14, s * 59, 18), head(s * 70, -50, s * 70, -16, s * 64, 14), 40, 2.2, 2, h, s < 0 ? .1 : .7, s < 0 ? .1 : .8); beard(3);
        stroke(face(4, 18, -38, 25, -22, 31, -10), 3, .5, a(mix(w.skin, c(0xffd8c8), .6), .9)); stroke(face(4, 33, 10, 37, 24, 38, 36), 3, .3, a(mix(w.skin, c(0xffd8c8), .6), .9)); stroke(face(4, 19.6, -38, 26.6, -22, 32.6, -10), 1.4, .5, a(shade(.8), .8)); break; }
      default: { Path2D capS = through(true, head(0, -112, 48, -102, 76, -62, 80, 0, 78, 60, 66, 70, 64, 10, 58, -30, 34, -70, 6, -84, -24, -66, -54, -34, -62, 10, -68, 80, -88, 80, -88, -10, -78, -64, -46, -102)); fill(capS, mix(h, NIGHT, .66)); hair(head(4, -106, -30, -76, -58, -30, -64, 40, -70, 110), head(-4, -114, -60, -90, -90, -30, -96, 50, -98, 130), 130, 2.6, 3, h, .22, .06); hair(head(6, -106, 30, -78, 58, -30, 64, 30, 66, 100), head(10, -114, 60, -92, 86, -34, 88, 40, 86, 120), 130, 2.6, 3, h, .6, 1); hair(head(4, -108, -10, -90, -34, -62, -56, -30), head(2, -108, 0, -88, -26, -56, -54, -20), 40, 2, 2, h, .6, .4); crown(); }
    }
  }
  void beard(int kind) {
    Color h = w.hair; double full = kind == 2 ? .5 : 1;
    if (kind == 2) { hair(face(2, -16, 64, -15, 80, -6, 102), face(2, 16, 64, 15, 80, 8, 102), 120, 1.7, 2, h, .12, .6); }
    else {
      double drop = kind == 1 ? 142 : 124;
      Path2D s = through(true, face3(-60, 4, -50, -52, 36, -30, -32, 46, -4, -18, 60, 2, 0, 66, 4, 18, 60, 2, 34, 46, -4, 53, 34, -30, 60, 4, -50, 58, 50, -42, 46, 86, -20, 22, drop - 8, -6, 0, drop, -4, -24, drop - 8, -6, -50, 88, -20, -60, 50, -42));
      soft(null, s, mix(h, NIGHT, .66), .96, 2.2);
      hair(face3(-58, 2, -50, -58, 40, -40, -46, 80, -20, -22, drop - 14, -8), face3(-8, 66, 4, -10, 84, 4, -8, 102, 0, -4, drop, -4), 150, 2.8, 5, h, .04, .3);
      hair(face3(-10, 66, 4, -12, 84, 4, -10, 104, 0, -12, drop - 4, -4), face3(10, 66, 4, 12, 84, 4, 12, 104, 0, 10, drop - 2, -4), 60, 2.6, 4, h, .25, .5);
      hair(face3(8, 66, 4, 10, 84, 4, 8, 102, 0, 2, drop, -4), face3(58, 2, -50, 57, 40, -40, 44, 78, -20, 20, drop - 14, -8), 150, 2.8, 5, h, .4, .85);
    }
    for (int s = -1; s <= 1; s += 2) hair(face(5, s * 1, 43, s * 12, 45, s * 24, 54, s * (kind == 2 ? 24 : 33), kind == 2 ? 62 : 70), face(5, s * 3, 49, s * 12, 51, s * 20, 58, s * (kind == 2 ? 19 : 25), kind == 2 ? 64 : 74), (int) (46 * (.5 + full * .5)), 2.1, 1.4, h, s < 0 ? .2 : .65, s < 0 ? .12 : .7);
  }
  void cap() {
    Path2D crownS = through(true, head(-4, -122, 48, -116, 88, -92, 84, -62, 62, -50, 0, -58, -60, -48, -84, -58, -90, -90, -54, -116)); cloth(crownS, w.cloth, 7, 70, 250, 46, 120); soft(crownS, stripe(head(-82, -70, 0, -84, 82, -72), 12), NIGHT, .6, 6); rim(crownS, .8);
    Path2D bandS = through(true, head(-70, -58, -36, -70, 0, -73, 36, -70, 68, -58, 66, -38, 34, -52, 0, -55, -34, -52, -67, -38)); fill(bandS, across(90, 0, c(0x0a1422), 230, 0, c(0x1e3a5c))); band(head(-70, -58, -36, -70, 0, -73, 36, -70, 68, -58), 2, c(0xe0b458));
    Path2D peak = through(true, face3(-58, -36, 6, -30, -50, 16, 4, -54, 22, 36, -50, 16, 60, -36, 4, 44, -30, 24, 6, -36, 34, -36, -31, 26)); fill(peak, across(95, 0, c(0x05080e), 230, 0, c(0x38506a))); soft(peak, stripe(face(22, -34, -42, 4, -46, 40, -42), 4), c(0xa8c4e0), .6, 2); soft(faceShape, through(true, face(0, -60, -38, 0, -44, 60, -38, 50, -20, 4, -24, -52, -20)), shade(1.1), .6, 5);
    double[] j = P(2, -63, 4); fill(oval(j[0], j[1], 11, 10), mix(c(0xd8a848), NIGHT, .5)); for (int i = -3; i <= 3; i++) stroke(new double[][]{{j[0], j[1] + 8}, {j[0] + i * 2.6, j[1] - 1}, {j[0] + i * 3.2, j[1] - 9 + Math.abs(i) * 1.4}}, 4, .7, mix(c(0xf0cc70), NIGHT, i < 0 ? .3 : .02));
  }
  void specs() {
    for (int s = -1; s <= 1; s += 2) { double[] q = P(27 * s, 0, 12); double k = 19 * (s > 0 ? .94 : 1); Shape l = oval(q[0], q[1], k, 18); fill(l, a(c(0x7ff0e4), .13)); soft(l, shape(q[0] - 12, q[1] + 10, q[0] + 2, q[1] - 16, q[0] + 9, q[1] - 14, q[0] - 5, q[1] + 14), Color.WHITE, .24, 1); g.setStroke(new BasicStroke(2.6f)); g.setPaint(c(0x4a3818)); g.draw(l); g.setStroke(new BasicStroke(1.4f)); g.setPaint(s < 0 ? c(0x9a8040) : c(0xf0d080)); g.draw(l); }
    double[][] br = face(16, -10, -4, 0, -8, 10, -4); stroke(br, 3, .5, c(0xb89448)); double[][] arm = {P(-46, -2, 10), P(-60, -4, -30), P(-64, -2, -60)}; stroke(arm, 2.4, .5, c(0x8a7038));
  }
  void crown() {
    // It is hollow: a ring that was never closed.
    double[][] p = head(-74, -62, -50, -82, -18, -92, 16, -92, 50, -82, 74, -64); fill(stripe(head(-70, -70, -30, -100, 20, -104, 66, -78), 5), c(0x4a3410)); double[] hgt = {20, 30, 40, 46, 36, 24};
    for (int i = 0; i < 6; i++) { if (i == 4) continue; double t = .06 + i * .178; double[] o = on(p, t); double x = o[0], y = o[1], up = hgt[i]; Path2D sp = new Path2D.Double(); sp.moveTo(x - 8, y); sp.quadTo(x - 3, y - up * .5, x + (i - 2.5) * 2, y - up); sp.quadTo(x + 4, y - up * .5, x + 8, y); sp.closePath(); fill(sp, across(x - 8, 0, mix(c(0xb88828), NIGHT, .4 - i * .04), x + 8, 0, mix(c(0xf8dc88), NIGHT, .3 - i * .05))); soft(sp, stripe(new double[][]{{x + 1, y}, {x + 1.5, y - up * .5}, {x + (i - 2.5) * 2, y - up}}, 1.4), c(0xfff8e0), .8, .6); fill(oval(x + (i - 2.5) * 2, y - up, 2.8, 2.8), mix(c(0xfff0b8), NIGHT, .25 - i * .04)); }
    band(p, 8, c(0xe0b040)); for (int i = 0; i < 5; i++) { double[] o = on(p, .1 + i * .2); jewel(o[0], o[1], 2.6, i % 2 == 0 ? c(0x8a50e0) : c(0xe05a3a)); }
  }

  // ------------------------------------------------------------ putting them together
  static Who who(int n) {
    Who w = new Who();
    switch (n) {
      case 0: w.skin = c(0xd9a27c); w.hair = c(0x8c4426); w.iris = c(0x7a9a6a); w.cloth = c(0xb2502a); w.back = c(0x7a3418); w.yaw = .32; w.tilt = -.03; w.jaw = .92; w.chin = .95; w.age = .3; w.lips = .95; w.brow = .9; w.browTilt = 1; w.lash = .7; w.cheek = .7; break;
      case 1: w.skin = c(0xc08a64); w.hair = c(0xd8d6d2); w.iris = c(0x4a8ab0); w.cloth = c(0x23507e); w.back = c(0x1c4468); w.yaw = .26; w.jaw = 1.12; w.wide = 1.04; w.nose = 1.2; w.noseLong = 1.06; w.age = .85; w.brow = 1.5; w.lash = .1; w.rouge = .9; w.lips = .8; w.neck = 1.15; w.eye = .9; break;
      case 2: w.skin = c(0xc79a7c); w.hair = c(0xb0aeb0); w.iris = c(0x8a7a5a); w.cloth = c(0x50546c); w.back = c(0x3a4058); w.yaw = .3; w.tilt = .02; w.jaw = 1.14; w.wide = 1.06; w.age = .95; w.nose = 1.12; w.lips = .85; w.brow = 1.15; w.lash = .25; w.eye = .92; w.neck = 1.2; w.rouge = .6; break;
      case 3: w.skin = c(0xe6d6da); w.hair = c(0xdcd4ea); w.iris = c(0xa868e0); w.cloth = c(0x6a4c94); w.back = c(0x46306a); w.yaw = .2; w.tilt = .05; w.jaw = .84; w.chin = .86; w.long_ = 1.02; w.nose = .86; w.lips = .9; w.brow = .6; w.browTilt = 3; w.lash = 1; w.eye = 1.1; w.cheek = 1; w.rouge = .1; w.neck = .88; break;
      case 4: w.skin = c(0x7e4c32); w.hair = c(0x2a1c18); w.iris = c(0x8a5a2c); w.cloth = c(0x3f8a4c); w.back = c(0x2c5a36); w.yaw = .36; w.tilt = -.05; w.jaw = .94; w.lips = 1.3; w.nose = 1.14; w.brow = .95; w.browTilt = 2; w.lash = .9; w.eye = 1.06; w.rouge = .2; break;
      case 5: w.skin = c(0xa8714c); w.hair = c(0x8a8680); w.iris = c(0x3f9a90); w.cloth = c(0x23807c); w.back = c(0x1c5a5c); w.yaw = .24; w.jaw = .94; w.long_ = 1.05; w.wide = .97; w.nose = 1.08; w.noseLong = 1.12; w.age = .7; w.brow = 1.1; w.lash = .1; w.lips = .85; w.eye = .92; w.rouge = .3; break;
      case 6: w.skin = c(0xc98e68); w.hair = c(0x5a2618); w.iris = c(0x8a7a3a); w.cloth = c(0x96222c); w.back = c(0x701c22); w.yaw = .34; w.tilt = .03; w.jaw = 1.16; w.wide = 1.06; w.nose = 1.18; w.age = .4; w.brow = 1.7; w.browTilt = -1; w.lash = .1; w.neck = 1.3; w.rouge = .5; w.eye = .9; break;
      default: w.skin = c(0xdcb08c); w.hair = c(0x2c2036); w.iris = c(0x6a58b0); w.cloth = c(0xb08a30); w.back = c(0x5a4420); w.yaw = .28; w.tilt = .02; w.jaw = .9; w.chin = .95; w.nose = .95; w.brow = .95; w.browTilt = 1; w.lash = .75; w.lips = 1.05; w.eye = 1.06; w.rouge = .4;
    }
    return w;
  }
  /** One of them, without what is behind them. */
  BufferedImage figure(int n, double open, double gaze, double glad, double speak) {
    w = who(n); openL = open; openR = open; this.gaze = gaze; this.glad = glad; this.speak = speak;
    start(); r = new Random(n); outline();
    behind(n); neck(); body(n);
    if (w.yaw < 1) ear(-1); if (w.yaw < .3) ear(1);
    r = new Random(60 + n); skin();
    r = new Random(61 + n); pores();
    eye(-1); eye(1); r = new Random(70 + n); mouth();
    rim(faceShape, .3);
    collar(n);
    before(n);
    g.dispose();
    BufferedImage o = painted(img);
    return shrink(o);
  }
  /** Skin is not all of one color. */
  void pores() {
    Shape clip = g.getClip(); g.clip(faceShape); Rectangle b = faceShape.getBounds();
    for (int i = 0; i < 900; i++) { double x = b.x + r.nextDouble() * b.width, y = b.y + r.nextDouble() * b.height, s = .4 + r.nextDouble() * 1.1; g.setPaint(a(r.nextInt(3) == 0 ? lit(.5) : r.nextBoolean() ? c(0xb04a38) : shade(.7), .05)); g.fill(oval(x, y, s * 1.6, s)); }
    g.setClip(clip);
  }
  /** As a brush would leave it: small patches of one color, with edges kept. */
  static BufferedImage painted(BufferedImage m) {
    int w = m.getWidth(), h = m.getHeight(), R = 2; int[] p = ((java.awt.image.DataBufferInt) m.getRaster().getDataBuffer()).getData(); BufferedImage o = new BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB_PRE); int[] q = ((java.awt.image.DataBufferInt) o.getRaster().getDataBuffer()).getData();
    IntStream.range(0, h).parallel().forEach(y -> { for (int x = 0; x < w; x++) {
      double best = 1e18; int pick = p[y * w + x];
      for (int s = 0; s < 4; s++) {
        int x0 = s % 2 == 0 ? x - R : x, y0 = s < 2 ? y - R : y; double A = 0, r0 = 0, g0 = 0, b0 = 0, v = 0; int n = 0;
        for (int j = y0; j <= y0 + R; j++) for (int i = x0; i <= x0 + R; i++) { int c = p[Math.max(0, Math.min(h - 1, j)) * w + Math.max(0, Math.min(w - 1, i))]; int rr = (c >> 16) & 255, gg = (c >> 8) & 255, bb = c & 255; A += c >>> 24; r0 += rr; g0 += gg; b0 += bb; double l = rr * .3 + gg * .6 + bb * .1; v += l * l; n++; }
        double l = (r0 * .3 + g0 * .6 + b0 * .1) / n, var = v / n - l * l;
        if (var < best) { best = var; pick = ((int) (A / n) << 24) | ((int) (r0 / n) << 16) | ((int) (g0 / n) << 8) | (int) (b0 / n); }
      }
      // Half of it: what is fine stays.
      int c = p[y * w + x]; double t = .5; int out = 0; for (int k = 0; k < 4; k++) { int u = (c >>> (k * 8)) & 255, z = (pick >>> (k * 8)) & 255; out |= (int) (u + (z - u) * t) << (k * 8); } q[y * w + x] = out;
    } });
    return o;
  }
  static BufferedImage shrink(BufferedImage m) {
    BufferedImage o = new BufferedImage(W, H, BufferedImage.TYPE_INT_ARGB_PRE); int[] p = ((java.awt.image.DataBufferInt) m.getRaster().getDataBuffer()).getData(), q = ((java.awt.image.DataBufferInt) o.getRaster().getDataBuffer()).getData();
    for (int y = 0; y < H; y++) for (int x = 0; x < W; x++) { int out = 0; for (int k = 0; k < 4; k++) { int s = 0; for (int j = 0; j < SS; j++) for (int i = 0; i < SS; i++) s += (p[(y * SS + j) * W * SS + x * SS + i] >>> (k * 8)) & 255; out |= (s / (SS * SS)) << (k * 8); } q[y * W + x] = out; }
    return o;
  }
  /** Where each of them would be found, out of focus. */
  BufferedImage place(int n) {
    w = who(n); start(); r = new Random(40 + n); Color k = w.back;
    fill(ALL, new LinearGradientPaint(0, 0, W, H, new float[]{0, .5f, 1}, new Color[]{mix(k, NIGHT, .72), mix(k, NIGHT, .5), mix(k, NIGHT, .88)}));
    switch (n) {
      case 1: for (int i = 0; i < 5; i++) { double x = 10 + i * 74; soft(ALL, stripe(pairs(x, -20, x + 4, 300), 6), mix(k, NIGHT, .9), .9, 4); soft(ALL, stripe(pairs(x - 40, 60 + i * 14, x + 50, 50 + i * 12), 4), mix(k, NIGHT, .88), .8, 4); } soft(ALL, shape(0, 300, 90, 284, 180, 300, 330, 280, 330, 410, -10, 410), mix(c(0x3f8fd0), NIGHT, .7), .7, 12); break;
      case 2: for (int i = 0; i < 8; i++) { double x = i * 46 - 10, top = 40 + r.nextDouble() * 130; soft(ALL, shape(x, top + 40, x + 24, top, x + 52, top + 50, x + 60, 410, x - 10, 410), mix(c(0x5a6078), NIGHT, .55 + r.nextDouble() * .3), .8, 6); } break;
      case 3: for (int i = 0; i < 9; i++) { double x = r.nextDouble() * W; soft(ALL, shape(x, -20, x + 30, -20, x + 18 + r.nextDouble() * 20, 180 + r.nextDouble() * 160, x + 4, 120), mix(c(0xc9b3e6), NIGHT, .45), .28, 12); } break;
      case 4: for (int i = 0; i < 7; i++) { double x = i * 52 + r.nextDouble() * 20 - 10; soft(ALL, stripe(pairs(x, 410, x + 6, 200, x - 8 + r.nextDouble() * 30, -20), 10 + r.nextDouble() * 12), mix(k, NIGHT, .85), .9, 6); } break;
      case 5: for (int i = 0; i < 5; i++) for (int j = 0; j < 6; j++) { double x = i * 70 - 8, y = j * 70 - 14; Path2D d = shape(x + 34, y, x + 62, y + 34, x + 34, y + 68, x + 6, y + 34); soft(ALL, d, mix(c(0x58c9c0), j + i > 5 ? LAMP : NIGHT, .5 + r.nextDouble() * .3), .34, 5); } break;
      case 6: for (int i = 0; i < 6; i++) { double x = i * 64 - 6; soft(ALL, stripe(pairs(x, 410, x + 10, -10), 4), NIGHT, .9, 3); soft(ALL, shape(x + 12, 10 + i * 8, x + 56, 22 + i * 8, x + 46, 70 + i * 8, x + 54, 120 + i * 8, x + 12, 112 + i * 8), c(0xa02830), .5, 6); } break;
      case 7: for (int i = 0; i < 4; i++) { double x = 20 + i * 92; soft(ALL, shape(x - 24, 410, x - 24, 120, x, 60, x + 24, 120, x + 24, 410), mix(c(0xe0b94a), NIGHT, .55), .55, 8); } break;
      default: for (int i = 0; i < 4; i++) { double x = 10 + i * 92; soft(ALL, shape(x - 30, 410, x - 24, 150 + i * 12, x, 130 + i * 12, x + 24, 150 + i * 12, x + 30, 410), mix(k, NIGHT, .86), .9, 7); } soft(ALL, shape(0, 330, 120, 310, 330, 340, 330, 410, -10, 410), c(0xd05a20), .35, 24);
    }
    fill(ALL, glow(286, 120, 250, a(c(0xffa648), .46))); fill(ALL, glow(30, 250, 190, a(c(0x5a78c8), .2)));
    for (int i = 0; i < 26; i++) { double x = r.nextDouble() * W, y = r.nextDouble() * H * .8, s = 4 + r.nextDouble() * 16; fill(oval(x, y, s, s), a(LAMP, .02 + r.nextDouble() * .07)); g.setStroke(new BasicStroke(1)); g.setPaint(a(LAMP, .06)); g.draw(oval(x, y, s, s)); }
    fill(ALL, new RadialGradientPaint(new Point2D.Double(180, 170), 300, new float[]{.35f, 1}, new Color[]{a(Color.BLACK, 0), a(Color.BLACK, .82)}));
    g.dispose(); return shrink(painted(img));
  }
  /** A part of a picture, that fades at its edges. */
  static BufferedImage part(BufferedImage m, int[] box) {
    BufferedImage o = new BufferedImage(box[2], box[3], BufferedImage.TYPE_INT_ARGB); int fade = 10;
    for (int y = 0; y < box[3]; y++) for (int x = 0; x < box[2]; x++) { int v = m.getRGB(box[0] + x, box[1] + y); double e = Math.min(1, Math.min(Math.min(x, box[2] - 1 - x), Math.min(y, box[3] - 1 - y)) / (double) fade); o.setRGB(x, y, ((int) ((v >>> 24) * e) << 24) | (v & 0xffffff)); }
    return o;
  }
  static void save(BufferedImage m, File f) throws Exception { BufferedImage o = new BufferedImage(m.getWidth(), m.getHeight(), BufferedImage.TYPE_INT_ARGB); o.createGraphics().drawImage(m, 0, 0, null); ImageIO.write(o, "png", f); }

  /** Moods and what they do, as names of pictures: see `view/Portrait.scala`. */
  static void draw(File out, java.util.Set<String> names) throws Exception {
    for (int n = 0; n < 8; n++) {
      final int i = n; java.util.Map<String, BufferedImage> made = new java.util.concurrent.ConcurrentHashMap<>();
      String[] id = {"", "half", "shut", "aside", "glad", "gladshut", "stern", "sternshut", "say", "sayo", "gladsay", "sternsay"};
      double[][] how = {{1, 0, 0, 0}, {.5, 0, 0, 0}, {0, 0, 0, 0}, {1, -1, 0, 0}, {.94, 0, 1, 0}, {0, 0, 1, 0}, {.96, 0, -1, 0}, {0, 0, -1, 0}, {1, 0, 0, .55}, {1, 0, 0, 1}, {1, 0, 1, .7}, {1, 0, -1, .7}};
      IntStream.range(0, id.length).parallel().forEach(j -> made.put(id[j], new Portraits().figure(i, how[j][0], how[j][1], how[j][2], how[j][3])));
      save(made.get(""), new File(out, "leader" + i + ".png")); names.add("leader" + i);
      BufferedImage back = new Portraits().place(i); BufferedImage small = new BufferedImage(W / 2, H / 2, BufferedImage.TYPE_INT_ARGB); Graphics2D q = small.createGraphics(); q.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BILINEAR); q.drawImage(back, 0, 0, W / 2, H / 2, null); save(small, new File(out, "leader" + i + "_place.png")); names.add("leader" + i + "_place");
      for (String s : new String[]{"half", "shut", "aside", "glad", "gladshut", "stern", "sternshut"}) { save(part(made.get(s), EYES), new File(out, "leader" + i + "_e_" + s + ".png")); names.add("leader" + i + "_e_" + s); }
      for (String s : new String[]{"glad", "stern", "say", "sayo", "gladsay", "sternsay"}) { save(part(made.get(s), MOUTH), new File(out, "leader" + i + "_m_" + s + ".png")); names.add("leader" + i + "_m_" + s); }
    }
  }
  /** Draws one sheet of some of them, to look at: `java Portraits.java out.png 0 1 2`. */
  public static void main(String[] args) throws Exception {
    BufferedImage o = new BufferedImage(W * (args.length - 1), H, BufferedImage.TYPE_INT_ARGB); Graphics2D q = o.createGraphics();
    double[] how = {1, 0, 0, 0};
    for (int i = 1; i < args.length; i++) { String[] v = args[i].split(":"); int n = Integer.parseInt(v[0]); for (int k = 1; k < v.length; k++) how[k - 1] = Double.parseDouble(v[k]); q.drawImage(new Portraits().place(n), W * (i - 1), 0, null); q.drawImage(new Portraits().figure(n, how[0], how[1], how[2], how[3]), W * (i - 1), 0, null); }
    ImageIO.write(o, "png", new File(args[0]));
  }
}
