import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.GradientPaint;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.Path2D;
import java.awt.geom.RoundRectangle2D;
import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.imageio.ImageIO;

public final class AppIconGenerator {
  private static final List<Integer> RESOURCE_SIZES = List.of(16, 20, 24, 32, 40, 48, 64, 128, 256, 512);
  private static final List<Integer> PACKAGING_SIZES = List.of(16, 20, 24, 32, 40, 48, 64, 128, 256, 512, 1024);

  public static void main(String[] args) throws Exception {
    if (args.length != 1) {
      throw new IllegalArgumentException("Usage: AppIconGenerator <repo-root>");
    }

    Path root = Path.of(args[0]);
    Path source = root.resolve("packaging/icons/source/sc4-menu-builder-source.png");
    Path resourceDir = root.resolve("src/main/resources/ch/jevans/sc4menu/app-icons");
    Path packagingDir = root.resolve("packaging/icons");
    Path packagingPngDir = packagingDir.resolve("png");

    if (!Files.isRegularFile(source)) {
      throw new IllegalStateException("Missing source icon: " + source);
    }

    BufferedImage sourceImage = ImageIO.read(source.toFile());
    if (sourceImage == null) {
      throw new IllegalStateException("Source icon is not a readable image: " + source);
    }

    Files.createDirectories(resourceDir);
    Files.createDirectories(packagingPngDir);

    Map<Integer, byte[]> pngs = new LinkedHashMap<>();
    for (int size : PACKAGING_SIZES) {
      byte[] png = pngBytes(iconImage(sourceImage, size));
      pngs.put(size, png);
      Files.write(packagingPngDir.resolve("sc4-menu-builder-" + size + ".png"), png);
      if (RESOURCE_SIZES.contains(size)) {
        Files.write(resourceDir.resolve("sc4-menu-builder-" + size + ".png"), png);
      }
    }

    Files.write(packagingDir.resolve("sc4-menu-builder.ico"), icoBytes(pngs));
    Files.write(packagingDir.resolve("sc4-menu-builder.icns"), icnsBytes(pngs));
  }

  private static BufferedImage iconImage(BufferedImage source, int size) {
    if (size <= 48) {
      return smallIcon(size);
    }
    return largeIcon(source, size);
  }

  private static BufferedImage largeIcon(BufferedImage source, int size) {
    BufferedImage image = new BufferedImage(size, size, BufferedImage.TYPE_INT_ARGB);
    Graphics2D g = image.createGraphics();
    try {
      g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
      g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY);
      g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC);
      g.setRenderingHint(RenderingHints.KEY_ALPHA_INTERPOLATION, RenderingHints.VALUE_ALPHA_INTERPOLATION_QUALITY);

      LargeIconLayout layout = LargeIconLayout.forSize(size);
      drawLargeTileBackground(g, layout);
      g.setClip(layout.tile);
      g.drawImage(
          source,
          (int) Math.round(layout.sourceX),
          (int) Math.round(layout.sourceY),
          (int) Math.round(layout.sourceSize),
          (int) Math.round(layout.sourceSize),
          null);
      g.setClip(null);
      drawLargeTileBorder(g, layout);
    } finally {
      g.dispose();
    }
    return image;
  }

  private static void drawLargeTileBackground(Graphics2D g, LargeIconLayout layout) {
    Color top = new Color(0x20192A);
    Color bottom = new Color(0x09080D);
    g.setPaint(new GradientPaint(
        (float) layout.tile.getX(),
        (float) layout.tile.getY(),
        top,
        (float) (layout.tile.getX() + layout.tile.getWidth()),
        (float) (layout.tile.getY() + layout.tile.getHeight()),
        bottom));
    g.fill(layout.tile);
  }

  private static void drawLargeTileBorder(Graphics2D g, LargeIconLayout layout) {
    double strokeWidth = Math.max(1.2, layout.size * 0.0048);
    RoundRectangle2D border = new RoundRectangle2D.Double(
        layout.tile.getX() + strokeWidth / 2.0,
        layout.tile.getY() + strokeWidth / 2.0,
        layout.tile.getWidth() - strokeWidth,
        layout.tile.getHeight() - strokeWidth,
        layout.tile.getArcWidth(),
        layout.tile.getArcHeight());

    g.setStroke(new BasicStroke((float) strokeWidth, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.setColor(new Color(0xA88BEA));
    g.draw(border);

    double highlightWidth = Math.max(0.75, layout.size * 0.0024);
    RoundRectangle2D highlight = new RoundRectangle2D.Double(
        layout.tile.getX() + strokeWidth + highlightWidth / 2.0,
        layout.tile.getY() + strokeWidth + highlightWidth / 2.0,
        layout.tile.getWidth() - 2.0 * strokeWidth - highlightWidth,
        layout.tile.getHeight() - 2.0 * strokeWidth - highlightWidth,
        layout.tile.getArcWidth() * 0.92,
        layout.tile.getArcHeight() * 0.92);
    g.setStroke(new BasicStroke((float) highlightWidth, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.setColor(new Color(0xDCCEFF));
    g.draw(highlight);
  }

  private record LargeIconLayout(
      int size,
      double sourceX,
      double sourceY,
      double sourceSize,
      RoundRectangle2D tile) {

    private static final double SOURCE_TILE_LEFT = 30.0 / 340.0;
    private static final double SOURCE_TILE_TOP = 20.0 / 340.0;
    private static final double SOURCE_TILE_RIGHT = 339.0 / 340.0;
    private static final double SOURCE_TILE_BOTTOM = 339.0 / 340.0;
    private static final double SOURCE_SCALE = 0.92;
    private static final double SOURCE_EDGE_BLEED = 1.075;

    static LargeIconLayout forSize(int size) {
      double sourceSize = size * SOURCE_SCALE;
      double sourceCenterX = (SOURCE_TILE_LEFT + SOURCE_TILE_RIGHT) / 2.0;
      double sourceCenterY = (SOURCE_TILE_TOP + SOURCE_TILE_BOTTOM) / 2.0;
      double sourceX = size / 2.0 - sourceCenterX * sourceSize;
      double sourceY = size / 2.0 - sourceCenterY * sourceSize;

      double tileX = sourceX + SOURCE_TILE_LEFT * sourceSize;
      double tileY = sourceY + SOURCE_TILE_TOP * sourceSize;
      double tileWidth = (SOURCE_TILE_RIGHT - SOURCE_TILE_LEFT) * sourceSize;
      double tileHeight = (SOURCE_TILE_BOTTOM - SOURCE_TILE_TOP) * sourceSize;
      double radius = Math.min(tileWidth, tileHeight) * 0.22;
      RoundRectangle2D tile = new RoundRectangle2D.Double(tileX, tileY, tileWidth, tileHeight, radius, radius);

      // Draw the source slightly larger so the crop's baked edge falls outside the generated tile.
      double drawSourceSize = sourceSize * SOURCE_EDGE_BLEED;
      double drawSourceX = size / 2.0 - sourceCenterX * drawSourceSize;
      double drawSourceY = size / 2.0 - sourceCenterY * drawSourceSize;
      return new LargeIconLayout(size, drawSourceX, drawSourceY, drawSourceSize, tile);
    }
  }

  private static BufferedImage smallIcon(int size) {
    BufferedImage image = new BufferedImage(size, size, BufferedImage.TYPE_INT_ARGB);
    Graphics2D g = image.createGraphics();
    try {
      g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
      g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY);
      g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC);

      double s = size / 32.0;
      drawSmallBackdrop(g, size, s);
      if (size >= 24) {
        drawSmallSideCard(g, s, true);
        drawSmallSideCard(g, s, false);
      }
      drawSmallRoad(g, s);
      if (size >= 32) {
        drawSmallMenuTree(g, s);
      }
    } finally {
      g.dispose();
    }
    return image;
  }

  private static void drawSmallBackdrop(Graphics2D g, int size, double s) {
    RoundRectangle2D tile = new RoundRectangle2D.Double(
        1.0 * s,
        1.0 * s,
        size - 2.0 * s,
        size - 2.0 * s,
        7.0 * s,
        7.0 * s);
    g.setPaint(new GradientPaint(0, 0, new Color(0x221B2B), size, size, new Color(0x08070B)));
    g.fill(tile);
    g.setColor(new Color(0x9B7AF1));
    g.setStroke(new BasicStroke((float) Math.max(1.0, 1.3 * s), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.draw(tile);
  }

  private static void drawSmallSideCard(Graphics2D g, double s, boolean left) {
    Path2D card = new Path2D.Double();
    if (left) {
      card.moveTo(4.8 * s, 8.0 * s);
      card.lineTo(12.9 * s, 6.4 * s);
      card.lineTo(14.2 * s, 18.2 * s);
      card.lineTo(6.0 * s, 20.0 * s);
    } else {
      card.moveTo(27.2 * s, 8.0 * s);
      card.lineTo(19.1 * s, 6.4 * s);
      card.lineTo(17.8 * s, 18.2 * s);
      card.lineTo(26.0 * s, 20.0 * s);
    }
    card.closePath();
    Color top = left ? new Color(0x65C65F) : new Color(0xFFB041);
    Color bottom = left ? new Color(0x2C7E3D) : new Color(0xB85C18);
    g.setPaint(new GradientPaint(0, (float) (6.0 * s), top, 0, (float) (20.0 * s), bottom));
    g.fill(card);
    g.setColor(new Color(0xD8C9FF));
    g.setStroke(new BasicStroke((float) Math.max(0.8, 1.0 * s), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.draw(card);
  }

  private static void drawSmallRoad(Graphics2D g, double s) {
    Path2D road = new Path2D.Double();
    road.moveTo(12.0 * s, 3.8 * s);
    road.lineTo(20.0 * s, 3.8 * s);
    road.lineTo(27.6 * s, 28.6 * s);
    road.lineTo(4.4 * s, 28.6 * s);
    road.closePath();

    g.setPaint(new GradientPaint(0, (float) (4.0 * s), new Color(0x6EBAFF), 0, (float) (29.0 * s), new Color(0x1B3E93)));
    g.fill(road);
    g.setColor(new Color(0xEEF6FF));
    g.setStroke(new BasicStroke((float) Math.max(1.15, 1.6 * s), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.draw(road);

    g.setColor(new Color(0xFFFFFF));
    g.setStroke(new BasicStroke((float) Math.max(1.0, 1.6 * s), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.drawLine((int) Math.round(16.0 * s), (int) Math.round(7.2 * s), (int) Math.round(16.0 * s), (int) Math.round(11.5 * s));
    if (s >= 0.75) {
      g.drawLine((int) Math.round(16.0 * s), (int) Math.round(15.0 * s), (int) Math.round(16.0 * s), (int) Math.round(20.5 * s));
    }
  }

  private static void drawSmallMenuTree(Graphics2D g, double s) {
    g.setColor(new Color(0xC69DFF));
    g.setStroke(new BasicStroke((float) Math.max(1.0, 1.35 * s), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.drawLine((int) Math.round(16 * s), (int) Math.round(24.0 * s), (int) Math.round(16 * s), (int) Math.round(28.0 * s));
    g.drawLine((int) Math.round(9.0 * s), (int) Math.round(28.0 * s), (int) Math.round(23.0 * s), (int) Math.round(28.0 * s));

    drawSmallNode(g, 6.0 * s, 26.0 * s, 6.0 * s, 4.2 * s);
    drawSmallNode(g, 13.0 * s, 26.0 * s, 6.0 * s, 4.2 * s);
    drawSmallNode(g, 20.0 * s, 26.0 * s, 6.0 * s, 4.2 * s);
  }

  private static void drawSmallNode(Graphics2D g, double x, double y, double width, double height) {
    RoundRectangle2D node = new RoundRectangle2D.Double(x, y, width, height, 2.4, 2.4);
    g.setColor(new Color(0x17131F));
    g.fill(node);
    g.setColor(new Color(0x9B7AF1));
    g.setStroke(new BasicStroke(0.9f, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
    g.draw(node);
  }

  private static byte[] pngBytes(BufferedImage image) throws IOException {
    ByteArrayOutputStream output = new ByteArrayOutputStream();
    ImageIO.write(image, "png", output);
    return output.toByteArray();
  }

  private static byte[] icoBytes(Map<Integer, byte[]> pngs) throws IOException {
    List<Integer> sizes = List.of(16, 20, 24, 32, 40, 48, 64, 128, 256);
    ByteArrayOutputStream output = new ByteArrayOutputStream();
    writeLittleShort(output, 0);
    writeLittleShort(output, 1);
    writeLittleShort(output, sizes.size());
    int offset = 6 + sizes.size() * 16;
    for (int size : sizes) {
      byte[] png = pngs.get(size);
      output.write(size >= 256 ? 0 : size);
      output.write(size >= 256 ? 0 : size);
      output.write(0);
      output.write(0);
      writeLittleShort(output, 1);
      writeLittleShort(output, 32);
      writeLittleInt(output, png.length);
      writeLittleInt(output, offset);
      offset += png.length;
    }
    for (int size : sizes) {
      output.write(pngs.get(size));
    }
    return output.toByteArray();
  }

  private static byte[] icnsBytes(Map<Integer, byte[]> pngs) throws IOException {
    Map<String, Integer> chunks = new LinkedHashMap<>();
    chunks.put("icp4", 16);
    chunks.put("icp5", 32);
    chunks.put("icp6", 64);
    chunks.put("ic07", 128);
    chunks.put("ic08", 256);
    chunks.put("ic09", 512);
    chunks.put("ic10", 1024);

    int totalLength = 8;
    for (Map.Entry<String, Integer> entry : chunks.entrySet()) {
      totalLength += 8 + pngs.get(entry.getValue()).length;
    }

    ByteArrayOutputStream output = new ByteArrayOutputStream();
    output.write("icns".getBytes(StandardCharsets.US_ASCII));
    writeBigInt(output, totalLength);
    for (Map.Entry<String, Integer> entry : chunks.entrySet()) {
      byte[] png = pngs.get(entry.getValue());
      output.write(entry.getKey().getBytes(StandardCharsets.US_ASCII));
      writeBigInt(output, 8 + png.length);
      output.write(png);
    }
    return output.toByteArray();
  }

  private static void writeLittleShort(OutputStream output, int value) throws IOException {
    output.write(ByteBuffer.allocate(2).order(ByteOrder.LITTLE_ENDIAN).putShort((short) value).array());
  }

  private static void writeLittleInt(OutputStream output, int value) throws IOException {
    output.write(ByteBuffer.allocate(4).order(ByteOrder.LITTLE_ENDIAN).putInt(value).array());
  }

  private static void writeBigInt(OutputStream output, int value) throws IOException {
    output.write(ByteBuffer.allocate(4).order(ByteOrder.BIG_ENDIAN).putInt(value).array());
  }
}
