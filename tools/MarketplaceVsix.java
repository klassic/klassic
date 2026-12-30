// Keep the full-size Pico artwork in the repository. Only the copy in
// the VSIX is subject to the Marketplace limit of 1024 pixels per side.
// Run with the JDK on the Ubuntu runner. No extension code is executed.
import java.awt.RenderingHints;
import java.awt.image.BufferedImage;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.Path;
import javax.imageio.ImageIO;

class MarketplaceVsix {
    public static void main(String[] args) throws Exception {
        try (var archive = FileSystems.newFileSystem(Path.of(args[0]))) {
            var icon = archive.getPath("/extension/icon.png");
            BufferedImage source;
            try (var input = Files.newInputStream(icon)) {
                source = ImageIO.read(input);
            }
            int width = source.getWidth(), height = source.getHeight();
            int longest = Math.max(width, height);
            if (longest <= 1024) return;

            double scale = 512.0 / longest;
            int w = Math.max(1, (int) Math.round(width * scale));
            int h = Math.max(1, (int) Math.round(height * scale));
            var result = new BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB);
            var graphics = result.createGraphics();
            try {
                graphics.setRenderingHint(RenderingHints.KEY_INTERPOLATION,
                                          RenderingHints.VALUE_INTERPOLATION_BICUBIC);
                graphics.drawImage(source, 0, 0, w, h, null);
            } finally {
                graphics.dispose();
            }
            try (var output = Files.newOutputStream(icon)) {
                if (!ImageIO.write(result, "png", output)) {
                    throw new IllegalStateException("No PNG encoder available");
                }
            }
            System.out.printf("VSIX icon %dx%d -> %dx%d%n", width, height, w, h);
        }
    }
}
