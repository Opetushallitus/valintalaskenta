package fi.vm.sade.valintalaskenta.logging;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import ch.qos.logback.classic.LoggerContext;
import ch.qos.logback.classic.joran.JoranConfigurator;
import ch.qos.logback.core.status.Status;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.io.ByteArrayInputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.slf4j.Logger;
import org.slf4j.MDC;

/**
 * Varmistaa, että palvelun asennettava lokituskonfiguraatio
 * (oph-configuration/logback.xml.template) latautuu ilman virheitä ja että sovellusloki
 * kirjoitetaan JSON-muodossa, yksi olio per rivi.
 */
class LogbackConfigurationTest {

  private static final ObjectMapper mapper = new ObjectMapper();

  /** Konfiguraatiopohja on projektin juuressa; testit ajetaan moduulin hakemistossa. */
  private static final Path TEMPLATE =
      Path.of("..", "src", "main", "resources", "oph-configuration", "logback.xml.template");

  /**
   * Konfiguraatio sellaisena kuin se asennetaan: Jinja-pohjan raw-merkinnät poistettuna.
   * Lokihakemistoksi vaihdetaan testin väliaikaishakemisto.
   */
  private static String renderTemplate(Path logDir) throws Exception {
    assertTrue(Files.exists(TEMPLATE), "logback.xml.template ei löytynyt: " + TEMPLATE);
    String rendered =
        Files.readString(TEMPLATE)
            .replace("{% raw %}", "")
            .replace("{% endraw %}", "")
            .replace("${user.home}/logs", logDir.toString());
    assertFalse(
        rendered.contains("{%") || rendered.contains("{{"),
        "Pohjassa on Jinja-lausekkeita, joita testi ei käsittele");
    return rendered;
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> parse(String line) {
    try {
      return mapper.readValue(line, Map.class);
    } catch (JsonProcessingException e) {
      throw new AssertionError("Lokirivi ei ole JSONia: " + line, e);
    }
  }

  @Test
  void applicationLogIsWrittenAsJsonLines(@TempDir Path logDir) throws Exception {
    LoggerContext context = new LoggerContext();
    // Sama lokituskonteksti (MDC) kuin sovelluksen käyttämällä SLF4J:llä.
    context.setMDCAdapter(MDC.getMDCAdapter());
    try {
      JoranConfigurator configurator = new JoranConfigurator();
      configurator.setContext(context);
      configurator.doConfigure(
          new ByteArrayInputStream(renderTemplate(logDir).getBytes(StandardCharsets.UTF_8)));
      List<String> errors =
          context.getStatusManager().getCopyOfStatusList().stream()
              .filter(status -> status.getLevel() == Status.ERROR)
              .map(status -> status.getMessage() + " " + status.getThrowable())
              .toList();
      assertTrue(errors.isEmpty(), "Logback-konfiguraatiossa virheitä: " + errors);

      Logger logger =
          context.getLogger("fi.vm.sade.valintalaskenta.laskenta.service.ValintalaskentaService");
      MDC.put("avain", "arvo");
      try {
        logger.info("Aloitetaan laskenta");
      } finally {
        MDC.remove("avain");
      }
      logger.error(
          "Tapahtui virhe", new IllegalStateException("boom", new RuntimeException("juurisyy")));
      context.getLogger("fi.vm.sade.valinta.sharedutils.AuditLogger").info("{\"audit\":true}");
    } finally {
      // Sulkee lokitiedostot.
      context.stop();
    }

    List<String> lines =
        Files.readAllLines(logDir.resolve("oph-valintalaskenta-laskenta-service.log"));
    assertEquals(2, lines.size(), "Sovelluslokin rivit: " + lines);

    Map<String, Object> info = parse(lines.get(0));
    String time = (String) info.get("time");
    assertTrue(
        time.matches("\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}\\.\\d{3}Z"), "time: " + time);
    assertEquals("INFO", info.get("level"));
    assertEquals(
        "fi.vm.sade.valintalaskenta.laskenta.service.ValintalaskentaService", info.get("logger"));
    assertEquals(Thread.currentThread().getName(), info.get("thread"));
    assertEquals("Aloitetaan laskenta", info.get("message"));
    // Lokituskontekstin kentät kirjoitetaan juuritasolle.
    assertEquals("arvo", info.get("avain"));
    assertFalse(info.containsKey("stack_trace"), "stack_trace ei saa olla mukana ilman poikkeusta");

    Map<String, Object> error = parse(lines.get(1));
    assertEquals("ERROR", error.get("level"));
    assertEquals("Tapahtui virhe", error.get("message"));
    assertFalse(error.containsKey("avain"));
    @SuppressWarnings("unchecked")
    List<String> stackTrace = (List<String>) error.get("stack_trace");
    assertEquals("java.lang.RuntimeException: juurisyy", stackTrace.get(0));
    assertTrue(
        stackTrace.contains("Wrapped by: java.lang.IllegalStateException: boom"),
        "Käärivää poikkeusta ei löytynyt: " + stackTrace);

    // Audit-lokin muoto ei muutu: rivi on viesti sellaisenaan.
    assertEquals(
        List.of("{\"audit\":true}"),
        Files.readAllLines(logDir.resolve("auditlog_valintalaskenta-laskenta-service.log")));
  }
}
