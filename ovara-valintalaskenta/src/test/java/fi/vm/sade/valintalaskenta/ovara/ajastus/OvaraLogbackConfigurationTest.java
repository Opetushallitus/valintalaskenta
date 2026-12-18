package fi.vm.sade.valintalaskenta.ovara.ajastus;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.LoggerContext;
import ch.qos.logback.classic.joran.JoranConfigurator;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.classic.spi.LoggingEvent;
import ch.qos.logback.core.Appender;
import ch.qos.logback.core.AppenderBase;
import ch.qos.logback.core.OutputStreamAppender;
import ch.qos.logback.core.encoder.Encoder;
import ch.qos.logback.core.joran.spi.JoranException;
import ch.qos.logback.core.status.Status;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.slf4j.MDC;

/**
 * Varmistaa, että ovara-eräajon logback.xml latautuu ilman virheitä ja että lokirivit kirjoitetaan
 * JSON-muodossa kentillä, joita cloud-basen lokimetriikat (ovara-metrics-stack) käyttävät.
 */
class OvaraLogbackConfigurationTest {

  private static final ObjectMapper mapper = new ObjectMapper();

  private LoggerContext context;
  private Logger logger;

  @BeforeEach
  void loadConfiguration() throws JoranException {
    context = new LoggerContext();
    // Sama lokituskonteksti (MDC) kuin sovelluksen käyttämällä SLF4J:llä.
    context.setMDCAdapter(MDC.getMDCAdapter());
    JoranConfigurator configurator = new JoranConfigurator();
    configurator.setContext(context);
    URL configUrl = getClass().getClassLoader().getResource("logback.xml");
    assertNotNull(configUrl, "logback.xml ei löytynyt classpathilta");
    configurator.doConfigure(configUrl);
    logger = context.getLogger(OvaraApp.class);
  }

  @AfterEach
  void stopContext() {
    context.stop();
  }

  @SuppressWarnings("unchecked")
  private Encoder<ILoggingEvent> encoder() {
    Appender<ILoggingEvent> appender =
        context.getLogger(org.slf4j.Logger.ROOT_LOGGER_NAME).getAppender("JSON");
    assertNotNull(appender, "JSON-appenderia ei ole liitetty root-loggeriin");
    return ((OutputStreamAppender<ILoggingEvent>) appender).getEncoder();
  }

  private String encode(ILoggingEvent event) {
    String line = new String(encoder().encode(event), StandardCharsets.UTF_8);
    assertTrue(line.endsWith("\n"), "Lokirivin pitää päättyä rivinvaihtoon");
    assertEquals(1, line.split("\n").length, "Lokitapahtuman pitää olla yhdellä rivillä: " + line);
    return line;
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> parse(String line) {
    try {
      return mapper.readValue(line, Map.class);
    } catch (JsonProcessingException e) {
      throw new AssertionError("Lokirivi ei ole JSONia: " + line, e);
    }
  }

  private LoggingEvent event(Level level, String message, Throwable throwable) {
    return new LoggingEvent(getClass().getName(), logger, level, message, throwable, null);
  }

  /** Poikkeus, jonka stack trace on varmasti syvä: luodaan rekursion pohjalla. */
  private static RuntimeException deepException(int depth, String message, Throwable cause) {
    if (depth == 0) {
      return new RuntimeException(message, cause);
    }
    RuntimeException exception = deepException(depth - 1, message, cause);
    // Viittaus paluuarvoon kutsun jälkeen, jottei kutsu ole häntärekursiivinen.
    return exception.getMessage() == null ? null : exception;
  }

  @SuppressWarnings("unchecked")
  private static List<String> stackTrace(Map<String, Object> json) {
    return (List<String>) json.get("stack_trace");
  }

  @Test
  void configurationLoadsWithoutErrors() {
    List<String> errors =
        context.getStatusManager().getCopyOfStatusList().stream()
            .filter(status -> status.getLevel() == Status.ERROR)
            .map(status -> status.getMessage() + " " + status.getThrowable())
            .collect(Collectors.toList());

    assertTrue(errors.isEmpty(), "Logback-konfiguraatiossa virheitä: " + errors);
  }

  @Test
  void logLineIsJsonWithTheSharedFields() {
    LoggingEvent event = event(Level.INFO, "Running!", null);
    event.setMDCPropertyMap(Map.of("avain", "arvo"));

    Map<String, Object> json = parse(encode(event));

    String time = (String) json.get("time");
    assertTrue(
        time.matches("\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}\\.\\d{3}Z"), "time: " + time);
    assertEquals("INFO", json.get("level"));
    assertEquals("fi.vm.sade.valintalaskenta.ovara.ajastus.OvaraApp", json.get("logger"));
    assertEquals(Thread.currentThread().getName(), json.get("thread"));
    assertEquals("Running!", json.get("message"));
    // Lokituskontekstin kentät kirjoitetaan juuritasolle.
    assertEquals("arvo", json.get("avain"));
    assertFalse(json.containsKey("stack_trace"), "stack_trace ei saa olla mukana ilman poikkeusta");
  }

  @Test
  void exceptionIsWrittenAsAnArrayOfLinesRootCauseFirst() {
    Throwable exception = new IllegalStateException("boom", new RuntimeException("juurisyy"));

    Map<String, Object> json = parse(encode(event(Level.ERROR, "Virhe: ", exception)));

    // Kenttä level = ERROR on se, jonka perusteella lokimetriikka laskee virheet.
    assertEquals("ERROR", json.get("level"));
    List<String> stackTrace = stackTrace(json);
    assertEquals("java.lang.RuntimeException: juurisyy", stackTrace.get(0));
    assertTrue(
        stackTrace.contains("Wrapped by: java.lang.IllegalStateException: boom"),
        "Käärivää poikkeusta ei löytynyt: " + stackTrace);
    for (String line : stackTrace) {
      assertEquals(line.strip(), line, "Rivin alussa tai lopussa on tyhjää: [" + line + "]");
    }
  }

  @Test
  void longStackTraceIsTruncatedSoThatTheLineStaysUnder16Kilobytes() {
    // Fargate pilkkoo yli 16 kt:n rivit useaksi CloudWatch-tapahtumaksi, jolloin JSON hajoaa.
    Throwable exception =
        deepException(
            400, "uloin", deepException(400, "keskimmäinen", deepException(400, "juurisyy", null)));

    String line = encode(event(Level.ERROR, "Virhe: ", exception));

    int bytes = line.getBytes(StandardCharsets.UTF_8).length;
    assertTrue(bytes < 16 * 1024, "Lokirivi on " + bytes + " tavua, pitäisi olla alle 16 kt");
    // Katkaistunkin rivin pitää olla ehjää JSONia ja juurisyyn pitää säilyä.
    assertEquals("java.lang.RuntimeException: juurisyy", stackTrace(parse(line)).get(0));
  }

  @Test
  void completionLineHasTheLogMetricsOperationField() {
    List<String> lines = new ArrayList<>();
    Encoder<ILoggingEvent> encoder = encoder();
    AppenderBase<ILoggingEvent> capturingAppender =
        new AppenderBase<>() {
          @Override
          protected void append(ILoggingEvent event) {
            lines.add(new String(encoder.encode(event), StandardCharsets.UTF_8));
          }
        };
    capturingAppender.setContext(context);
    capturingAppender.start();
    logger.addAppender(capturingAppender);

    OvaraApp.logOperationCompleted(logger);

    assertEquals(1, lines.size());
    Map<String, Object> json = parse(lines.get(0));
    assertEquals("INFO", json.get("level"));
    assertEquals("Operaatio OVARASIIRTOTIEDOSTOT valmis", json.get("message"));
    // Juuritason kenttä, jonka perusteella lokimetriikka laskee valmistuneet ajot.
    assertEquals("OVARASIIRTOTIEDOSTOT", json.get("logMetricsOperation"));
    // Kenttä ei jää lokituskontekstiin valmistumisrivin jälkeen.
    assertNull(MDC.get(OvaraApp.LOG_METRICS_OPERATION_KEY));
  }
}
