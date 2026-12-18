package fi.vm.sade.valintalaskenta.logging;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import ch.qos.logback.classic.spi.LoggingEvent;
import ch.qos.logback.classic.spi.ThrowableProxy;
import com.fasterxml.jackson.core.JsonGenerator;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.io.IOException;
import java.io.StringWriter;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.api.Test;

class StackTraceArrayJsonProviderTest {

  private static final ObjectMapper mapper = new ObjectMapper();

  @SuppressWarnings("unchecked")
  private static Map<String, Object> render(LoggingEvent event) throws IOException {
    StackTraceArrayJsonProvider provider = new StackTraceArrayJsonProvider();
    provider.setMaxDepthPerThrowable(-1);
    provider.setMaxLength(-1);
    provider.setShortenedClassNameLength(-1);
    provider.setOmitCommonFrames(true);
    provider.setRootCauseFirst(true);
    provider.start();

    StringWriter writer = new StringWriter();
    try (JsonGenerator generator = mapper.createGenerator(writer)) {
      generator.writeStartObject();
      provider.writeTo(generator, event);
      generator.writeEndObject();
    }
    provider.stop();
    return mapper.readValue(writer.toString(), Map.class);
  }

  @Test
  void stackTraceIsWrittenAsAnArrayOfLines() throws IOException {
    LoggingEvent event = new LoggingEvent();
    event.setThrowableProxy(
        new ThrowableProxy(new IllegalStateException("boom", new RuntimeException("juurisyy"))));

    @SuppressWarnings("unchecked")
    List<String> lines = (List<String>) render(event).get("stack_trace");

    assertEquals("java.lang.RuntimeException: juurisyy", lines.get(0));
    assertTrue(lines.stream().anyMatch(line -> line.startsWith("at ")), "" + lines);
    assertTrue(lines.contains("Wrapped by: java.lang.IllegalStateException: boom"), "" + lines);
    for (String line : lines) {
      assertFalse(line.isBlank(), "Tyhjä rivi: " + lines);
      assertFalse(line.contains("\n"), "Rivi sisältää rivinvaihdon: " + line);
      assertEquals(line.strip(), line, "Rivin alussa tai lopussa on tyhjää: [" + line + "]");
    }
  }

  @Test
  void fieldIsNotWrittenWithoutAnException() throws IOException {
    assertFalse(render(new LoggingEvent()).containsKey("stack_trace"));
  }
}
