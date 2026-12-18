package fi.vm.sade.valintalaskenta.logging;

import ch.qos.logback.classic.spi.ILoggingEvent;
import com.fasterxml.jackson.core.JsonGenerator;
import java.io.IOException;
import net.logstash.logback.composite.AbstractFieldJsonProvider;
import net.logstash.logback.stacktrace.ShortenedThrowableConverter;

/**
 * Lokittaa stack tracen JSON-taulukkona (yksi rivi per alkio), jotta se näkyy luettavana
 * CloudWatchissa yhden merkkijonon sijaan, joka on täynnä escapetettuja \n\t-merkkejä. Varsinaisen
 * muotoilun (juurisyy ensin, yhteisten kehysten poisjättö, pituusraja) hoitaa
 * ShortenedThrowableConverter, jonka tuloste pilkotaan riveittäin alkioiksi.
 */
public class StackTraceArrayJsonProvider extends AbstractFieldJsonProvider<ILoggingEvent> {

  private final ShortenedThrowableConverter converter = new ShortenedThrowableConverter();

  // Setterit delegoidaan, jotta logback-konfiguraatiossa voi käyttää muotoilijan asetuksia.

  public void setMaxDepthPerThrowable(int maxDepthPerThrowable) {
    converter.setMaxDepthPerThrowable(maxDepthPerThrowable);
  }

  public void setMaxLength(int maxLength) {
    converter.setMaxLength(maxLength);
  }

  public void setShortenedClassNameLength(int shortenedClassNameLength) {
    converter.setShortenedClassNameLength(shortenedClassNameLength);
  }

  public void setOmitCommonFrames(boolean omitCommonFrames) {
    converter.setOmitCommonFrames(omitCommonFrames);
  }

  public void setRootCauseFirst(boolean rootCauseFirst) {
    converter.setRootCauseFirst(rootCauseFirst);
  }

  @Override
  public void start() {
    if (getFieldName() == null) {
      setFieldName("stack_trace");
    }
    // Kiinnitetään rivinvaihto UNIX-muotoon, jotta rivitys alla on deterministinen.
    converter.setLineSeparator("UNIX");
    converter.start();
    super.start();
  }

  @Override
  public void stop() {
    converter.stop();
    super.stop();
  }

  @Override
  public void writeTo(JsonGenerator generator, ILoggingEvent event) throws IOException {
    if (event.getThrowableProxy() != null) {
      generator.writeArrayFieldStart(getFieldName());
      // Pilkotaan riveittäin ja poistetaan sisennys kunkin rivin alusta.
      for (String line : converter.convert(event).split("\n")) {
        generator.writeString(line.stripLeading());
      }
      generator.writeEndArray();
    }
  }
}
