package fi.vm.sade.valintalaskenta.ovara.ajastus;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.slf4j.MDC;
import org.springframework.boot.Banner;
import org.springframework.boot.CommandLineRunner;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.WebApplicationType;
import org.springframework.boot.autoconfigure.SpringBootApplication;

@SpringBootApplication(
    scanBasePackages = {
      "fi.vm.sade.valintalaskenta.ovara.ajastus",
      "fi.vm.sade.valintalaskenta.tulos.ovara",
      "fi.vm.sade.valintalaskenta.tulos.dao",
      "fi.vm.sade.valintalaskenta.tulos.dao.impl",
      "fi.vm.sade.valintalaskenta.tulos.dao.repository",
      "fi.vm.sade.valintalaskenta.tulos.service.impl",
      "fi.vm.sade.valintalaskenta.tulos.mapping",
      "fi.vm.sade.valintalaskenta.tulos.logging"
    })
public class OvaraApp implements CommandLineRunner {
  private static final Logger logger = LoggerFactory.getLogger(OvaraApp.class.getName());

  /**
   * Lokituskontekstin kenttä ja arvo, joilla onnistuneen ajon valmistumisrivi tunnistetaan
   * CloudWatchin lokimetriikassa (cloud-base: ovara-metrics-stack).
   */
  static final String LOG_METRICS_OPERATION_KEY = "logMetricsOperation";

  static final String LOG_METRICS_OPERATION = "OVARASIIRTOTIEDOSTOT";

  final SiirtotiedostoAjastusService siirtotiedostoAjastusService;

  public OvaraApp(SiirtotiedostoAjastusService siirtotiedostoAjastusService) {
    this.siirtotiedostoAjastusService = siirtotiedostoAjastusService;
  }

  public static void main(String[] args) {
    logger.info("Hello, ovara world!");
    try {
      SpringApplication application = new SpringApplication(OvaraApp.class);
      application.setWebApplicationType(WebApplicationType.NONE);
      // Lokit kirjoitetaan stdoutiin JSON-muodossa (logback.xml), joten tekstimuotoinen banneri
      // jätetään pois.
      application.setBannerMode(Banner.Mode.OFF);
      application.run(args);
      System.exit(0);

    } catch (Throwable t) {
      // Myös Error-tyyppiset virheet (esim. muistin loppuminen) lokitetaan, jottei JVM tulosta
      // niitä stderriin tekstimuodossa.
      logger.error("Virhe: ", t);
      System.exit(1);
    }
  }

  @Override
  public void run(String... args) throws Exception {
    logger.info("Running!");
    boolean onnistui = siirtotiedostoAjastusService.createNextSiirtotiedosto();
    if (onnistui) {
      logOperationCompleted(logger);
    }
    logger.info("Done running!");
  }

  /**
   * Lokittaa onnistuneen ajon valmistumisrivin. Rivin lokituskontekstissa on kenttä
   * logMetricsOperation, jonka perusteella CloudWatchin lokimetriikka laskee valmistuneet ajot.
   */
  static void logOperationCompleted(Logger log) {
    try (MDC.MDCCloseable ignored =
        MDC.putCloseable(LOG_METRICS_OPERATION_KEY, LOG_METRICS_OPERATION)) {
      log.info("Operaatio {} valmis", LOG_METRICS_OPERATION);
    }
  }
}
