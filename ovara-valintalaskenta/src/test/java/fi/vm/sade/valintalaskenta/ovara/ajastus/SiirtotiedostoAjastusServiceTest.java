package fi.vm.sade.valintalaskenta.ovara.ajastus;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.lenient;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import fi.vm.sade.valintalaskenta.domain.dto.siirtotiedosto.SiirtotiedostoResult;
import fi.vm.sade.valintalaskenta.ovara.ajastus.repository.SiirtotiedostoProsessiRepository;
import fi.vm.sade.valintalaskenta.tulos.service.impl.SiirtotiedostoServiceImpl;
import java.sql.Timestamp;
import java.util.List;
import java.util.UUID;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

/** Ajon tulos ratkaisee, lokittaako OvaraApp valmistumisrivin. */
@ExtendWith(MockitoExtension.class)
class SiirtotiedostoAjastusServiceTest {

  private static final SiirtotiedostoResult ONNISTUNUT = new SiirtotiedostoResult(List.of(), 0);
  private static final SiirtotiedostoResult EPAONNISTUNUT =
      new SiirtotiedostoResult(List.of(), 0, false);

  @Mock private SiirtotiedostoProsessiRepository siirtotiedostoProsessiRepository;
  @Mock private SiirtotiedostoServiceImpl siirtotiedostoService;

  private SiirtotiedostoAjastusService service;

  @BeforeEach
  void setUp() {
    service =
        new SiirtotiedostoAjastusService(siirtotiedostoProsessiRepository, siirtotiedostoService);
    long now = System.currentTimeMillis();
    when(siirtotiedostoProsessiRepository.findLatestSuccessful())
        .thenReturn(
            new SiirtotiedostoProsessi(
                UUID.randomUUID(),
                new Timestamp(now - 7_200_000),
                new Timestamp(now - 3_600_000),
                new Timestamp(now - 3_600_000),
                new Timestamp(now - 3_500_000),
                null,
                true,
                ""));
    when(siirtotiedostoProsessiRepository.save(any()))
        .thenAnswer(invocation -> invocation.getArgument(0));
    lenient()
        .when(siirtotiedostoService.createSiirtotiedostotForValintakoeOsallistumiset(any(), any()))
        .thenReturn(ONNISTUNUT);
    lenient()
        .when(siirtotiedostoService.createSiirtotiedostotForValintalaskennanTulokset(any(), any()))
        .thenReturn(ONNISTUNUT);
    lenient()
        .when(siirtotiedostoService.createSiirtotiedostotForValintapisteet(any(), any()))
        .thenReturn(ONNISTUNUT);
  }

  private SiirtotiedostoProsessi lastSavedProcess() {
    ArgumentCaptor<SiirtotiedostoProsessi> captor =
        ArgumentCaptor.forClass(SiirtotiedostoProsessi.class);
    verify(siirtotiedostoProsessiRepository, times(2)).save(captor.capture());
    return captor.getValue();
  }

  @Test
  void returnsTrueWhenAllSiirtotiedostotWereCreated() {
    assertTrue(service.createNextSiirtotiedosto());

    assertEquals(Boolean.TRUE, lastSavedProcess().getSuccess());
  }

  @Test
  void returnsFalseWhenOneOfTheSiirtotiedostotFailed() {
    when(siirtotiedostoService.createSiirtotiedostotForValintapisteet(any(), any()))
        .thenReturn(EPAONNISTUNUT);

    assertFalse(service.createNextSiirtotiedosto());

    assertEquals(Boolean.FALSE, lastSavedProcess().getSuccess());
  }

  @Test
  void returnsFalseWhenCreatingSiirtotiedostotThrows() {
    when(siirtotiedostoService.createSiirtotiedostotForValintalaskennanTulokset(any(), any()))
        .thenThrow(new RuntimeException("S3 ei vastaa"));

    assertFalse(service.createNextSiirtotiedosto());

    SiirtotiedostoProsessi saved = lastSavedProcess();
    assertEquals(Boolean.FALSE, saved.getSuccess());
    assertEquals("S3 ei vastaa", saved.getErrorMessage());
  }
}
