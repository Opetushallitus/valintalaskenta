package fi.vm.sade.valintalaskenta.tulos.service;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.when;

import fi.vm.sade.valintalaskenta.domain.dto.siirtotiedosto.DeletedValintapisteSiirtotiedostoDTO;
import fi.vm.sade.valintalaskenta.domain.dto.siirtotiedosto.PistetietoSiirtotiedostoDTO;
import fi.vm.sade.valintalaskenta.domain.dto.siirtotiedosto.PistetietoWrapperSiirtotiedostoDTO;
import fi.vm.sade.valintalaskenta.domain.dto.siirtotiedosto.SiirtotiedostoResult;
import fi.vm.sade.valintalaskenta.domain.dto.valintapiste.Osallistumistieto;
import fi.vm.sade.valintalaskenta.domain.testdata.TestEntityDataUtil;
import fi.vm.sade.valintalaskenta.domain.valinta.JarjestyskriteerituloksenTila;
import fi.vm.sade.valintalaskenta.domain.valintakoe.Osallistuminen;
import fi.vm.sade.valintalaskenta.domain.valintapiste.Valintapiste;
import fi.vm.sade.valintalaskenta.testing.AbstractIntegrationTest;
import fi.vm.sade.valintalaskenta.tulos.dao.ValintapisteDAO;
import fi.vm.sade.valintalaskenta.tulos.dao.repository.ValintapisteRepository;
import fi.vm.sade.valintalaskenta.tulos.ovara.SiirtotiedostoS3Client;
import java.time.LocalDateTime;
import java.util.List;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Stream;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.Captor;
import org.mockito.Mockito;
import org.springframework.beans.factory.annotation.Autowired;

public class SiirtotiedostoServiceTest extends AbstractIntegrationTest {

  @Autowired private ValintapisteDAO valintapisteDAO;
  @Autowired private ValintapisteRepository valintapisteRepository;
  @Autowired private SiirtotiedostoService siirtotiedostoService;
  @Autowired private SiirtotiedostoS3Client s3Client;

  @Captor ArgumentCaptor<List<PistetietoWrapperSiirtotiedostoDTO>> dataCaptor;
  @Captor ArgumentCaptor<List<DeletedValintapisteSiirtotiedostoDTO>> poistettuCaptor;
  @Captor ArgumentCaptor<String> opIdCaptor;
  @Captor ArgumentCaptor<Long> aloitusaikaCaptor;
  @Captor ArgumentCaptor<Integer> opSubIdCaptor;

  static final String HAKEMUS_OID = "hakemus-oid";
  static final Valintapiste DEFAULT_VALINTAPISTE =
      new Valintapiste(HAKEMUS_OID, "tunniste", "arvo", Osallistumistieto.OSALLISTUI, "Joku");
  static final LocalDateTime EPOCH = LocalDateTime.parse("1970-01-01T00:00:00");

  @BeforeEach
  public void resetMocks() {
    Mockito.reset(s3Client);
  }

  @Test
  public void createsDistinctExecutionIdsForDifferentGroupsAndRepeatedCalls() {
    tallennaValintakoeOsallistuminen("hakemus-1");
    tallennaValinnanvaihe("vaihe-1");
    valintapisteDAO.upsertValintapiste(DEFAULT_VALINTAPISTE);
    when(s3Client.getMaxHakemusCountInFile()).thenReturn(1);
    when(s3Client.getMaxValinnanvaiheCountInFile()).thenReturn(1);
    when(s3Client.createSiirtotiedostoForTulosdata(any(), any(), any(), anyInt(), anyLong()))
        .thenReturn("mocked-key");
    LocalDateTime end = LocalDateTime.now();

    for (int i = 0; i < 2; i++) {
      siirtotiedostoService.createSiirtotiedostotForValintakoeOsallistumiset(EPOCH, end);
      siirtotiedostoService.createSiirtotiedostotForValintalaskennanTulokset(EPOCH, end);
      siirtotiedostoService.createSiirtotiedostotForValintapisteet(EPOCH, end);
    }

    Mockito.verify(s3Client, Mockito.times(6))
        .createSiirtotiedostoForTulosdata(any(), any(), opIdCaptor.capture(), eq(1), anyLong());
    assertThat(opIdCaptor.getAllValues()).hasSize(6).doesNotHaveDuplicates();
    opIdCaptor.getAllValues().forEach(opId -> assertThat(UUID.fromString(opId)).isNotNull());
  }

  private void tallennaValintakoeOsallistuminen(String hakemusOid) {
    valintakoeOsallistuminenRepository.save(
        TestEntityDataUtil.luoValintakoeOsallistuminen(
            "haku-1",
            "hakija-" + hakemusOid,
            hakemusOid,
            Set.of(
                TestEntityDataUtil.luoHakutoiveEntity(
                    "hakukohde-1",
                    Set.of(
                        TestEntityDataUtil.luoValintakoeValinnanvaiheEntity(
                            0,
                            "koevaihe-1",
                            List.of(
                                TestEntityDataUtil.luoValintakoeEntity(
                                    "koe-1",
                                    "koe-1",
                                    Osallistuminen.OSALLISTUU,
                                    false,
                                    null))))))));
  }

  private void tallennaValinnanvaihe(String vaiheOid) {
    valinnanvaiheRepository.save(
        TestEntityDataUtil.luoValinnanvaiheEntity(
            "haku-1",
            "hakukohde-" + vaiheOid,
            0,
            vaiheOid,
            List.of(
                TestEntityDataUtil.luoValintatapaJonoEntity(
                    1,
                    Set.of(
                        TestEntityDataUtil.luoJonosijaEntity(
                            "hakemus-" + vaiheOid,
                            1,
                            false,
                            List.of(
                                TestEntityDataUtil.luoJarjestyskriteeritulosEntity(
                                    1.0, 0, JarjestyskriteerituloksenTila.HYVAKSYTTAVISSA)))),
                    "Testijono",
                    0,
                    null,
                    "jono-" + vaiheOid))));
  }

  private void assertSameExecutionForTwoFiles(String dataType) {
    Mockito.verify(s3Client, Mockito.times(2))
        .createSiirtotiedostoForTulosdata(
            any(),
            eq(dataType),
            opIdCaptor.capture(),
            opSubIdCaptor.capture(),
            aloitusaikaCaptor.capture());
    assertThat(opIdCaptor.getAllValues()).hasSize(2).containsOnly(opIdCaptor.getValue());
    assertThat(UUID.fromString(opIdCaptor.getValue())).isNotNull();
    assertThat(aloitusaikaCaptor.getAllValues())
        .hasSize(2)
        .containsOnly(aloitusaikaCaptor.getValue());
    assertThat(aloitusaikaCaptor.getValue()).isPositive();
    assertThat(opSubIdCaptor.getAllValues()).containsExactly(1, 2);
  }

  @Nested
  public class CreateSiirtotiedostotForValintakoeOsallistumiset {
    @Test
    public void createsFilesWithSameExecutionIdAndStartTime() {
      tallennaValintakoeOsallistuminen("hakemus-1");
      tallennaValintakoeOsallistuminen("hakemus-2");
      when(s3Client.getMaxHakemusCountInFile()).thenReturn(1);
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("valintakoe_osallistuminen"), any(), anyInt(), anyLong()))
          .thenReturn("mocked-key", "mocked-key2");

      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintakoeOsallistumiset(
              EPOCH, LocalDateTime.now());

      assertThat(result)
          .isEqualTo(new SiirtotiedostoResult(List.of("mocked-key", "mocked-key2"), 2));
      assertSameExecutionForTwoFiles("valintakoe_osallistuminen");
    }

    @Test
    public void doesNotCreateAnythingWhenThereAreNoMatchingEntries() {
      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintakoeOsallistumiset(
              EPOCH, LocalDateTime.now());

      assertThat(result).isEqualTo(new SiirtotiedostoResult(List.of(), 0));
      Mockito.verifyNoInteractions(s3Client);
    }
  }

  @Nested
  public class CreateSiirtotiedostotForValintalaskennanTulokset {
    @Test
    public void createsFilesWithSameExecutionIdAndStartTime() {
      tallennaValinnanvaihe("vaihe-1");
      tallennaValinnanvaihe("vaihe-2");
      when(s3Client.getMaxValinnanvaiheCountInFile()).thenReturn(1);
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("valintalaskennan_tulos"), any(), anyInt(), anyLong()))
          .thenReturn("mocked-key", "mocked-key2");

      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintalaskennanTulokset(
              EPOCH, LocalDateTime.now());

      assertThat(result)
          .isEqualTo(new SiirtotiedostoResult(List.of("mocked-key", "mocked-key2"), 2));
      assertSameExecutionForTwoFiles("valintalaskennan_tulos");
    }

    @Test
    public void doesNotCreateAnythingWhenThereAreNoMatchingEntries() {
      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintalaskennanTulokset(
              EPOCH, LocalDateTime.now());

      assertThat(result).isEqualTo(new SiirtotiedostoResult(List.of(), 0));
      Mockito.verifyNoInteractions(s3Client);
    }
  }

  @Nested
  public class CreateSiirtotiedostotForValintapisteet {
    @Test
    public void doesNotCreateAnythingWhenThereAreNoMatchingEntries() {
      when(s3Client.getMaxHakemusCountInFile()).thenReturn(3);

      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintapisteet(EPOCH, LocalDateTime.now());

      assertThat(result).isEqualTo(new SiirtotiedostoResult(List.of(), 0));
      Mockito.verify(s3Client).getMaxHakemusCountInFile();
      Mockito.verifyNoMoreInteractions(s3Client);
    }

    @Test
    public void createsSiirtotiedostotInBatches() {
      when(s3Client.getMaxHakemusCountInFile()).thenReturn(3);
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("pistetieto"), any(), eq(1), anyLong()))
          .thenReturn("mocked-key");
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("pistetieto"), any(), eq(2), anyLong()))
          .thenReturn("mocked-key2");
      for (int i = 1; i < 6; i++) {
        valintapisteDAO.upsertValintapiste(DEFAULT_VALINTAPISTE.withHakemusOid("hakemus-" + i));
      }

      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintapisteet(EPOCH, LocalDateTime.now());

      assertThat(result)
          .isEqualTo(new SiirtotiedostoResult(List.of("mocked-key", "mocked-key2"), 5));

      Mockito.verify(s3Client)
          .createSiirtotiedostoForTulosdata(
              dataCaptor.capture(),
              any(),
              opIdCaptor.capture(),
              eq(1),
              aloitusaikaCaptor.capture());
      List<PistetietoWrapperSiirtotiedostoDTO> firstBatch = dataCaptor.getValue();
      assertThat(firstBatch.size()).isEqualTo(3);

      Mockito.verify(s3Client)
          .createSiirtotiedostoForTulosdata(
              dataCaptor.capture(),
              any(),
              opIdCaptor.capture(),
              eq(2),
              aloitusaikaCaptor.capture());
      List<PistetietoWrapperSiirtotiedostoDTO> secondBatch = dataCaptor.getValue();
      assertThat(secondBatch.size()).isEqualTo(2);
      assertThat(opIdCaptor.getAllValues()).hasSize(2).containsOnly(opIdCaptor.getValue());
      assertThat(aloitusaikaCaptor.getAllValues())
          .hasSize(2)
          .containsOnly(aloitusaikaCaptor.getValue());

      List<String> hakemusOids =
          Stream.concat(firstBatch.stream(), secondBatch.stream())
              .map(PistetietoWrapperSiirtotiedostoDTO::hakemusOID)
              .toList();
      assertThat(hakemusOids)
          .containsExactlyInAnyOrder(
              "hakemus-1", "hakemus-2", "hakemus-3", "hakemus-4", "hakemus-5");

      Mockito.verify(s3Client).getMaxHakemusCountInFile();
      Mockito.verifyNoMoreInteractions(s3Client);
    }

    @Test
    public void readsAllPisteetForHakemukset() {
      when(s3Client.getMaxHakemusCountInFile()).thenReturn(3);
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("pistetieto"), any(), eq(1), anyLong()))
          .thenReturn("mocked-key");
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("pistetieto"), any(), eq(2), anyLong()))
          .thenReturn("mocked-key2");
      for (int i = 1; i < 6; i++) {
        valintapisteDAO.upsertValintapiste(DEFAULT_VALINTAPISTE.withTunniste("tunniste-" + i));
      }

      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintapisteet(EPOCH, LocalDateTime.now());

      assertThat(result)
          .isEqualTo(new SiirtotiedostoResult(List.of("mocked-key", "mocked-key2"), 5));

      Mockito.verify(s3Client)
          .createSiirtotiedostoForTulosdata(dataCaptor.capture(), any(), any(), eq(1), anyLong());
      List<PistetietoWrapperSiirtotiedostoDTO> firstBatch = dataCaptor.getValue();
      assertThat(firstBatch.size()).isEqualTo(1);
      assertThat(firstBatch.get(0).hakemusOID()).isEqualTo(HAKEMUS_OID);

      Mockito.verify(s3Client)
          .createSiirtotiedostoForTulosdata(dataCaptor.capture(), any(), any(), eq(2), anyLong());
      List<PistetietoWrapperSiirtotiedostoDTO> secondBatch = dataCaptor.getValue();
      assertThat(secondBatch.size()).isEqualTo(1);
      assertThat(secondBatch.get(0).hakemusOID()).isEqualTo(HAKEMUS_OID);

      List<String> hakemusOids =
          Stream.concat(firstBatch.stream(), secondBatch.stream())
              .flatMap(f -> f.pisteet().stream())
              .map(PistetietoSiirtotiedostoDTO::tunniste)
              .toList();
      assertThat(hakemusOids)
          .containsExactlyInAnyOrder(
              "tunniste-1", "tunniste-2", "tunniste-3", "tunniste-4", "tunniste-5");
    }

    @Test
    public void createsSiirtotiedostoForDeletedValintapisteetAfterChanges() {
      when(s3Client.getMaxHakemusCountInFile()).thenReturn(10);
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("pistetieto"), any(), eq(1), anyLong()))
          .thenReturn("mocked-key");
      when(s3Client.createSiirtotiedostoForTulosdata(
              any(), eq("pistetieto"), any(), eq(2), anyLong()))
          .thenReturn("mocked-key2");
      for (int i = 1; i < 4; i++) {
        valintapisteDAO.upsertValintapiste(DEFAULT_VALINTAPISTE.withHakemusOid("hakemus-" + i));
      }
      valintapisteRepository.deleteByHakemusOid("hakemus-1");
      valintapisteRepository.deleteByHakemusOid("hakemus-2");

      SiirtotiedostoResult result =
          siirtotiedostoService.createSiirtotiedostotForValintapisteet(EPOCH, LocalDateTime.now());

      assertThat(result)
          .isEqualTo(new SiirtotiedostoResult(List.of("mocked-key", "mocked-key2"), 3));

      Mockito.verify(s3Client)
          .createSiirtotiedostoForTulosdata(
              dataCaptor.capture(),
              any(),
              opIdCaptor.capture(),
              eq(1),
              aloitusaikaCaptor.capture());
      List<PistetietoWrapperSiirtotiedostoDTO> firstBatch = dataCaptor.getValue();
      assertThat(firstBatch).singleElement().extracting("hakemusOID").isEqualTo("hakemus-3");

      Mockito.verify(s3Client)
          .createSiirtotiedostoForTulosdata(
              poistettuCaptor.capture(),
              any(),
              opIdCaptor.capture(),
              eq(2),
              aloitusaikaCaptor.capture());
      List<DeletedValintapisteSiirtotiedostoDTO> secondBatch = poistettuCaptor.getValue();
      assertThat(secondBatch)
          .containsExactlyInAnyOrder(
              new DeletedValintapisteSiirtotiedostoDTO("hakemus-1", true),
              new DeletedValintapisteSiirtotiedostoDTO("hakemus-2", true));
      assertThat(opIdCaptor.getAllValues()).hasSize(2).containsOnly(opIdCaptor.getValue());
      assertThat(aloitusaikaCaptor.getAllValues())
          .hasSize(2)
          .containsOnly(aloitusaikaCaptor.getValue());
    }
  }
}
