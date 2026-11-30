package uk.co.nstauthority.scap.scap.actualtender.activity.awardedcontract;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.security.test.web.servlet.request.SecurityMockMvcRequestPostProcessors.csrf;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.model;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.view;
import static org.springframework.web.servlet.mvc.method.annotation.MvcUriComponentsBuilder.on;
import static uk.co.nstauthority.scap.mvc.ReverseRouter.emptyBindingResult;

import java.util.List;
import java.util.Map;
import java.util.Optional;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.security.test.context.support.WithMockUser;
import org.springframework.test.context.ContextConfiguration;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.validation.BeanPropertyBindingResult;
import org.springframework.validation.BindingResult;
import org.springframework.validation.FieldError;
import uk.co.nstauthority.scap.AbstractScapSubmitterControllerTest;
import uk.co.nstauthority.scap.error.exception.ScapEntityNotFoundException;
import uk.co.nstauthority.scap.mvc.ReverseRouter;
import uk.co.nstauthority.scap.scap.actualtender.activity.ActualTenderActivity;
import uk.co.nstauthority.scap.scap.actualtender.activity.ActualTenderActivityService;
import uk.co.nstauthority.scap.scap.actualtender.activity.InvitationToTenderParticipant;
import uk.co.nstauthority.scap.scap.actualtender.activity.InvitationToTenderParticipantService;
import uk.co.nstauthority.scap.scap.actualtender.activity.bidparticipants.BidParticipantsController;
import uk.co.nstauthority.scap.scap.actualtender.summary.ActualTenderSummaryController;

@ExtendWith(MockitoExtension.class)
@ContextConfiguration(classes = AwardedContractController.class)
@WithMockUser
class AwardedContractControllerTest extends AbstractScapSubmitterControllerTest {

  @MockitoBean
  ActualTenderActivityService actualTenderActivityService;

  @MockitoBean
  InvitationToTenderParticipantService invitationToTenderParticipantService;

  @MockitoBean
  AwardedContractFormService awardedContractFormService;

  @MockitoBean
  AwardedContractService awardedContractService;

  private ActualTenderActivity actualTenderActivity;
  private List<InvitationToTenderParticipant> bidParticipants;
  private Map<String, String> bidParticipantsMap;

  @BeforeEach
  void setup() {
    actualTenderActivity = new ActualTenderActivity(1410);
    var participant1 = new InvitationToTenderParticipant(1411);
    participant1.setCompanyName("Company 1");
    var participant2 = new InvitationToTenderParticipant(1412);
    participant2.setCompanyName("Company 2");
    bidParticipants = List.of(participant1, participant2);
    bidParticipantsMap = Map.of(
        participant1.getId().toString(), participant1.getCompanyName(),
        participant2.getId().toString(), participant2.getCompanyName()
    );
  }

  @Test
  void renderAwardedContractForm_NewAwardedContract() throws Exception {
    when(actualTenderActivityService.getById(actualTenderActivity.getId(), scapDetail)).thenReturn(actualTenderActivity);
    when(invitationToTenderParticipantService.getBidParticipants(actualTenderActivity)).thenReturn(bidParticipants);
    when(awardedContractService.getByActualTenderActivity(actualTenderActivity)).thenReturn(Optional.empty());

    mockMvc.perform(get(
        ReverseRouter.route(on(AwardedContractController.class)
            .renderAwardedContractForm(scap.getScapId(), actualTenderActivity.getId()))))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/scap/actualtender/actualContractAward"))
        .andExpect(model().attributeExists("form"))
        .andExpect(model().attribute("backLinkUrl",
            ReverseRouter.route(on(BidParticipantsController.class)
                .renderBidParticipantsForm(scap.getScapId(), actualTenderActivity.getId(), null))))
        .andExpect(model().attribute("bidParticipantsMap", bidParticipantsMap))
        .andExpect(model().attribute("countrySearchRestUrl",
            ReverseRouter.route(on(AwardedContractRestController.class).getCountrySearchResults(null))));
  }

  @Test
  void renderAwardedContractForm_ExistingAwardedContract() throws Exception {
    var existingAwardedContract = new AwardedContract(3141);
    var countryIsoCode = "GB";
    existingAwardedContract.setPreferredBidderCountryIsoCode(countryIsoCode);
    var form = new AwardedContractForm();
    var preselectedCountry = Map.of(countryIsoCode, "Test Country");

    when(actualTenderActivityService.getById(actualTenderActivity.getId(), scapDetail)).thenReturn(actualTenderActivity);
    when(invitationToTenderParticipantService.getBidParticipants(actualTenderActivity)).thenReturn(bidParticipants);
    when(awardedContractService.getByActualTenderActivity(actualTenderActivity))
        .thenReturn(Optional.of(existingAwardedContract));
    when(awardedContractFormService.getForm(existingAwardedContract)).thenReturn(form);
    when(awardedContractFormService.getPreselectedBidderLocation(countryIsoCode))
        .thenReturn(Optional.of(preselectedCountry));

    mockMvc.perform(get(
            ReverseRouter.route(on(AwardedContractController.class)
                .renderAwardedContractForm(scap.getScapId(), actualTenderActivity.getId()))))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/scap/actualtender/actualContractAward"))
        .andExpect(model().attribute("form", form))
        .andExpect(model().attribute("backLinkUrl",
            ReverseRouter.route(on(BidParticipantsController.class)
                .renderBidParticipantsForm(scap.getScapId(), actualTenderActivity.getId(), null))))
        .andExpect(model().attribute("bidParticipantsMap", bidParticipantsMap))
        .andExpect(model().attribute("countrySearchRestUrl",
            ReverseRouter.route(on(AwardedContractRestController.class).getCountrySearchResults(null))))
        .andExpect(model().attribute("preselectedCountry", preselectedCountry));
  }

  @Test
  void saveAwardedContractForm_HasErrors_VerifyNeverSaves() throws Exception {
    var form = new AwardedContractForm();
    form.setPreferredBidderCountryIsoCode("GB");
    var bindingResultWithErrors = new BeanPropertyBindingResult(form, "form");
    bindingResultWithErrors.addError(new FieldError(
        "form", "testFieldName", "Test error message"
    ));
    var preselectedCountry = Map.of(String.valueOf(form.getPreferredBidderCountryIsoCode()), "United Kingdom");

    when(actualTenderActivityService.getById(actualTenderActivity.getId(), scapDetail)).thenReturn(actualTenderActivity);
    when(invitationToTenderParticipantService.getBidParticipants(actualTenderActivity)).thenReturn(bidParticipants);
    when(awardedContractFormService.validate(eq(form), any(BindingResult.class), eq(bidParticipants)))
        .thenReturn(bindingResultWithErrors);
    when(awardedContractFormService.getPreselectedBidderLocationFromForm(form.getPreferredBidderCountryIsoCode(), bindingResultWithErrors))
        .thenReturn(Optional.of(preselectedCountry));

    mockMvc.perform(post(
        ReverseRouter.route(on(AwardedContractController.class)
            .saveAwardedContractForm(scap.getScapId(), actualTenderActivity.getId(), null, emptyBindingResult())))
            .flashAttr("form", form)
            .with(csrf()))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/scap/actualtender/actualContractAward"))
        .andExpect(model().attribute("form", form))
        .andExpect(model().attribute("backLinkUrl",
            ReverseRouter.route(on(BidParticipantsController.class)
                .renderBidParticipantsForm(scap.getScapId(), actualTenderActivity.getId(), null))))
        .andExpect(model().attribute("bidParticipantsMap", bidParticipantsMap))
        .andExpect(model().attribute("countrySearchRestUrl",
            ReverseRouter.route(on(AwardedContractRestController.class).getCountrySearchResults(null))))
        .andExpect(model().attribute("preselectedCountry", preselectedCountry));

    verify(awardedContractService, never()).saveAwardedContract(any(), any(), any());
  }

  @Test
  void saveAwardedContractForm_HasNoErrors_VerifySaves() throws Exception {
    var form = new AwardedContractForm();
    var bindingResultWithoutErrors = new BeanPropertyBindingResult(form, "form");
    var expectedRedirectUrl = ReverseRouter.route(on(ActualTenderSummaryController.class)
        .renderActualTenderSummary(scap.getScapId()));

    when(actualTenderActivityService.getById(actualTenderActivity.getId(), scapDetail)).thenReturn(actualTenderActivity);
    when(invitationToTenderParticipantService.getBidParticipants(actualTenderActivity)).thenReturn(bidParticipants);
    when(awardedContractFormService.validate(eq(form), any(BindingResult.class), eq(bidParticipants)))
        .thenReturn(bindingResultWithoutErrors);

    mockMvc.perform(post(
        ReverseRouter.route(on(AwardedContractController.class)
            .saveAwardedContractForm(scap.getScapId(), actualTenderActivity.getId(), null, emptyBindingResult())))
        .flashAttr("form", form)
        .with(csrf()))
        .andExpect(status().is3xxRedirection())
        .andExpect(view().name(String.format("redirect:%s", expectedRedirectUrl)));

    verify(awardedContractService).saveAwardedContract(actualTenderActivity, form, bidParticipants);
  }

  private static final Integer OTHER_SCAPS_ACTIVITY_ID = 9999;

  private void givenOtherScapsChildRecord() {
    when(actualTenderActivityService.getById(OTHER_SCAPS_ACTIVITY_ID, scapDetail))
        .thenThrow(new ScapEntityNotFoundException("Activity is not on this SCAP"));
  }

  @Test
  void renderAwardedContractForm_whenNotOnThisScap_thenNotFound() throws Exception {
    givenOtherScapsChildRecord();

    mockMvc.perform(get(ReverseRouter.route(on(AwardedContractController.class)
        .renderAwardedContractForm(SCAP_ID, OTHER_SCAPS_ACTIVITY_ID))))
        .andExpect(status().isNotFound());
  }

  @Test
  void saveAwardedContractForm_whenNotOnThisScap_thenNotFound() throws Exception {
    givenOtherScapsChildRecord();

    mockMvc.perform(post(ReverseRouter.route(on(AwardedContractController.class)
        .saveAwardedContractForm(SCAP_ID, OTHER_SCAPS_ACTIVITY_ID, null, emptyBindingResult())))
            .with(csrf()))
        .andExpect(status().isNotFound());

    verify(awardedContractService, never()).saveAwardedContract(any(), any(), any());
  }
}
