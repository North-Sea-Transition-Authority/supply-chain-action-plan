package uk.co.nstauthority.scap.permissionmanagement.industry;

import static org.mockito.ArgumentMatchers.any;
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

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.test.context.ContextConfiguration;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.validation.BeanPropertyBindingResult;
import uk.co.nstauthority.scap.controllerhelper.ControllerHelperService;
import uk.co.nstauthority.scap.energyportal.EnergyPortalUserService;
import uk.co.nstauthority.scap.energyportal.user.AllowedDomainService;
import uk.co.nstauthority.scap.enumutil.DisplayableEnumOptionUtil;
import uk.co.nstauthority.scap.error.exception.ScapEntityNotFoundException;
import uk.co.nstauthority.scap.mvc.ReverseRouter;
import uk.co.nstauthority.scap.permissionmanagement.TeamMemberRolesForm;
import uk.co.nstauthority.scap.utils.EnergyPortalUserDtoTestUtil;

@ContextConfiguration(classes = IndustryAddRolesController.class)
class IndustryAddRolesControllerTest extends AbstractIndustryTeamControllerTest {

  @MockitoBean
  ControllerHelperService controllerHelperService;

  @MockitoBean
  EnergyPortalUserService energyPortalUserService;

  @MockitoBean
  IndustryTeamMemberRolesValidator industryTeamMemberRolesValidator;

  @MockitoBean
  AllowedDomainService allowedDomainService;


  @Test
  void industryAddController_renderAddRoles_noAuthorisation() throws Exception {
    mockMvc.perform(
        get(ReverseRouter.route(on(IndustryAddRolesController.class).renderAddTeamMemberRoles(
            teamId,
            webUserAccountId))))
        .andExpect(status().is3xxRedirection());
  }

  @ParameterizedTest
  @ValueSource(booleans = {true, false})
  void industryAddController_renderAddRoles_Authorisation(boolean isAllowed) throws Exception {
    var energyPortalUserDto = EnergyPortalUserDtoTestUtil.Builder().build();
    when(energyPortalUserService.getEnergyPortalUser(webUserAccountId)).thenReturn(energyPortalUserDto);

    when(allowedDomainService.isAllowedDomain(energyPortalUserDto.emailAddress(), team)).thenReturn(
        isAllowed
    );
    mockMvc.perform(
        get(ReverseRouter.route(on(IndustryAddRolesController.class).renderAddTeamMemberRoles(
            teamId,
            webUserAccountId)))
            .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/permissionmanagement/teamMemberRoles"))
        .andExpect(model().attribute("userHasAllowedEmail", isAllowed))
        .andExpect(model().attribute("roles", DisplayableEnumOptionUtil.getDisplayableOptionsWithDescription(IndustryTeamRole.class)));

  }

  @Test
  void renderAddTeamMemberRoles_whenNotIndustryTeam_thenNotFound() throws Exception {
    when(teamService.getIndustryTeam(teamId)).thenThrow(new ScapEntityNotFoundException("Not an industry team"));

    mockMvc.perform(
        get(ReverseRouter.route(on(IndustryAddRolesController.class).renderAddTeamMemberRoles(
            teamId,
            webUserAccountId)))
            .with(authenticatedScapUser()))
        .andExpect(status().isNotFound());
  }

  @Test
  void saveAddTeamMemberRoles_whenNotIndustryTeam_thenNotFound() throws Exception {
    var form = new TeamMemberRolesForm();
    var bindingResult = new BeanPropertyBindingResult(form, "form");
    when(teamService.getIndustryTeam(teamId)).thenThrow(new ScapEntityNotFoundException("Not an industry team"));

    mockMvc.perform(
        post(ReverseRouter.route(on(IndustryAddRolesController.class).saveAddTeamMemberRoles(
            teamId,
            webUserAccountId,
            form,
            bindingResult,
            null)))
            .with(authenticatedScapUser())
            .with(csrf()))
        .andExpect(status().isNotFound());

    verify(teamService, never()).addUserTeamRoles(any(), any(), any());
  }
}
