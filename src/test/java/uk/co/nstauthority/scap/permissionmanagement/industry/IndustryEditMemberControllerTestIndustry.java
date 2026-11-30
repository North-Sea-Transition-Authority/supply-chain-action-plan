package uk.co.nstauthority.scap.permissionmanagement.industry;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.security.test.web.servlet.request.SecurityMockMvcRequestPostProcessors.csrf;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.view;
import static org.springframework.web.servlet.mvc.method.annotation.MvcUriComponentsBuilder.on;

import org.junit.jupiter.api.Test;
import org.springframework.test.context.ContextConfiguration;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.validation.BeanPropertyBindingResult;
import uk.co.nstauthority.scap.error.exception.ScapEntityNotFoundException;
import uk.co.nstauthority.scap.mvc.ReverseRouter;
import uk.co.nstauthority.scap.permissionmanagement.TeamMemberRolesForm;
import uk.co.nstauthority.scap.permissionmanagement.teams.TeamMemberRoleService;
import uk.co.nstauthority.scap.util.NotificationBannerUtils;

@ContextConfiguration(classes = IndustryEditMemberController.class)
class IndustryEditMemberControllerTest extends AbstractIndustryTeamControllerTest {

  @MockitoBean
  TeamMemberRoleService teamMemberRoleService;

  @MockitoBean
  IndustryTeamMemberEditRolesValidator industryTeamMemberEditRolesValidator;

  @Test
  void renderEditMember() throws Exception {
    mockMvc.perform(get(ReverseRouter.route(on(IndustryEditMemberController.class)
        .renderEditMember(teamId, webUserAccountId)))
        .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/permissionmanagement/AddTeamMemberRoles"));
  }

  @Test
  void editMemberSucceeds_routesToMemberList() throws Exception {

    var form = new TeamMemberRolesForm();
    var bindingResult = new BeanPropertyBindingResult(form, "form");

    var flashAttributes = mockMvc.perform(post(ReverseRouter.route(on(IndustryEditMemberController.class)
        .editMember(teamId, webUserAccountId, form, bindingResult, null)))
        .with(authenticatedScapUser())
        .with(csrf()))
        .andExpect(status().is3xxRedirection())
        .andExpect(view().name("redirect:/permission-management/industry/%s"
            .formatted(teamId.uuid())))
        .andReturn()
        .getFlashMap();

    assertThat(flashAttributes.get(NotificationBannerUtils.NOTIFICATION_BANNER_OBJECT_NAME)).isNotNull();
  }

  @Test
  void renderEditMember_whenNotIndustryTeam_thenNotFound() throws Exception {
    when(teamService.getIndustryTeam(teamId)).thenThrow(new ScapEntityNotFoundException("Not an industry team"));

    mockMvc.perform(get(ReverseRouter.route(on(IndustryEditMemberController.class)
            .renderEditMember(teamId, webUserAccountId)))
            .with(authenticatedScapUser()))
        .andExpect(status().isNotFound());
  }

  @Test
  void editMember_whenNotIndustryTeam_thenNotFound() throws Exception {
    var form = new TeamMemberRolesForm();
    var bindingResult = new BeanPropertyBindingResult(form, "form");
    when(teamService.getIndustryTeam(teamId)).thenThrow(new ScapEntityNotFoundException("Not an industry team"));

    mockMvc.perform(post(ReverseRouter.route(on(IndustryEditMemberController.class)
            .editMember(teamId, webUserAccountId, form, bindingResult, null)))
            .with(authenticatedScapUser())
            .with(csrf()))
        .andExpect(status().isNotFound());

    verify(teamMemberRoleService, never()).updateUserTeamRoles(any(), anyLong(), any());
  }
}
