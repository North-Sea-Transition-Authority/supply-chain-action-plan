package uk.co.nstauthority.scap.permissionmanagement;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.security.test.web.servlet.request.SecurityMockMvcRequestPostProcessors.csrf;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.model;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.redirectedUrl;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.view;
import static org.springframework.web.servlet.mvc.method.annotation.MvcUriComponentsBuilder.on;
import static uk.co.nstauthority.scap.mvc.ReverseRouter.emptyBindingResult;
import static uk.co.nstauthority.scap.utils.ControllerTestingUtil.redirectUrl;

import java.util.List;
import java.util.Optional;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Stream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.springframework.test.context.ContextConfiguration;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import uk.co.fivium.energyportal.serviceproviders.epmq.ScopeType;
import uk.co.fivium.energyportal.serviceproviders.epmq.messages.ServiceProviderTeamDto;
import uk.co.fivium.energyportal.starter.serviceproviders.EnergyPortalAccountsMessagePublishingService;
import uk.co.fivium.energyportalapi.generated.types.OrganisationGroup;
import uk.co.nstauthority.scap.error.exception.ScapEntityNotFoundException;
import uk.co.nstauthority.scap.mvc.ReverseRouter;
import uk.co.nstauthority.scap.permissionmanagement.industry.AbstractIndustryTeamControllerTest;
import uk.co.nstauthority.scap.permissionmanagement.regulator.RegulatorTeamRole;
import uk.co.nstauthority.scap.permissionmanagement.teams.NewTeamForm;
import uk.co.nstauthority.scap.permissionmanagement.teams.NewTeamFormValidator;
import uk.co.nstauthority.scap.permissionmanagement.teams.TeamManagementController;
import uk.co.nstauthority.scap.permissionmanagement.teams.TeamView;
import uk.co.nstauthority.scap.scap.organisationgroup.OrganisationGroupService;

@ContextConfiguration(classes = TeamManagementController.class)
class TeamManagementControllerTest extends AbstractIndustryTeamControllerTest {

  @MockitoBean
  private OrganisationGroupService organisationGroupService;

  @MockitoBean
  private NewTeamFormValidator newTeamFormvalidator;

  @MockitoBean
  private EnergyPortalAccountsMessagePublishingService energyPortalAccountsMessagePublishingService;

  @Test
  void renderTeamList_notAuthorised_thenUnAuthorised() throws Exception {
    mockMvc.perform(
        get(ReverseRouter.route(on(TeamManagementController.class).renderTeamList())))
        .andExpect(status().is3xxRedirection());
  }

  @Test
  void renderTeamList_authorised_thenOk() throws Exception {
    mockMvc.perform(
            get(ReverseRouter.route(on(TeamManagementController.class).renderTeamList()))
              .with(authenticatedScapUser()))
        .andExpect(status().isOk());
  }

  @Test
  void renderTeamList_userInTeam_thenTeamPresent() throws Exception {
    var team1 = new TeamView(new TeamId(UUID.randomUUID()), TeamType.INDUSTRY, "CENTRICA");
    var team2 = new TeamView(new TeamId(UUID.randomUUID()), TeamType.INDUSTRY, "SHELL");

    when(userDetailService.getUserDetail()).thenReturn(testUser);
    when(teamService.findTeamsByUser(testUser)).thenReturn(List.of(team1, team2));

    mockMvc.perform(
        get(ReverseRouter.route(on(TeamManagementController.class).renderTeamList()))
            .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(model().attribute("allTeams", List.of(team1, team2)))
        .andExpect(model().attribute("hasCreateTeamPermissions", false));
  }

  @Test
  void renderTeamList_userIn1Team_thenRedirect() throws Exception {
    var team1 = new TeamView(new TeamId(UUID.randomUUID()), TeamType.INDUSTRY, "CENTRICA");

    when(userDetailService.getUserDetail()).thenReturn(testUser);
    when(teamService.findTeamsByUser(testUser)).thenReturn(List.of(team1));

    mockMvc.perform(
        get(ReverseRouter.route(on(TeamManagementController.class).renderTeamList()))
            .with(authenticatedScapUser()))
        .andExpect(status().is3xxRedirection())
        .andExpect(redirectedUrl("/permission-management/industry/%s".formatted(team1.teamId().uuid())));
  }

  @Test
  void renderTeamList_userAccessManager_thenAllTeamPresent() throws Exception {
    var team = TeamTestUtil
        .Builder()
        .withTeamType(TeamType.INDUSTRY)
        .build();

    var regulatorTeam = TeamTestUtil
        .Builder()
        .withTeamType(TeamType.REGULATOR)
        .build();

    var roles = Set.of(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER.name());

    when(userDetailService.getUserDetail()).thenReturn(testUser);
    when(teamService.getTeamsOfTypeThatUserBelongsTo(testUser, TeamType.REGULATOR)).thenReturn(List.of(regulatorTeam));
    when(teamMemberService.getTeamMember(any(Team.class), eq(testUser.getWebUserAccountId()))).thenReturn(
        TeamMemberTestUtil.Builder()
            .withRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER)
            .build());
    when(teamService.findTeamsByUser(testUser)).thenReturn(List.of(TeamView.fromTeam(team), TeamView.fromTeam(regulatorTeam)));
    when(teamService.getRegulatorTeam()).thenReturn(regulatorTeam);
    when(teamMemberService.isMemberOfTeamWithAnyRoleOf(TeamId.valueOf(regulatorTeam.getUuid()), testUser, roles))
        .thenReturn(true);
    mockMvc.perform(
            get(ReverseRouter.route(on(TeamManagementController.class).renderTeamList()))
                .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(model().attribute("allTeams", List.of(TeamView.fromTeam(team), TeamView.fromTeam(regulatorTeam))))
        .andExpect(model().attribute("hasCreateTeamPermissions", true));
  }

  @Test
  void renderTeamList_notUserAccessManager_thenRedirect() throws Exception {
    var regulatorTeam = TeamTestUtil
        .Builder()
        .withTeamType(TeamType.REGULATOR)
        .build();

    when(userDetailService.getUserDetail()).thenReturn(testUser);
    when(teamService.getTeamsOfTypeThatUserBelongsTo(testUser, TeamType.REGULATOR)).thenReturn(List.of(regulatorTeam));
    when(teamService.findTeamsByUser(testUser)).thenReturn(List.of(TeamView.fromTeam(regulatorTeam)));
    when(teamMemberService.getTeamMember(any(Team.class), eq(testUser.getWebUserAccountId()))).thenReturn(
        TeamMemberTestUtil.Builder()
            .withRole(RegulatorTeamRole.SCAP_VIEWER)
            .build());
    when(teamService.getTeamsThatUserBelongsTo(testUser)).thenReturn(List.of(regulatorTeam));
    mockMvc.perform(
            get(ReverseRouter.route(on(TeamManagementController.class).renderTeamList()))
                .with(authenticatedScapUser()))
        .andExpect(status().is3xxRedirection())
        .andExpect(redirectedUrl("/permission-management/regulator/%s".formatted(regulatorTeam.getUuid())));
  }

  @Test
  void renderTeamList_userWithoutManageOrganisations_thenOk() throws Exception {
    var team = new TeamView(new TeamId(UUID.randomUUID()), TeamType.INDUSTRY, "CENTRICA");
    var otherTeam = new TeamView(new TeamId(UUID.randomUUID()), TeamType.INDUSTRY, "SHELL");

    when(teamMemberService.getAllPermissionsForUser(testUser)).thenReturn(List.of(RolePermission.VIEW_SCAP));
    when(teamService.findTeamsByUser(testUser)).thenReturn(List.of(team, otherTeam));

    mockMvc.perform(
            get(ReverseRouter.route(on(TeamManagementController.class).renderTeamList()))
                .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(model().attribute("allTeams", List.of(team, otherTeam)));
  }

  @Test
  void renderNewTeamForm_authorisedUser_isOk() throws Exception {
    givenUserIsRegulatorWithRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER);

    mockMvc.perform(
        get(ReverseRouter.route(on(TeamManagementController.class).renderNewIndustryTeamForm(new NewTeamForm())))
            .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/permissionmanagement/addTeam"))
        .andExpect(model().attribute("teamListUrl", ReverseRouter.route(on(TeamManagementController.class).renderTeamList())))
    ;
  }

  @Test
  void addNewIndustryTeam_FormValidates_ReturnToTeamList() throws Exception {

    var orgGroup = new OrganisationGroup();
    orgGroup.setName("Royal Dutch Shell");
    orgGroup.setOrganisationGroupId(10000);

    var form = new NewTeamForm();
    form.setOrganisationGroupId("10000");

    var uuid = UUID.randomUUID();
    var newTeam = TeamTestUtil.Builder().withTeamType(TeamType.INDUSTRY).withId(uuid).build();

    givenUserIsRegulatorWithRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER);
    when(teamService.validate(any(), any())).thenReturn(emptyBindingResult());
    when(teamService.createTeam("Royal Dutch Shell", 10000)).thenReturn(newTeam);
    when(organisationGroupService.getOrganisationGroupById(any(), any())).thenReturn(Optional.of(orgGroup));when(userDetailService.getUserDetail()).thenReturn(testUser);
    when(userDetailService.getUserDetail()).thenReturn(testUser);

    mockMvc.perform(
            post(ReverseRouter.route(on(TeamManagementController.class).addNewIndustryTeam(form, emptyBindingResult())))
                .flashAttr("form", form)
                .with(csrf())
                .with(authenticatedScapUser()))
        .andExpect(status().is3xxRedirection())
        .andExpect(redirectedUrl("/permission-management/industry/" + uuid));

    var expectedServiceProviderTeamDto = new ServiceProviderTeamDto(
        newTeam.getUuid().toString(),
        String.valueOf(newTeam.getEnergyPortalOrgGroupId()),
        ScopeType.ORGANISATION_GROUP,
        newTeam.getTeamType().name()
    );

    verify(energyPortalAccountsMessagePublishingService)
        .publishTeam(expectedServiceProviderTeamDto);
  }

  @Test
  void addNewIndustryTeam_FormValidatesGroupDoesntExist_ReturnToNewTeam() throws Exception {

    var form = new NewTeamForm();
    form.setOrganisationGroupId("10000");

    givenUserIsRegulatorWithRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER);
    when(teamService.validate(any(), any())).thenReturn(emptyBindingResult());
    when(userDetailService.getUserDetail()).thenReturn(testUser);

    mockMvc.perform(
            post(ReverseRouter.route(on(TeamManagementController.class).addNewIndustryTeam(form, emptyBindingResult())))
                .flashAttr("form", form)
                .with(csrf())
                .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/permissionmanagement/addTeam"));

    verify(energyPortalAccountsMessagePublishingService, never()).publishTeam(any());
  }

  @ParameterizedTest
  @MethodSource("usersWithoutRegulatorManageOrganisations")
  void renderNewTeamForm_userNotRegulatorWithManageOrganisations_thenForbidden(Optional<TeamMember> regulatorTeamMember)
      throws Exception {
    givenRegulatorTeamMember(regulatorTeamMember);

    mockMvc.perform(
            get(ReverseRouter.route(on(TeamManagementController.class).renderNewIndustryTeamForm(new NewTeamForm())))
                .with(authenticatedScapUser()))
        .andExpect(status().isForbidden());
  }

  @ParameterizedTest
  @MethodSource("usersWithoutRegulatorManageOrganisations")
  void addNewIndustryTeam_userNotRegulatorWithManageOrganisations_thenForbidden(Optional<TeamMember> regulatorTeamMember)
      throws Exception {
    var form = new NewTeamForm();
    form.setOrganisationGroupId("10000");

    givenRegulatorTeamMember(regulatorTeamMember);

    mockMvc.perform(
            post(ReverseRouter.route(on(TeamManagementController.class).addNewIndustryTeam(form, emptyBindingResult())))
                .flashAttr("form", form)
                .with(csrf())
                .with(authenticatedScapUser()))
        .andExpect(status().isForbidden());

    verify(teamService, never()).createTeam(any(), anyInt());
    verify(energyPortalAccountsMessagePublishingService, never()).publishTeam(any());
  }

  @ParameterizedTest
  @MethodSource("usersWithoutRegulatorManageOrganisations")
  void renderArchiveTeamConfirmation_userNotRegulatorWithManageOrganisations_thenForbidden(
      Optional<TeamMember> regulatorTeamMember) throws Exception {
    var teamId = new TeamId(new UUID(1, 1));

    givenRegulatorTeamMember(regulatorTeamMember);

    mockMvc.perform(
        get(ReverseRouter.route(on(TeamManagementController.class).renderArchiveTeamConfirmation(teamId)))
            .with(authenticatedScapUser()))
        .andExpect(status().isForbidden());
  }

  @ParameterizedTest
  @MethodSource("usersWithoutRegulatorManageOrganisations")
  void archiveTeam_userNotRegulatorWithManageOrganisations_thenForbidden(Optional<TeamMember> regulatorTeamMember)
      throws Exception {
    var teamId = new TeamId(new UUID(1, 1));

    givenRegulatorTeamMember(regulatorTeamMember);

    mockMvc.perform(
            post(ReverseRouter.route(on(TeamManagementController.class).archiveTeam(teamId, null)))
                .with(csrf())
                .with(authenticatedScapUser()))
        .andExpect(status().isForbidden());

    verify(teamService, never()).archiveTeam(any());
  }

  @Test
  void archiveTeamConfirmation_userPermitted() throws Exception {
    var teamId = new TeamId(new UUID(1, 1));

    givenUserIsRegulatorWithRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER);

    mockMvc.perform(
        get(ReverseRouter.route(on(TeamManagementController.class).renderArchiveTeamConfirmation(teamId)))
            .with(csrf())
            .with(authenticatedScapUser()))
        .andExpect(status().isOk())
        .andExpect(view().name("scap/permissionmanagement/removeTeam"));
  }

  @Test
  void archiveTeam_VerifyCalls() throws Exception {
    var teamId = new TeamId(new UUID(1, 1));
    var team = TeamTestUtil
        .Builder()
        .withId(teamId.uuid())
        .build();
    givenUserIsRegulatorWithRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER);
    when(teamService.getIndustryTeam(teamId)).thenReturn(team);

    mockMvc.perform(
            post(ReverseRouter.route(on(TeamManagementController.class).archiveTeam(teamId, null)))
                .with(csrf())
                .with(authenticatedScapUser()))
        .andExpect(status().is3xxRedirection())
        .andExpect(redirectUrl("/permission-management"));

    verify(teamService).archiveTeam(team);
  }

  @Test
  void renderArchiveTeamConfirmation_whenNotIndustryTeam_thenNotFound() throws Exception {
    var teamId = new TeamId(new UUID(1, 1));
    givenUserIsRegulatorWithRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER);
    when(teamService.getIndustryTeam(teamId)).thenThrow(new ScapEntityNotFoundException("Not an industry team"));

    mockMvc.perform(
            get(ReverseRouter.route(on(TeamManagementController.class).renderArchiveTeamConfirmation(teamId)))
                .with(authenticatedScapUser()))
        .andExpect(status().isNotFound());
  }

  @Test
  void archiveTeam_whenNotIndustryTeam_thenNotFound() throws Exception {
    var teamId = new TeamId(new UUID(1, 1));
    givenUserIsRegulatorWithRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER);
    when(teamService.getIndustryTeam(teamId)).thenThrow(new ScapEntityNotFoundException("Not an industry team"));

    mockMvc.perform(
            post(ReverseRouter.route(on(TeamManagementController.class).archiveTeam(teamId, null)))
                .with(csrf())
                .with(authenticatedScapUser()))
        .andExpect(status().isNotFound());

    verify(teamService, never()).archiveTeam(any());
  }

  /**
   * The base test setup gives the user every permission across their teams, including MANAGE_ORGANISATIONS, so these
   * cases also cover users who have MANAGE_ORGANISATIONS from an industry team.
   */
  private static Stream<Arguments> usersWithoutRegulatorManageOrganisations() {
    return Stream.of(
        Arguments.of(Optional.empty()),
        Arguments.of(Optional.of(TeamMemberTestUtil.Builder().withRole(RegulatorTeamRole.ACCESS_MANAGER).build())),
        Arguments.of(Optional.of(TeamMemberTestUtil.Builder().withRole(RegulatorTeamRole.SCAP_CASE_OFFICER).build())),
        Arguments.of(Optional.of(TeamMemberTestUtil.Builder().withRole(RegulatorTeamRole.SCAP_VIEWER).build()))
    );
  }

  private void givenUserIsRegulatorWithRole(RegulatorTeamRole role) {
    givenRegulatorTeamMember(Optional.of(TeamMemberTestUtil.Builder().withRole(role).build()));
  }

  private void givenRegulatorTeamMember(Optional<TeamMember> regulatorTeamMember) {
    var regulatorTeam = TeamTestUtil.Builder().withTeamType(TeamType.REGULATOR).build();
    when(teamService.getRegulatorTeam()).thenReturn(regulatorTeam);
    when(teamMemberService.findTeamMember(regulatorTeam, testUser.getWebUserAccountId()))
        .thenReturn(regulatorTeamMember);
  }
}
