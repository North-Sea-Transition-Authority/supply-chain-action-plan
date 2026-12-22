package uk.co.nstauthority.scap.permissionmanagement.teams;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import uk.co.fivium.energyportal.starter.accounts.EnergyPortalServiceAccessService;
import uk.co.fivium.energyportal.starter.serviceproviders.EnergyPortalAccountsMessagePublishingService;
import uk.co.nstauthority.scap.energyportal.WebUserAccountId;
import uk.co.nstauthority.scap.permissionmanagement.RolePermission;
import uk.co.nstauthority.scap.permissionmanagement.TeamMemberTestUtil;
import uk.co.nstauthority.scap.permissionmanagement.TeamMemberViewTestUtil;
import uk.co.nstauthority.scap.permissionmanagement.TeamTestUtil;
import uk.co.nstauthority.scap.permissionmanagement.industry.IndustryTeamRole;
import uk.co.nstauthority.scap.permissionmanagement.regulator.RegulatorTeamRole;

@ExtendWith(MockitoExtension.class)
class TeamMemberRemovalServiceTest {

  @Mock
  TeamMemberService teamMemberService;

  @Mock
  TeamMemberRoleRepository teamMemberRoleRepository;

  @Mock
  EnergyPortalAccountsMessagePublishingService energyPortalAccountsMessagePublishingService;

  @Mock
  EnergyPortalServiceAccessService energyPortalServiceAccessService;

  @InjectMocks
  private TeamMemberRemovalService teamMemberRemovalService;

  @Test
  void removeTeamMember_lastAccessManager_IllegalStateException() {
    var team = TeamTestUtil.Builder().build();
    var user = TeamMemberTestUtil
        .Builder()
        .withRole(RegulatorTeamRole.ACCESS_MANAGER)
        .build();

    when(teamMemberService.getTeamMembers(team)).thenReturn(List.of(user));
    assertThrows(IllegalStateException.class, () -> teamMemberRemovalService.removeTeamMember(team, user));
    verify(energyPortalAccountsMessagePublishingService, never()).publishRemoveUserFromTeam(
        anyLong(),
        any()
    );
    verifyNoInteractions(energyPortalServiceAccessService);
  }

  @Test
  void removeTeamMember_notLastAccessManager_returns() {
    var team = TeamTestUtil.Builder().build();
    var user1 = TeamMemberTestUtil
        .Builder()
        .withRole(RegulatorTeamRole.ACCESS_MANAGER)
        .withWebUserAccountId(1000)
        .build();
    var user2 = TeamMemberTestUtil
        .Builder()
        .withRole(RegulatorTeamRole.ACCESS_MANAGER)
        .withWebUserAccountId(2000)
        .build();

    when(teamMemberService.getTeamMembers(team)).thenReturn(List.of(user1, user2));
    when(teamMemberService.getAllPermissionsForUser(user1.wuaId().id())).thenReturn(List.of(RolePermission.GRANT_ROLES));
    teamMemberRemovalService.removeTeamMember(team, user1);
    verify(teamMemberRoleRepository).findAllByTeamAndWuaId(team, user1.wuaId().id());
    verify(energyPortalAccountsMessagePublishingService).publishRemoveUserFromTeam(
        1000L,
        team.getUuid().toString()
    );
    verifyNoInteractions(energyPortalServiceAccessService);
  }

  @Test
  void removeTeamMember_whenNoMoreRoles_thenRemoveAccess() {
    var team = TeamTestUtil.Builder().build();
    var user1 = TeamMemberTestUtil
        .Builder()
        .withRole(RegulatorTeamRole.ACCESS_MANAGER)
        .withWebUserAccountId(1000)
        .build();
    var user2 = TeamMemberTestUtil
        .Builder()
        .withRole(RegulatorTeamRole.ACCESS_MANAGER)
        .withWebUserAccountId(2000)
        .build();

    when(teamMemberService.getTeamMembers(team)).thenReturn(List.of(user1, user2));
    when(teamMemberService.getAllPermissionsForUser(user1.wuaId().id())).thenReturn(List.of());
    teamMemberRemovalService.removeTeamMember(team, user1);
    verify(teamMemberRoleRepository).findAllByTeamAndWuaId(team, user1.wuaId().id());
    verify(energyPortalAccountsMessagePublishingService).publishRemoveUserFromTeam(
        1000L,
        team.getUuid().toString()
    );
    verify(energyPortalServiceAccessService).removeUser(user1.wuaId().id());
  }

  @Test
  void removeTeamMember_notLastOrganisationAccessManager_returns() {
    var team = TeamTestUtil.Builder().build();
    var user1 = TeamMemberTestUtil
        .Builder()
        .withRole(IndustryTeamRole.ACCESS_MANAGER)
        .withWebUserAccountId(1000)
        .build();
    var user2 = TeamMemberTestUtil
        .Builder()
        .withRole(RegulatorTeamRole.ORGANISATION_ACCESS_MANAGER)
        .withWebUserAccountId(2000)
        .build();

    when(teamMemberService.getTeamMembers(team)).thenReturn(List.of(user1, user2));
    when(teamMemberService.getAllPermissionsForUser(user1.wuaId().id())).thenReturn(List.of(RolePermission.GRANT_ROLES));
    teamMemberRemovalService.removeTeamMember(team, user1);
    verify(teamMemberRoleRepository).findAllByTeamAndWuaId(team, user1.wuaId().id());
    verify(energyPortalAccountsMessagePublishingService).publishRemoveUserFromTeam(
        1000L,
        team.getUuid().toString()
    );
    verifyNoInteractions(energyPortalServiceAccessService);
  }

  @Test
  void onUserCancelledEvent_whenUserInTeams_thenRemoveFromAllTeamsAndRemoveAccess() {
    var firstTeam = TeamTestUtil.Builder().build();
    var secondTeam = TeamTestUtil.Builder().build();
    var firstTeamMember = TeamMemberTestUtil
        .Builder()
        .withRole(RegulatorTeamRole.ACCESS_MANAGER)
        .withWebUserAccountId(1000)
        .build();
    var secondTeamMember = TeamMemberTestUtil
        .Builder()
        .withRole(IndustryTeamRole.ACCESS_MANAGER)
        .withWebUserAccountId(1000)
        .build();
    var firstTeamRoles = List.of(
        TeamMemberRoleTestUtil.Builder().withTeam(firstTeam).withWebUserAccountId(1000).build(),
        TeamMemberRoleTestUtil.Builder().withTeam(firstTeam).withWebUserAccountId(1000).build()
    );
    var secondTeamRoles = List.of(
        TeamMemberRoleTestUtil.Builder().withTeam(secondTeam).withWebUserAccountId(1000).build()
    );
    var allRoles = new ArrayList<>(firstTeamRoles);
    allRoles.addAll(secondTeamRoles);

    when(teamMemberRoleRepository.findAllByWuaId(1000L)).thenReturn(allRoles);
    when(teamMemberService.getTeamMember(firstTeam, new WebUserAccountId(1000L))).thenReturn(firstTeamMember);
    when(teamMemberService.getTeamMember(secondTeam, new WebUserAccountId(1000L))).thenReturn(secondTeamMember);
    when(teamMemberRoleRepository.findAllByTeamAndWuaId(firstTeam, 1000L)).thenReturn(firstTeamRoles);
    when(teamMemberRoleRepository.findAllByTeamAndWuaId(secondTeam, 1000L)).thenReturn(secondTeamRoles);
    when(teamMemberService.getAllPermissionsForUser(1000L))
        .thenReturn(List.of(RolePermission.GRANT_ROLES))
        .thenReturn(List.of());

    teamMemberRemovalService.onUserCancelledEvent(new UserCancelledEvent(1000L));

    verify(teamMemberRoleRepository).deleteAll(firstTeamRoles);
    verify(teamMemberRoleRepository).deleteAll(secondTeamRoles);
    verify(energyPortalAccountsMessagePublishingService).publishRemoveUserFromTeam(
        1000L,
        firstTeam.getUuid().toString()
    );
    verify(energyPortalAccountsMessagePublishingService).publishRemoveUserFromTeam(
        1000L,
        secondTeam.getUuid().toString()
    );
    verify(energyPortalServiceAccessService).removeUser(1000L);
    verify(teamMemberService, never()).getTeamMembers(any());
  }

  @Test
  void onUserCancelledEvent_whenUserInNoTeams_thenDoNothing() {
    when(teamMemberRoleRepository.findAllByWuaId(1000L)).thenReturn(List.of());

    teamMemberRemovalService.onUserCancelledEvent(new UserCancelledEvent(1000L));

    verify(teamMemberRoleRepository, never()).deleteAll(any());
    verifyNoInteractions(
        teamMemberService,
        energyPortalAccountsMessagePublishingService,
        energyPortalServiceAccessService
    );
  }

  @Test
  void getRemoveScreenPageTitle_lastAccessManager_cannotRemoveUserTitle() {
    var teamMemberView = TeamMemberViewTestUtil.Builder().build();

    var title = teamMemberRemovalService.getRemoveScreenPageTitle("TestTeam", teamMemberView, false);
    assertThat(title).isEqualTo("Unable to remove %s from %s".formatted(teamMemberView.getDisplayName(), "TestTeam"));
  }

  @Test
  void getRemoveScreenPageTitle_notLastAccessManager_canRemoveUserTitle() {
    var teamMemberView = TeamMemberViewTestUtil.Builder().build();

    var title = teamMemberRemovalService.getRemoveScreenPageTitle("TestTeam", teamMemberView, true);
    assertThat(title).contains("Are you sure you want to remove");
  }
}
