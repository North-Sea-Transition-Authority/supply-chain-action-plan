package uk.co.nstauthority.scap.permissionmanagement.teams;

import java.util.ArrayList;
import java.util.Set;
import java.util.stream.Collectors;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import uk.co.fivium.energyportal.starter.accounts.EnergyPortalServiceAccessService;
import uk.co.fivium.energyportal.starter.serviceproviders.EnergyPortalAccountsMessagePublishingService;
import uk.co.nstauthority.scap.permissionmanagement.Team;

@Service
public class TeamMemberRoleService {

  private final TeamMemberRoleRepository teamMemberRoleRepository;
  private final EnergyPortalAccountsMessagePublishingService energyPortalAccountsMessagePublishingService;
  private final TeamMemberService teamMemberService;
  private final EnergyPortalServiceAccessService energyPortalServiceAccessService;

  @Autowired
  public TeamMemberRoleService(
      TeamMemberRoleRepository teamMemberRoleRepository,
      EnergyPortalAccountsMessagePublishingService energyPortalAccountsMessagePublishingService,
      TeamMemberService teamMemberService,
      EnergyPortalServiceAccessService energyPortalServiceAccessService
  ) {
    this.teamMemberRoleRepository = teamMemberRoleRepository;
    this.energyPortalAccountsMessagePublishingService = energyPortalAccountsMessagePublishingService;
    this.teamMemberService = teamMemberService;
    this.energyPortalServiceAccessService = energyPortalServiceAccessService;
  }

  /**
   * Updates the team roles held by a user within a team, adding or removing their access to the Energy Portal
   * service (EPAS) as their overall role count transitions to or from zero.
   *
   * <p>This method performs no validation of the roles or user itself. Callers must validate that an access
   * manager remains in the team - as {@code IndustryTeamMemberEditRolesValidator} and
   * {@code RegulatorTeamMemberEditRolesValidator} do - except when calling in response to an EPAS EPMQ message
   * (see {@code TeamRolesUpdateHandler}).
   *
   * @param team the team the roles are being updated for
   * @param wuaId the web user account ID of the user whose roles are being updated
   * @param roles the complete set of roles the user should hold within the team after this update
   */
  @Transactional
  public void updateUserTeamRoles(Team team, long wuaId, Set<String> roles) {
    var isNewUser = teamMemberService.getAllPermissionsForUser(wuaId).isEmpty();

    // Clear user's existing roles
    teamMemberRoleRepository.deleteAllByTeamAndWuaId(team, wuaId);

    var teamMemberRoles = new ArrayList<TeamMemberRole>();

    // Create new roles based on role selection
    roles.forEach(role -> {
      var teamMemberRole = new TeamMemberRole();
      teamMemberRole.setTeam(team);
      teamMemberRole.setWuaId(wuaId);
      teamMemberRole.setRole(role);
      teamMemberRoles.add(teamMemberRole);
    });

    if (isNewUser) {
      energyPortalServiceAccessService.addUser(wuaId);
    }

    teamMemberRoleRepository.saveAll(teamMemberRoles);

    if (teamMemberRoleRepository.findAllByWuaId(wuaId).isEmpty()) {
      energyPortalServiceAccessService.removeUser(wuaId);
    }

    energyPortalAccountsMessagePublishingService.publishUsersRolesForTeam(
        wuaId,
        team.getUuid().toString(),
        team.getTeamType().name(),
        roles
    );
  }

  @Transactional
  public void deleteUsersInTeam(Team team) {
    var wuaIds = teamMemberRoleRepository.findAllByTeam(team).stream().map(TeamMemberRole::getWuaId).collect(Collectors.toSet());
    wuaIds.forEach(
        wuaId -> energyPortalAccountsMessagePublishingService.publishRemoveUserFromTeam(
            wuaId,
            String.valueOf(team.getUuid())
        )
    );
    teamMemberRoleRepository.deleteAllByTeam(team);

    var teamMemberRoles = teamMemberRoleRepository.findAllByWuaIdIn(wuaIds);

    wuaIds.forEach(
        wuaId -> {
          if (teamMemberRoles.stream().noneMatch(teamMemberRole -> teamMemberRole.getWuaId().equals(wuaId))) {
            energyPortalServiceAccessService.removeUser(wuaId);
          }
        }
    );
  }
}
