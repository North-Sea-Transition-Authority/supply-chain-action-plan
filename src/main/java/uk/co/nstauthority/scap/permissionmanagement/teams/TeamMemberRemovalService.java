package uk.co.nstauthority.scap.permissionmanagement.teams;

import java.util.Collection;
import java.util.List;
import java.util.stream.Collectors;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.context.event.EventListener;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import uk.co.fivium.energyportal.starter.accounts.EnergyPortalServiceAccessService;
import uk.co.fivium.energyportal.starter.serviceproviders.EnergyPortalAccountsMessagePublishingService;
import uk.co.nstauthority.scap.energyportal.WebUserAccountId;
import uk.co.nstauthority.scap.permissionmanagement.RolePermission;
import uk.co.nstauthority.scap.permissionmanagement.Team;
import uk.co.nstauthority.scap.permissionmanagement.TeamMember;
import uk.co.nstauthority.scap.permissionmanagement.TeamMemberView;
import uk.co.nstauthority.scap.permissionmanagement.TeamRole;

@Service
public class TeamMemberRemovalService extends TeamMemberPersistenceService {

  public static final String LAST_ACCESS_MANAGER_ERROR_MESSAGE = "Cannot remove the last access manager of a team";

  private static final Logger LOGGER = LoggerFactory.getLogger(TeamMemberRemovalService.class);

  private final TeamMemberService teamMemberService;

  private final TeamMemberRoleRepository teamMemberRoleRepository;

  private final EnergyPortalAccountsMessagePublishingService energyPortalAccountsMessagePublishingService;

  private final EnergyPortalServiceAccessService energyPortalServiceAccessService;

  @Autowired
  TeamMemberRemovalService(
      TeamMemberService teamMemberService,
      TeamMemberRoleRepository teamMemberRoleRepository,
      EnergyPortalAccountsMessagePublishingService energyPortalAccountsMessagePublishingService,
      EnergyPortalServiceAccessService energyPortalServiceAccessService
  ) {
    super(teamMemberRoleRepository);
    this.teamMemberService = teamMemberService;
    this.teamMemberRoleRepository = teamMemberRoleRepository;
    this.energyPortalAccountsMessagePublishingService = energyPortalAccountsMessagePublishingService;
    this.energyPortalServiceAccessService = energyPortalServiceAccessService;
  }

  public void removeTeamMember(Team team, TeamMember teamMember) {
    if (canRemoveTeamMember(team, teamMember)) {
      handleTeamMemberRemoval(team, teamMember);
    } else {
      throw new IllegalStateException(
          "User [%s] cannot be removed from team [%s] as they are the last access manager".formatted(
              teamMember.wuaId(), team.getUuid()));
    }
  }

  @Transactional
  @EventListener(UserCancelledEvent.class)
  public void onUserCancelledEvent(UserCancelledEvent event) {
    var wuaId = new WebUserAccountId(event.wuaId());

    var teamsUserIsMemberOf = teamMemberRoleRepository.findAllByWuaId(wuaId.id())
        .stream()
        .map(TeamMemberRole::getTeam)
        .collect(Collectors.toSet());

    for (Team team : teamsUserIsMemberOf) {
      // there is intentionally no check here to block this removal. If a user is cancelled it's assumed that they cannot
      // sign in to the Energy Portal and manage this team, meaning that it's safe to remove them from this team
      var teamMember = teamMemberService.getTeamMember(team, wuaId);
      handleTeamMemberRemoval(team, teamMember);
      LOGGER.info("Removed user {} from team {}", wuaId.id(), team.getUuid());
    }
  }

  public String getRemoveScreenPageTitle(String teamName, TeamMemberView teamMemberView, boolean canRemoveTeamMember) {
    if (canRemoveTeamMember) {
      return getAskToRemovePageTitleText(teamName, teamMemberView);
    }
    return getUnableToRemovePageTitleText(teamName, teamMemberView);
  }

  String getAskToRemovePageTitleText(String teamName, TeamMemberView teamMemberView) {
    return "Are you sure you want to remove %s from %s?".formatted(teamMemberView.getDisplayName(), teamName);
  }

  String getUnableToRemovePageTitleText(String teamName, TeamMemberView teamMemberView) {
    return "Unable to remove %s from %s".formatted(teamMemberView.getDisplayName(), teamName);
  }

  public boolean canRemoveTeamMember(Team team, TeamMember teamMember) {
    var teamMembers = teamMemberService.getTeamMembers(team);
    var accessManagers = filterAccessManagers(teamMembers);
    return accessManagers.stream().anyMatch(
        tm -> !tm.wuaId().equals(teamMember.wuaId()));
  }

  private void handleTeamMemberRemoval(Team team, TeamMember teamMember) {
    super.removeMemberFromTeam(team, teamMember);

    if (teamMemberService.getAllPermissionsForUser(teamMember.wuaId().id()).isEmpty()) {
      energyPortalServiceAccessService.removeUser(teamMember.wuaId().id());
    }

    energyPortalAccountsMessagePublishingService.publishRemoveUserFromTeam(
        teamMember.wuaId().id(),
        team.getUuid().toString()
    );
  }

  private List<TeamMember> filterAccessManagers(Collection<TeamMember> teamMembers) {
    return teamMembers.stream()
        .filter(teamMember ->
            teamMember
                .roles()
                .stream()
                .map(TeamRole::getRolePermissions)
                .anyMatch(rolePermissions -> rolePermissions.contains(RolePermission.GRANT_ROLES)
                    || rolePermissions.contains(RolePermission.MANAGE_ORGANISATIONS)))
        .toList();
  }
}
