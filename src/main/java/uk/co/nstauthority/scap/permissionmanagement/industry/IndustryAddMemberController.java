package uk.co.nstauthority.scap.permissionmanagement.industry;

import static org.springframework.web.servlet.mvc.method.annotation.MvcUriComponentsBuilder.on;

import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Controller;
import org.springframework.validation.BindingResult;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.ModelAttribute;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.servlet.ModelAndView;
import uk.co.nstauthority.scap.configuration.SamlProperties;
import uk.co.nstauthority.scap.controllerhelper.ControllerHelperService;
import uk.co.nstauthority.scap.endpointvalidation.annotations.HasAnyPermissionForTeam;
import uk.co.nstauthority.scap.endpointvalidation.annotations.IsMemberOfTeam;
import uk.co.nstauthority.scap.energyportal.EnergyPortalUserService;
import uk.co.nstauthority.scap.mvc.ReverseRouter;
import uk.co.nstauthority.scap.permissionmanagement.AddTeamMemberForm;
import uk.co.nstauthority.scap.permissionmanagement.RolePermission;
import uk.co.nstauthority.scap.permissionmanagement.TeamId;
import uk.co.nstauthority.scap.permissionmanagement.teams.AddMemberController;
import uk.co.nstauthority.scap.permissionmanagement.teams.AddTeamMemberValidator;
import uk.co.nstauthority.scap.permissionmanagement.teams.TeamService;

@Controller
@IsMemberOfTeam(allowRegulatorAccess = true)
@RequestMapping("/permission-management/industry/{teamId}")
@HasAnyPermissionForTeam(allowRegulatorAccess = true, permissions = RolePermission.MANAGE_ORGANISATIONS)
class IndustryAddMemberController extends AddMemberController {

  private final TeamService teamService;

  @Autowired
  IndustryAddMemberController(SamlProperties samlProperties,
                              ControllerHelperService controllerHelperService,
                              AddTeamMemberValidator addTeamMemberValidator,
                              EnergyPortalUserService energyPortalUserService,
                              TeamService teamService) {
    super(
        samlProperties,
        controllerHelperService,
        addTeamMemberValidator,
        energyPortalUserService
    );
    this.teamService = teamService;
  }

  @GetMapping("/add-member")
  ModelAndView renderAddTeamMember(@PathVariable("teamId") TeamId teamId) {
    teamService.getIndustryTeam(teamId); // Will 404 if invalid or non industry teamId provided
    var form = new AddTeamMemberForm();
    return getAddTeamMemberModelAndView(form)
        .addObject(
            "backLinkUrl",
            ReverseRouter.route(on(IndustryTeamMemberController.class).renderMemberList(teamId))
        );
  }

  @PostMapping("/add-member")
  public ModelAndView addMemberToTeamSubmission(@PathVariable("teamId") TeamId teamId,
                                                @ModelAttribute("form") AddTeamMemberForm form,
                                                BindingResult bindingResult) {
    teamService.getIndustryTeam(teamId); // Will 404 if invalid or non industry teamId provided
    return super.addMemberToTeamSubmission(teamId,
        form,
        bindingResult,
        IndustryAddRolesController.class)
        .addObject(
            "backLinkUrl",
            ReverseRouter.route(on(IndustryTeamMemberController.class).renderMemberList(teamId))
        );
  }
}
