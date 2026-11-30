package uk.co.nstauthority.scap.scap.plannedtender.activity;

import java.util.List;
import java.util.Optional;
import org.springframework.data.repository.CrudRepository;
import uk.co.nstauthority.scap.scap.detail.ScapDetail;
import uk.co.nstauthority.scap.scap.plannedtender.PlannedTender;

public interface PlannedTenderActivityRepository extends CrudRepository<PlannedTenderActivity, Integer> {

  Optional<PlannedTenderActivity> findByIdAndPlannedTender_ScapDetail(Integer id, ScapDetail scapDetail);

  List<PlannedTenderActivity> findAllByPlannedTender(PlannedTender plannedTender);

}
