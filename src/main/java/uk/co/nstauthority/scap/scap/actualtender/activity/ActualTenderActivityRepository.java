package uk.co.nstauthority.scap.scap.actualtender.activity;

import java.util.List;
import java.util.Optional;
import org.springframework.data.repository.CrudRepository;
import uk.co.nstauthority.scap.scap.actualtender.ActualTender;
import uk.co.nstauthority.scap.scap.detail.ScapDetail;

interface ActualTenderActivityRepository extends CrudRepository<ActualTenderActivity, Integer> {

  Optional<ActualTenderActivity> findByIdAndActualTender_ScapDetail(Integer id, ScapDetail scapDetail);

  List<ActualTenderActivity> findAllByActualTender(ActualTender actualTender);

  List<ActualTenderActivity> findAllByActualTenderAndContractStage(ActualTender actualTender, ContractStage contractStage);

  Optional<ActualTenderActivity> findFirstByActualTender(ActualTender actualTender);
}
