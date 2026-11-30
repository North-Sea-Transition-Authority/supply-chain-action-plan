package uk.co.nstauthority.scap.scap.contractingperformance;

import java.util.List;
import java.util.Optional;
import org.springframework.data.repository.CrudRepository;
import uk.co.nstauthority.scap.scap.actualtender.activity.ActualTenderActivity;
import uk.co.nstauthority.scap.scap.detail.ScapDetail;

interface ContractingPerformanceRepository extends CrudRepository<ContractingPerformance, Integer> {

  Optional<ContractingPerformance> findByIdAndContractingPerformanceOverview_ScapDetail(Integer id,
                                                                                       ScapDetail scapDetail);

  boolean existsByContractingPerformanceOverview(ContractingPerformanceOverview contractingPerformanceOverview);

  boolean existsByActualTenderActivity(ActualTenderActivity actualTenderActivity);

  void deleteByActualTenderActivity(ActualTenderActivity actualTenderActivity);

  List<ContractingPerformance> getAllByActualTenderActivityIn(List<ActualTenderActivity> activities);

  List<ContractingPerformance> getAllByContractingPerformanceOverview(
      ContractingPerformanceOverview contractingPerformanceOverview);
}
