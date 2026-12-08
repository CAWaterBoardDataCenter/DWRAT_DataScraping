import pandas as pd
import numpy as np
import numpy.typing as npt
import pulp
from typing import Dict
import dwrat.preprocessing.demandProcessing as dp

def validateBasins(flows: pd.DataFrame, basin_connectivity: pd.DataFrame) -> None:
    """ Check that the basins in the flow data match the basins in the basin connectivity matrix """

    if flows.index.to_list() != basin_connectivity.index.to_list():
        raise ValueError('The basin connectivity and flow matrix have mismatching basins.')

def getRiparianBasinDemand(riparian: dp.UserGroup, day: str) -> Dict[str, float]:
    """ Generate the basin demand for the riparian linear problem based on the provided date """

    # Validation checks
    if len(riparian.modelDemand) == 0 or riparian.modelDemand.shape[1] == 0:
        raise ValueError(f'It appears that the provided user group is missing a model demand.')

    if day not in riparian.modelDemand.columns.to_list():
        raise ValueError(f'The date provided ({day}) does not have associated model demand data.')

    # Calculate basin-level demand
    # - Basin-wide demand is the sum of user demand upstream of each basin.
    # - 1 x i list of user demand ∙ i x k user connectivity matrix  = 1 x k basin demand matrix
    return riparian.userMatrix.dot(riparian.modelDemand[day]).to_dict()

def initializeRiparianAvailableFlow(basin_connectivity: pd.DataFrame, flows: pd.DataFrame, day: str) -> Dict[str, float]:
    """ Initialize the available flow for the riparian linear problem """

    # Validation checks
    if not basin_connectivity.index.to_list() == flows.index.to_list():
        raise ValueError(f'The provided basin connectivity and flow data have mismatching shapes.')

    if day not in flows.columns.to_list():
        raise ValueError(f'The date provided ({day}) does not have associated flow data.')

    # Calculate the available flow for each basin
    return basin_connectivity.T.dot(flows[day]).to_dict()

def initializeRiparianDownstreamPenalty(basin_connectivity: pd.DataFrame, basins: list) -> pd.Series:
    """ Initialize the downstream penalty for the riparian linear problem """

    # Validation checks
    if not basins == basin_connectivity.index.to_list():
        raise ValueError('The provided basins do not match the basins in the connectivity matrix')

    # Calculate the downstream penalty

    # The purpose of this penalty is to apply an inherent "priority" for upstream sub-basins in a flow path
    # This helps prevent the optimization routine from satisfying downstream demands first 
    
    # However, if there is only one sub-basin in a flow path, this penalty formulation zeroes out the optimization equation
    # Therefore, it is unnecessary in that situation


    # Check the length of 'basins'
    # If it has multiple basins, calculate penalties based on the number of upstream sub-basins
    if np.count_nonzero(basins) > 1:
        return basin_connectivity.T.sum(axis=1).divide(np.count_nonzero(basins))

        # With this formulation, having more upstream sub-basins results in a larger penalty for a sub-basin

        # The transpose of 'basin_connectivity' is an upstream connectivity matrix,
        # where a '1' indicates that the column sub-basin is upstream of the row sub-basin

        # Summing across the columns of this upstream matrix gives the total number 
        # of upstream sub-basins for each sub-basin (inclusive of itself)

        # Then, dividing by the total number of sub-basins gives a value between 0 and 1
        # (and having more upstream sub-basins increases the numerator)

    else:
        return basin_connectivity.T.sum(axis=1).multiply(0)

        # If there is only one sub-basin in a flow path, the normal penalty formulation results in 
        # the expression "1 / 1", giving a penalty of 1
        
        # In the riparian objective function, "sum(user_allocations) - sum(penalties)", this causes
        # the allocations expression to equal the penalties expression exactly, changing the objective
        # function into "MAXIMIZE 0"

        # The result is that no riparian allocations occur


        # NOTE
        # We could just write `return 0` for this conditional block, but there would be some problems later on

        # The expression above returns a penalty of 0, but it maintains the same formatting as the regular formulation
        # (e.g., the index is preserved)


def getRiparianAllocations(riparian: dp.UserGroup, basin_proportions_list: npt.ArrayLike,
        basins: list, day: str) -> tuple[Dict[str, pulp.LpVariable], Dict[str, pulp.LpVariable]]:
    """ Generate the user and upstream allocations for the riparian linear problem """

    # Validation checks
    if not basins == riparian.connectivityMatrix.index.to_list():
        raise ValueError('There is a mismatch in basins between the provided list of basins and the user group connectivity matrix.')

    if not day in riparian.modelDemand.columns.to_list():
        raise ValueError('There is no demand data for the provided date. Please check that the modeling periods match.')

    # User Allocation:
    user_allocation_list = np.multiply(np.dot(basin_proportions_list.T,riparian.userMatrix),riparian.modelDemand[day].values)

    # Upstream Allocation:
    upstream_allocation_list = np.dot(riparian.connectivityMatrix.to_numpy(), user_allocation_list)

    # Convert the user and upstream allocations to dictionaries
    user_allocation_dict = {ru: ua for ru,ua in zip(riparian.users, user_allocation_list)}
    upstream_allocation_dict = {basins[k]: upstream_allocation_list[k] for k in range(len(basins))}

    return user_allocation_dict, upstream_allocation_dict

def addRiparianObjectiveFunction(
        riparian_lp: pulp.LpProblem,
        riparian: dp.UserGroup,
        user_allocation: Dict[str, pulp.LpVariable],
        basin_proportions: Dict[str, pulp.LpVariable],
        downstream_penalty: pd.Series,
        day: str,
        basins: list
) -> Dict[str, float]:
    """ Add the objective function to the riparian linear problem """

    # Validation checks
    if not basins == downstream_penalty.index.to_list():
        raise ValueError('The basins provided do not match the basins in the downstream penalty.')

    if set(riparian.users) != set(user_allocation.keys()):
        raise ValueError('The list of users in the provided user group does not match the users in the user allocations')

    # Get the basin demand for the given date
    basin_demand = getRiparianBasinDemand(riparian, day)

    # Create list of user allocations
    user_allocations = [user_allocation[user] for user in riparian.users]

    # Calculate the basin penalties
    basin_penalties = [
        basin_proportions[basin] * downstream_penalty[basin] * basin_demand[basin]
        for basin in basins
    ]

    # Add the objective function to the linear problem
    riparian_lp += pulp.lpSum(user_allocations) - pulp.lpSum(basin_penalties)

    return basin_demand

def addRiparianConstraints(
        riparian_lp: pulp.LpProblem,
        upstream_allocation: Dict[str, pulp.LpVariable],
        basin_connectivity: pd.DataFrame,
        basin_proportions: Dict[str, pulp.LpVariable],
        flows: pd.DataFrame,
        day: str,
        basins: list
) -> None:
    """ Add constraints to the riparian linear problem """

    # Validation check
    if not basins == list(basin_proportions.keys()):
        raise ValueError('There is a mismatch between the provided basins and the basin proportion keys.')

    # Initialize available flow for the given date
    available_flow = initializeRiparianAvailableFlow(basin_connectivity, flows, day)

    # Validation check
    if not basins == list(available_flow.keys()):
        raise ValueError('There is a mismatch between the provided basins and the available flow keys.')

    # Add constraints for each basin
    for k in basins:
        # Mass balance constraint
        riparian_lp += upstream_allocation[k] <= available_flow[k]

        # Downstream basins for each basin based on connectivity
        downstream_basins = list(basin_connectivity.index[basin_connectivity[k]==1])

        for j in downstream_basins:
            # Proportionality constraint
            # - Upstream basin's proportion cannot exceed any downstream basins
            # - Need k by i downstream proportions matrix
            riparian_lp += basin_proportions[j] <= basin_proportions[k]

def buildRiparianLinearProblem(
        riparian: dp.UserGroup,
        basin_connectivity: pd.DataFrame,
        flows: pd.DataFrame,
        downstream_penalty: pd.Series,
        basins: list,
        day: str
) -> tuple[pulp.LpProblem, Dict[str, pulp.LpVariable], Dict[str, float]]:
    """ Build the riparian linear problem """

    # Validation check
    if len(riparian.users) < 1:
        raise ValueError('The provided user group has no users. Please check that the user group is initialized correctly.')

    # Define the riparian linear problem
    riparian_lp = pulp.LpProblem('RiparianAllocation', pulp.LpMaximize)

    # Define the decision variables
    basin_proportions = pulp.LpVariable.dicts('Proportions',basins,0,1,cat='Continuous')

    # Convert dictionary of decision variables to an array
    basin_proportions_list = np.array(list(basin_proportions.values()))

    # Get user and upstream allocations
    user_allocation, upstream_allocation = getRiparianAllocations(riparian, basin_proportions_list, basins, day)

    # Define and add the objective function
    basin_demand = addRiparianObjectiveFunction(
        riparian_lp,
        riparian,
        user_allocation,
        basin_proportions,
        downstream_penalty,
        day,
        basins
    )

    # Define and add the constraints
    addRiparianConstraints(
        riparian_lp,
        upstream_allocation,
        basin_connectivity,
        basin_proportions,
        flows,
        day,
        basins
    )

    return riparian_lp, basin_proportions, basin_demand

def printRiparianModelingOutputs(
        riparian_lp: pulp.LpProblem,
        basin_proportions: Dict[str, pulp.LpVariable],
        basin_demand: Dict[str, float],
        basins: list
) -> None:
    """ Print the results of the riparian linear problem optimization """

    # Validation check
    if not basins == list(basin_demand.keys()):
        raise ValueError('There is a mismatch between the provided basins and the basin demand keys.')

    # Print the status of the linear problem
    print('Status: ', pulp.LpStatus[riparian_lp.status])

    # Print the values of the decision variables
    for v in riparian_lp.variables():
        print(v.name, '=', v.varValue)

    # Print the value of the objective function
    print('Objective = ', pulp.value(riparian_lp.objective))

    # Calculate total basin allocations
    basin_allocation = []
    for k, basin in enumerate(basins):
        basin_allocation.append(basin_proportions[basin].value() * basin_demand[basin])

    # Print the total basin allocations
    print('Basin Total Allocations', basin_allocation)

def populateRiparianBasinProportions(
        basin_proportions: Dict[str, pulp.LpVariable],
        riparianBasinProportions: pd.DataFrame,
        basins: list,
        day: str
):
    """ Populate the riparian basin proportions """

    # Validation checks
    if riparianBasinProportions.empty:
        raise ValueError('The provided riparian basin proportions is empty. Please ensure it is correctly initialized in the user group.')

    if not basins == riparianBasinProportions.index.to_list():
        raise ValueError('There is a mismatch between the provided basins and the riparian basin proportions index.')

    if not day in riparianBasinProportions.columns.to_list():
        raise ValueError(f'There is no column in the riparian basin proportions for the provided date ({day}).')

    # Update the dataframe with the basin proportions for the given date
    for k in basins:
        riparianBasinProportions.loc[k,[day]] = basin_proportions[k].varValue

def calculateRiparianOutputs(
        riparian: dp.UserGroup,
        riparianBasinProportions: pd.DataFrame,
        dates: list,
        basins: list
) -> tuple[pd.DataFrame, pd.DataFrame, npt.ArrayLike]:
    """ Calculate the riparian user and basin allocations as well as the basin proportion matrix """

    # Validation checks
    if not basins == riparian.connectivityMatrix.index.to_list():
        raise ValueError('There is a mismatch in basins between the provided list of basins and the user group connectivity matrix.')

    if not np.array_equal(dates, riparian.modelDemand.columns.to_list()):
        raise ValueError('There is a mismatch in dates between the provided list of dates and the user group model demand.')

    # Create the basin proportion matrix
    basin_proportion_matrix = createBasinProportionMatrix(riparianBasinProportions)

    # Calculate the user allocations
    riparianUserAllocations, rip_user_allocations_matrix = calculateRiparianUserAllocations(
        riparian,
        basin_proportion_matrix,
        dates
    )

    # Aggregate the user allocations to obtain the basin allocations
    riparianBasinAllocations = aggregateRiparianBasinAllocations(
        riparian,
        rip_user_allocations_matrix,
        dates,
        basins
    )

    return riparianUserAllocations, riparianBasinAllocations, basin_proportion_matrix

def createBasinProportionMatrix(riparian_basin_proportions: pd.DataFrame) -> npt.ArrayLike:
    """ Convert the riparian basin proportions into an array """

    # Validation check
    if riparian_basin_proportions.empty:
        raise ValueError('The provided riparian basin proportions dataframe is empty. Please ensure the dataframe is initialized correctly.')

    # Sort the index and columns
    riparian_basin_proportions.sort_index(axis='index', inplace=True)
    riparian_basin_proportions.sort_index(axis='columns', inplace=True)

    # Convert to a numpy array
    return np.array(riparian_basin_proportions)

def calculateRiparianUserAllocations(
        riparian: dp.UserGroup,
        basin_proportion_matrix: npt.ArrayLike,
        dates: list
) -> tuple[pd.DataFrame, npt.ArrayLike]:
    """ Calculate the user allocations """

    # Validation checks
    if not np.array_equal(dates, riparian.modelDemand.columns.to_list()):
        raise ValueError('There is a mismatch in dates between the provided list of dates and the user group model demand.')

    if not len(riparian.users) > 0:
        raise ValueError('The user group has no users. Please ensure the user group is being initialized correctly.')

    if not len(riparian.userMatrix.index.to_list()) > 0:
        raise ValueError("The user group's userMatrix has no users. Please ensure the user group is being initialized correctly.")

    # Transpose the user matrix (align with basin proportions)
    user_matrix = riparian.userMatrix.to_numpy().transpose()

    # Get model demand data
    model_demand = riparian.modelDemand.to_numpy()

    # Calculate the allocation matrix
    allocation_matrix = np.dot(user_matrix, basin_proportion_matrix)

    # Apply model demand to the allocation matrix
    riparian_user_allocations = allocation_matrix * model_demand

    # Convert the user allocations to a dataframe
    riparian_user_allocations_df = pd.DataFrame(
        riparian_user_allocations,
        columns=dates,
        index=riparian.users
    )
    riparian_user_allocations_df.index.name = 'USER'

    return riparian_user_allocations_df, np.array(riparian_user_allocations_df)

def aggregateRiparianBasinAllocations(
        riparian: dp.UserGroup,
        riparian_user_allocations_matrix: npt.ArrayLike,
        dates: list,
        basins: list
) -> pd.DataFrame:
    """ Aggregate the user allocations into basin-level allocations for each date """

    # Validation checks
    if not basins == riparian.connectivityMatrix.index.to_list():
        raise ValueError('There is a mismatch in basins between the provided list of basins and the user group connectivity matrix.')

    if not np.array_equal(dates, riparian.modelDemand.columns.to_list()):
        raise ValueError('There is a mismatch in dates between the provided list of dates and the user group model demand.')

    if not len(riparian.users) > 0:
        raise ValueError('The user group has no users. Please ensure the user group is being initialized correctly.')

    if not len(riparian_user_allocations_matrix) > 0:
        raise ValueError('The provided riparian user allocation matrix has no elements.')

    # Aggregate basin riparian allocations
    user_matrix = riparian.userMatrix.to_numpy()
    basin_allocations = np.dot(user_matrix, riparian_user_allocations_matrix)

    # Convert basin allocations to a dataframe
    riparian_basin_allocations = pd.DataFrame(
        basin_allocations,
        columns=dates,
        index=basins
    )
    riparian_basin_allocations.index.name = 'BASIN'

    return riparian_basin_allocations

def calculateNetAvailableFlow(
        riparian: dp.UserGroup,
        basin_connectivity: pd.DataFrame,
        flows: pd.DataFrame,
        basin_proportion_matrix: npt.ArrayLike,
        dates: list,
        basins: list
) -> pd.DataFrame:
    """ Calculate the net available flow """

    # Validation checks
    if not basins == riparian.connectivityMatrix.index.to_list():
        raise ValueError('There is a mismatch in basins between the provided list of basins and the user group connectivity matrix.')

    if not np.array_equal(dates, riparian.modelDemand.columns.to_list()):
        raise ValueError('There is a mismatch in dates between the provided list of dates and the user group model demand.')

    if not len(riparian.users) > 0:
        raise ValueError('The user group has no users. Please ensure the user group is being initialized correctly.')

    if basin_connectivity.empty:
        raise ValueError('The provided basin connectivity matrix has no data. Please ensure it is initialized correctly.')

    if flows.empty:
        raise ValueError('The provided flows matrix has no data. Please ensure it is initialized correctly.')

    if not len(basin_proportion_matrix) > 0:
        raise ValueError('The provided basin proportion matrix has no elements. Please ensure it is initialized correctly.')


    # To calculate the remaining available flow in these sub-basins, we need to assess the riparian allocation results

    # If a sub-basin did not have enough water for its riparian users, there wouldn't be any water available there for appropriative users

    # Similarly, if a sub-basin does not have enough water, all of its upstream sub-basins should also have no remaining water available

    # Based on this assessment of shortages, we'll identify sub-basins that still have flow available
    # (The ones where riparian demands were completely met)

    # To perform the appropriative optimization correctly, our "Available Flow" matrix will actually require cumulative flows for each sub-basin
    # That is, in an entry for a given sub-basin, available flow from its upstream sub-basins will also be included in its value 

    # In those sub-basins that were not shorted, we'll remove the riparian users' demands, and that will give the flow available to appropriative users


    # Calculate the matrix of shorted basins
    rip_short_basins_matrix = calculateRiparianShortedBasins(
        riparian,
        basin_proportion_matrix,
        dates
    )

    # Adjust basin connectivity for basins with shortages
    rip_short_basins_matrix = adjustRiparianShortedBasinsConnectivity(
        rip_short_basins_matrix,
        basin_connectivity
    )


    # Recalculate cumulative flow matrix
    cumulative_flow_matrix_new = calculateCumulativeFlow(
        basin_connectivity,
        flows,
        rip_short_basins_matrix,
        dates
    )


    # Recalculate user allocations excluding shorted basins
    rip_user_allocations_matrix_new = calculateUserAllocationWithoutShortage(
        riparian,
        rip_short_basins_matrix
    )

    # Recalculate upstream allocations excluding shorted basins
    rip_upstream_allocations_matrix_new = calculateUpstreamAllocationWithoutShortage(
        riparian,
        rip_user_allocations_matrix_new
    )

    # Generate and return the net available flow
    return generateAvailableFlow(
        cumulative_flow_matrix_new,
        rip_upstream_allocations_matrix_new,
        basins,
        dates
    )

def calculateRiparianShortedBasins(
        riparian: dp.UserGroup,
        basin_proportion_matrix: npt.ArrayLike,
        dates: list
) -> npt.ArrayLike:
    """ Calculate the shorted basins for each date """

    # Validation checks
    if not np.array_equal(dates, riparian.modelDemand.columns.to_list()):
        raise ValueError('There is a mismatch in dates between the provided list of dates and the user group model demand.')

    if not len(riparian.users) > 0:
        raise ValueError('The user group has no users. Please ensure the user group is being initialized correctly.')

    if not len(basin_proportion_matrix) > 0:
        raise ValueError('The provided basin proportion matrix has no elements. Please ensure it is initialized correctly.')

    # Initialize a shorted basin matrix [n x m]
    # (one row per sub-basin and one column per date)
    rip_short_basins_matrix = np.zeros(basin_proportion_matrix.shape)


    # Calculate a matrix of demands for each sub-basin
    basinDemands = riparian.userMatrix.dot(riparian.modelDemand)

    # 'userMatrix' is an [n x u] matrix that has one row per basin and one column per water right
    # There are zeroes and ones, with ones indicating that a water right is present in a basin 
    # 'modelDemand' is a [u x m] matrix that has one row per water right and one column per date in the model run
    # The demands for each month and user are listed in this variable
    # The result of the matrix multiplication is an [n x m], with one row per basin and one column per date
    # The total demands in each sub-basin for each year-month pair are stored within 'basinDemands'


    # Loop over each basin and date
    for k, basin in enumerate(basin_proportion_matrix):
        for i, date in enumerate(dates):
            # Calculate demand for the current basin and date
            demand = basinDemands.iloc[k, i]

            # Checking if the basin is shorted
            if basin_proportion_matrix[k][i] < 1 and demand > 0:
                rip_short_basins_matrix[k][i] = 0
            else:
                rip_short_basins_matrix[k][i] = 1

    return rip_short_basins_matrix

def adjustRiparianShortedBasinsConnectivity(
        rip_short_basins_matrix: npt.ArrayLike,
        basin_connectivity: pd.DataFrame
) -> npt.ArrayLike:
    """ 
    Adjust the shorted basins matrix 

    Each row of this matrix corresponds to a different sub-basin, while each column corresponds to a different date
    
    Initially, the matrix has zeros and ones based on whether an individual basin was shorted
    However, if a basin is shorted (i.e., it has a "0" in the matrix), its upstream sub-basins should also be marked as "shorted"

    This function checks the upstream basins of each shorted basin (separately for each individual year-month)
    It replaces their values in the matrix with "0" (to match the shorted basin)

    Basically, if a basin was shorted, its upstream basins should be shorted too
    """

    # Validation checks
    if len(rip_short_basins_matrix) < 1:
        raise ValueError('The provided riparian shortage basin matrix is empty. Please ensure it is initialized correctly.')

    if basin_connectivity.empty:
        raise ValueError('The provided basin connectivity matrix is empty. Please ensure it is initialized correctly.')

    # Loop through the shorted basins matrix

    # Iterate through each date (corresponding to different columns in 'rip_short_basins_matrix')
    for j, matCol in enumerate(rip_short_basins_matrix.T):

        # 'matCol' contains a column of 'rip_short_basins_matrix'
        # Each element corresponds to one of the sub-basins for that particular year-month pair

        # Iterate through each basin in this array
        for k, basin in enumerate(matCol):

            # If the basin is shorted, check its connecting basins
            
            # For this month, if this basin has a zero in the matrix, it was shorted to some extent
            if rip_short_basins_matrix[k][j] == 0:

                # Look for sub-basins that are upstream of this basin
                # Make sure they have zero for this month in 'rip_short_basins_matrix' too

                # Iterate through each row of the transposed connectivity matrix
                # 'basin_connectivity' gives the downstream sub-basins for each row sub-basin (wherever there's a 1)
                # When transposed, it gives the upstream sub-basins for each row sub-basin (wherever there's a 1)
                for i, connectivity in enumerate(basin_connectivity.to_numpy().T[k]):
                    # If a basin is upstream of a shorted basin, mark it as shorted too
                    if connectivity == 1:
                        rip_short_basins_matrix[i][j] = 0

    return rip_short_basins_matrix

def calculateCumulativeFlow(
        basin_connectivity: pd.DataFrame,
        flows: pd.DataFrame,
        rip_short_basins_matrix: npt.ArrayLike,
        dates: list
) -> npt.ArrayLike:
    """ Calculate the cumulative flow for each basin """

    # Validation checks
    if flows.empty:
        raise ValueError('The provided flows dataframe is empty. Please ensure it is initialized correctly.')

    if basin_connectivity.empty:
        raise ValueError('The provided basin connectivity matrix is empty. Please ensure it is initialized correctly.')

    if len(rip_short_basins_matrix) < 1:
        raise ValueError('The provided shortage basins matrix has no elements. Please ensure it is initialized correctly.')

    if not np.array_equal(dates, flows.columns.to_list()):
        raise ValueError('There is a mismatch between the provided dates and the dates in the flows dataframe.')

    # Calculate cumulative flow 
    return np.dot(basin_connectivity.to_numpy().T, np.array(flows[dates].values * rip_short_basins_matrix))

    # 'Flow * rip_short_basins_matrix' will give flow values only in non-shorted basins' flow paths
    # (Shorted basins will have values of zero)
    # 
    # The transposed connectivity matrix will apply these flows to each sub-basin, 
    # while also account for flow values from a sub-basin's upstream basins
    # 
    # That means that, for each non-shorted sub-basin, we'll have the total flow generated in that basin, 
    # plus the generated flows in its upstream sub-basins
    # 
    # (Shorted basins will have values of zero, which makes sense since all flow in that path was allocated)

def calculateUserAllocationWithoutShortage(
        riparian: dp.UserGroup,
        rip_short_basins_matrix: npt.ArrayLike
) -> npt.ArrayLike:
    """ Calculate user allocations excluding shorted basins """

    # Validation checks
    if len(riparian.users) < 1:
        raise ValueError('The provided user group has no users. Please ensure the user group is initialized correctly.')

    if len(rip_short_basins_matrix) < 1:
        raise ValueError('The provided shortage basins matrix has no elements. Please ensure it is initialized correctly.')

    # Recalculate user allocations excluding the shorted basins 
    return np.dot(riparian.userMatrix.to_numpy().T, rip_short_basins_matrix) * riparian.modelDemand.to_numpy()
  
    # In shorted basins, there is not enough flow to meet all riparian demands
    # But in non-shorted basins, there is
    #
    # When calculating the remaining available flow in a non-shorted basin, 
    # we need to know the total riparian demand in that basin
    #
    # That is the purpose of this computation
    # 
    # Side Note: This is an element-wise operation in the very last step of the `return` operation, not matrix multiplication
    #            (when multiplying by 'riparian.modelDemand.to_numpy()')

def calculateUpstreamAllocationWithoutShortage(
        riparian: dp.UserGroup,
        rip_user_allocations_matrix: npt.ArrayLike
) -> npt.ArrayLike:
    """ Calculate upstream allocations excluding shorted basins """

    # Validation checks
    if len(riparian.users) < 1:
        raise ValueError('The provided user group has no users. Please ensure the user group is initialized correctly.')

    if len(rip_user_allocations_matrix) < 1:
        raise ValueError('The provided user allocation matrix has no elements. Please ensure it is initialized correctly.')

    # Recalculate upstream allocation excluding the shorted basins
    return np.dot(riparian.connectivityMatrix.to_numpy(), rip_user_allocations_matrix)
  
    # For each non-shorted sub-basin, we need the flow available in that sub-basin,
    # inclusive of its upstream sub-basins' flows
    #
    # Similarly, we need the demands in these non-shorted sub-basins,
    # as well as the demands of riparian users in upstream sub-basins
    #
    # The difference between these two matrices will give the cumulative available flow
    # for each sub-basin after riparian allocations are complete 
    # (Leftover flow can go to appropriative users)
    # (Shorted basins have no flow available in them, nor in their upstream sub-basins, 
    #  so we have them as zero in all these steps)

def generateAvailableFlow(
        cumulative_flow_matrix: npt.ArrayLike,
        rip_upstream_allocations_matrix: npt.ArrayLike,
        basins: list,
        dates: list
):
    """ Generate the available flow based on cumulative flow and upstream allocations """

    # Validation checks
    if len(basins) < 1:
        raise ValueError('The provided list of basins has no elements. Please ensure it is initialized correctly.')

    if len(dates) < 1:
        raise ValueError('The provided list of dates has no elements. Please ensure it is initialized correctly.')

    if len(cumulative_flow_matrix) < 1:
        raise ValueError('The provided cumulative flow matrix has no elements. Please ensure it is initialized correctly.')

    if len(rip_upstream_allocations_matrix) < 1:
        raise ValueError('The provided upstream allocation has no elements. Please ensure it is initialized correctly.')

    # Generate the available flow - the leftover of the cumulative flow matrix after allocations are subtracted
    availableFlow = pd.DataFrame(
        cumulative_flow_matrix - rip_upstream_allocations_matrix,
        index=basins,
        columns=dates
    )
    availableFlow.index.name = 'BASIN'
    
    # 'availableFlow' contains cumulative values for each sub-basin
    
    # The total flow generated in each sub-basin (and their upstream sub-basins)
    # minus the total demand in each sub-basin (and their upstream sub-basins)
    
    # For basins with shortages, we know that they have zero leftover flows
    # (including in their upstream basins)
    
    # For basins that were not short on flow, we calculated the total cumulative
    # flow generated as well as the total cumulative riparian demand 
    
    # 'cumulative_flow_matrix' and 'rip_upstream_allocations_matrix'  
    # reflect these circumstances for both shorted and non-shorted basins

    return availableFlow
