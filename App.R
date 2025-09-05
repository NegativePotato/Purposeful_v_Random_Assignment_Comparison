#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(ggplot2)
library(pracma)
library(readxl)
library(dplyr)
library(ggrepel)
library(gtools)
library(car)
library(bslib)

# Change that when uploading!! 
# top_dir <- '/Users/freya/My Drive/Post-Doc ShawnLab/Seminars/2025_09_03_ESCOP/Poster/RG Sella Simulations'
# data_dir <- top_dir
# fig_dir <- top_dir
# rg_mot_raw.df <- read.csv(file.path(data_dir, 'rg-feasibility_MOT_detailed_graph_dataset_2022-08-25_C.csv'))
# rg_mot.df <- rg_mot_raw.df %>% 
#   filter(prepost == "pre") %>% 
#   select(subjectId, group_str, numAttendDots, correct) %>% 
#   filter(numAttendDots >= 3) %>%
#   group_by(subjectId, group_str) %>% 
#   dplyr::summarise(task_perf = mean(correct)) %>% 
#   arrange(group_str, subjectId)
app_dir <- '/Users/freya/My Drive/Post-Doc ShawnLab/Seminars/2025_09_03_ESCOP/Purposeful_v_Random_Assignment_Comparison'
# write.csv(x = rg_mot.df, file = file.path(app_dir, 'mot_default_data.csv'))
mot_default_data.df <- read.csv(file.path(app_dir, 'mot_default_data.csv'))
mot_default.plot <- readRDS(file = file.path(app_dir, 'mot_rg_varmin_diff_act_ctrl_v2_10000.rds'))

# FUNCTIONS
make_df_for_varmin <- function(df, n_groups) {
  # one column in df should be named "subjectID"
  for_varmin.df <- df %>% 
    ungroup() %>%
    mutate(Participant = 1:n(), 
           NumberOfGroups = c(n_groups, rep(NA, n()-1)), 
           Allocation = c(1, rep(NA, n()-1))) %>% 
    relocate(Participant, NumberOfGroups, Allocation, subjectId)
  return(for_varmin.df)
}

group_number_to_str <- function(group_nbr_arr) {
  group_str_arr <- case_when(
    group_nbr_arr == 1 ~ "1_Pacing",
    group_nbr_arr == 2 ~ "2_FocusedAtt",
    group_nbr_arr == 3 ~ "3_DividedAtt",
    group_nbr_arr == 4 ~ "4_Combined",
    group_nbr_arr == 5 ~ "5_No-Contact",
    .default = "Other"
  )
  return(group_str_arr)
}

get_difference_between_group_means <- function(df) {
  output.df <- df %>% 
    group_by(group_str) %>% 
    dplyr::summarize(mean_rg_task_perf = mean(task_perf)) %>% 
    dplyr::summarize(var = var(mean_rg_task_perf), 
                     differences = sum(combn(mean_rg_task_perf, 2, FUN = function(x) abs(x[1]-x[2]))), 
                     diff_active_control = 
                       mean_rg_task_perf[group_str == "4_Combined"] - 
                       mean_rg_task_perf[group_str == "5_No-Contact"],
                     .groups = "keep") %>% 
    mutate(sum_square = var*2)
  return(output.df)
}

# VARMIN
VarMin <- function(input_df, pRand = 0, save_output = F){
  
  # VarMin allocates a data point to a group, such that group 
  # differences are minimized on a number of specified variables.
  #
  # VarMin(file) uses the data specified in file to
  # match the current subject and returns the optimal group allocation and a
  # table contained the information in the CSV provided, plus the new
  # group allocation of the current subject.
  #
  # VARMIN(file, pRand = p) sets the probability of doing a random assignment, 
  # instead of VM, to p. The default value for pRand is 0, meaning that 
  # the algorithm always attempts to do VM, while keeping groups balanced. 
  # This is the recommended method, unless the experimenter has access to 
  # previous group allocations, in which case a small p_rand should be added to 
  # the algorithm, such that the current allocation cannot be inferred from
  # previous allocations (because the group balancing in VM makes every n_th 
  # participant predictable, [where n = number of groups], since participants 
  # are allocated to a shrinking set of potential groups each cycle).
  #
  # NOTE: if you set pRand > 0, the function automatically opts for random 
  # allocation of the first couple of participants, until each group has at
  # least one participant, instead of doing deterministic allocation of the
  # first participants to fill the groups as quickly as possible (since 
  # this is also predictable if previous allocations and the algorithm are known).
  #
  # VARMIN(file, SAVEFILE = T) if SAVEFILE is TRUE, the CSV in file
  # is updated and saved in the current working directory as a file called
  # 'VM_output.csv'. The file will not be saved if SAVEFILE is FALSE or not
  # specified.
  # NOTE: If you'd like to overwrite the current file, please rename your 
  # CSV as 'VM_output.csv' and make sure it is in the current working 
  # directory. In this case, please ensure that the CSV you are writing to 
  # is CLOSED, otherwise permission to overwrite the file may be denied.
  
  # Required packages
  require(pracma)
  require(utils)
  
  #Function to calculate sd of population
  sd.p=function(x){sd(x)*sqrt((length(x)-1)/length(x))}
  
  #Function to check for scalar
  is.scalar <- function(x) is.atomic(x) && length(x) == 1L
  
  # input data frame
  # df <- read.csv(file = file, header = T)
  df <- input_df
  
  # removing empty columns
  df <- df[, !sapply(df, function(x)all(is.na(x))), drop=F]
  
  # Saving variables separately
  groupNum <- mean(df$NumberOfGroups, na.rm = T)
  previousAllocations <- cbind(df$Allocation[!is.na(df$Allocation)])
  varargin <- data.frame(df[, !(names(df) %in% 
                                  c("Participant", "NumberOfGroups", "Allocation", "subjectId"))])
  # drop NAs in varargin
  varargin <- as.matrix(varargin[rowSums(is.na(varargin)) != ncol(varargin), ])
  
  # for group number, needs to be scalar
  if(!is.scalar(groupNum)){
    stop('Specified group number needs to be scalar')
  }
  
  # if no samples have been assigned, i.e. previousAllocations is an empty
  # vector, do nothing
  # otherwise make sure that previous group allocations are a vector & numeric
  if(isempty(previousAllocations)){} else if(!is.numeric(previousAllocations) || !is.matrix(previousAllocations)){
    stop('Previous group allocations need to be numeric')
  } else {
    
    # check whether the  previous group allocations are valid 
    # (groups are numbered 1,2,3,..,number of groups):
    # 1) if they are more than the group number, input is invalid 
    # 2) if they are less than 1, input is invalid
    # 3) if they are not an integer number
    if(max(previousAllocations) > groupNum || min(previousAllocations) < 1 || sum(previousAllocations%%1)!=0){
      stop('Invalid group number in previous allocations')
    }
  }
  
  # invalid if no matching variables were provided
  if(is.null(varargin)){
    stop('Provide at least one variable on which to match')
  } else if(!is.matrix(varargin)){
    stop('All matching variables must be numeric arrays')
  } else {nRows <- nrow(varargin)
  nCols <- ncol(varargin)}
  
  # check that matching variables have more entries than previous
  # allocations (so that current samples can be allocated to a group)
  if(length(previousAllocations) >= nRows){
    stop('previous group allocations do not match the number of rows in matching variables')
  }
  
  # check that pRand is valid
  if(!is.scalar(pRand)){
    stop('pRand needs to be a scalar between 0 and 1')
  }
  else if (pRand < 0 || pRand > 1) {
    stop('pRand needs to be between 0 and 1')
  }
  
  # convert matching variables 
  # if the matching variables were given as separate inputs (rather than in a
  # matrix), create a matrix and standardize
  #str(scale(varargin))   
  matchingVars <- matrix(scale(varargin, center = TRUE, scale = apply(varargin, 2, sd.p)), nrow = nRows, ncol = nCols)
  
  #  allocate to group
  
  # number of samples that need to be allocated
  numAllocations = nrow(matchingVars) - nrow(previousAllocations)
  
  # list collecting group allocations
  groupAllocations = vector()
  
  for(x in 1:numAllocations) {
    
    matchingVarsCurrent = cbind(matchingVars[1:(nrow(matchingVars)-(numAllocations-x)),])
    
    # if pRand > 0, this indicates that previous allocations are known and we should randomly allocate if:
    # 1) groups don't have at least one participant
    # 2) the coin flip of pRand was successful
    
    if (pRand > 0 && (length(unique(previousAllocations)) < groupNum || runif(1) < pRand)){
      groupAllocation <- sample(1:groupNum, 1)
    }
    
    # if the number of groups to which samples were already assigned is less 
    # than the total number of groups, then  assign to one of the groups that 
    # does not have any samples in it yet
    else if(length(previousAllocations) < groupNum){
      
      # get empty groups
      emptyGroups <- setdiff(randperm(groupNum, groupNum), previousAllocations)
      
      # take first empty group as group for current participant
      groupAllocation <- emptyGroups[1]
    }   
    # otherwise, proceed with matching procedure
    else {
      # check which groups currently have the minimum number of samples, these
      # are the groups to which the current sample could be allocated
      # (i.e. possible options are:
      # (1) if every group has an equal number of samples, all groups will
      # be considered
      # (2) if some groups have an equal number samples, these groups will be
      # considered
      # (3) if only one group has the minimum amount, this is the group to
      # which the sample will be allocated)
      
      
      # sum(previousAllocations == previousAllocations') counts the
      # number of occurences of each group for the previous samples 
      numOfOccurences <- cbind(rep(as.numeric(table(previousAllocations)), length.out=length(previousAllocations)))
      
      # we know that the first n elements, where n = the number of groups, 
      # in previousAllocations are the number of occurences in groups 1 to n, 
      # because this is how we allocated in the if-statement above.
      # Therefore we can simply take the first n elements in numOfOccurences 
      # to get the number of samples in groups 1 to n
      numPerGroup <- numOfOccurences[1:groupNum]
      
      # we now find the groups that have the minimum number of samples and
      # can therefore be a potential group for the current sample
      potentialGroups <- which(numPerGroup == min(numPerGroup))
      
      # if there is only a single group that has the minimum sample size, we
      # allocate to that group directly, this is case (1) above
      if(length(potentialGroups)==1){
        groupAllocation <- potentialGroups}
      
      #% otherwise we need to find the best fit to handle cases (2) and (3)
      else{ 
        
        # expand previous allocations by 1 to make space for temporary
        # group allocation of current sample
        temporaryAllocations <- rbind(previousAllocations, NA)
        
        # create variable to store the sums of standard deviations for each
        # of the assignments to the potential groups
        tempFit <- matrix(NA, nrow = length(potentialGroups), ncol = 1)
        
        
        for(i in 1:length(potentialGroups)){
          #temporarily assign person to each potential group
          temporaryAllocations[length(temporaryAllocations)] <- potentialGroups[i]
          
          # this array will hold the mean z-score for each potential
          # group for each matching variable
          groupMeans <- matrix(NA, nrow = length(potentialGroups), ncol = ncol(matchingVarsCurrent))
          
          for(j in 1:length(potentialGroups)){
            # get mean of matching variables for the j'th group in 
            # 'potentialGroups', given this temporary assignment
            
            # these are the values of the matching variables for the
            # j'th group
            currentMatchingVars <- matrix(matchingVarsCurrent[which(temporaryAllocations == potentialGroups[j]),], ncol=ncol(matchingVarsCurrent))
            
            # enter mean z-score of j'th group given temp. assignment
            groupMeans[j,] <- colMeans(currentMatchingVars)
          }
          
          # groupMeans now contains the mean z score in each group 
          # (along the rows) for each matching variable (along columns),
          # i.e. each column contains the group means for one matching
          # variable.
          
          # now we calculate how 'bad' this assignment is by computing
          # the standard deviation between the groups for each matching
          # variable (i.e. of one column). We can then take the sum of the 
          # standard deviations along the rows as an
          # indication how well the groups are matched 
          # in terms of all matching variables taken together. 
          # The higher this sum, the worse is the fit 
          # given the current assignment to the i'th group in
          # potentialGroups.
          # tempFit stores this value for assignment to each potential
          # group.
          
          tempFit[i] <- sum(apply(X = groupMeans, FUN = sd.p, MARGIN = 2), na.rm = T) 
          
        }
        # find index for group that minimized the sum of standard
        # deivations
        bestGroupIdx <- which.min(tempFit)
        
        # index into potential groups to get final group allocation
        groupAllocation <- potentialGroups[bestGroupIdx]
        
        
      }} 
    
    # vector collecting group allocations
    groupAllocations <- cbind(groupAllocations, groupAllocation)
    
    # add current group to previous allocations
    previousAllocations <- rbind(previousAllocations, groupAllocation)
    
    # add to data frame
    df$Participant[which.max(is.na(df$Allocation))] <- length(previousAllocations)
    df$Allocation[which.max(is.na(df$Allocation))] <- groupAllocation
  }
  
  # remove leftover rows
  df <- df[1:length(previousAllocations),]
  
  if(save_output == T){
    write.csv(x = df, file = "VM_output.csv", row.names = FALSE)
  }
  return(list(allocations=groupAllocations, dataframe=df))
}

# PLOTS
# count_random.df <- mot_rg_varmin.df %>% 
#   mutate(diff_below = ifelse(abs(diff_active_control) < abs(diff_active_control[1]), 1, 0)) %>% 
#   summarize(diff_n_below = sum(diff_below))

make_difference_histograms <- function(df) {
  mot_rg_varmin.plot <- ggplot(data = df) +
    geom_histogram(aes(x = diff_active_control, fill = assignment_method), 
                   position = "identity") +
    # geom_vline(data = mot_rg_varmin.df %>% filter(i_sim == 0), 
    #            aes(xintercept = diff_active_control), 
    #            color = 'red', 
    #            linetype = 'dashed') + 
    theme_bw() + 
    theme(legend.position = "none") + 
    scale_fill_manual(values = c("Random" = "#666666FF", "VarMin" = "#1155EBBB")) +
    # ggtitle(sprintf('Distribution of differences active - control performance at pre-test across %i permutation \nfor VarMin and Random assignment methods.',
    #                 max(mot_rg_varmin.df$i_sim)
    # )) + 
    ggtitle(sprintf('Purposeful vs Random Assignment. %i permutations.',
                    max(df$i_sim)
    )) + 
    labs(x = "Difference Between Active and Control Group Performance") + 
    theme(axis.title.y = element_blank(), 
          axis.title.x = element_text(size = 12), 
          axis.text.x = element_text(size = 10))
  return(mot_rg_varmin.plot)
}


# Define UI for application that draws a histogram
ui <- page_sidebar(
  sidebar = sidebar(
    width = 400,
    # North boundary
    numericInput(
      inputId = "n_simulations",
      value = 1000,
      label = "N Simulations", 
      min = 1, 
      max = 100000, 
      step = 1
    ),
    verbatimTextOutput(
      outputId = "file_instructions"
      ),
    fileInput(
      "upload_csv", 
      "Upload CSV File", 
      accept = ".csv"
      ),
    actionButton(
      inputId = "run_simulations_btn", 
      label = 'Run Simulations'
    ),
    hr(style = "border-top: 1px solid #000000;"),
    verbatimTextOutput("simulation_progress"),
  ),
  card(
    card_header("Histogram"),
    plotOutput("Histogram_of_Differences", height = "600px"), 
    downloadButton("download", "Download plot")
  )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  simulation_progress <- reactiveVal("")
  current.df <- reactiveVal(mot_default_data.df)
  plot_default <- reactiveVal(TRUE)
  
  # Functions ==================================================================
  # RUN SIMULATIONS
  run_simulations <- function(n_sims = 10000) {
    for (i_sim in 1:n_sims) {
      if(i_sim > 0) {
        rg_mot.df$task_perf <- permute(rg_mot.df$task_perf)
      }
      
      if (mod(i_sim, 25) == 0 | i_sim == 1) {
        print(sprintf('simulation %i/%i', i_sim, n_sims))
        
        simulation_progress(sprintf('simulation %i/%i', i_sim, n_sims))
      }
      
      # Varmin assignment
      rg_mot_for_varmin.df <- make_df_for_varmin(rg_mot.df %>% select(-group_str), n_groups = 5)
      varmin_output <- VarMin(input_df = rg_mot_for_varmin.df, pRand = 0, save_output = F)
      rg_mot_varmin.df <-  varmin_output$dataframe %>% 
        mutate(group_str = group_number_to_str(Allocation)) %>% 
        select(group_str, subjectId, task_perf) %>% 
        arrange(group_str, subjectId)
      mean_rg_task_perf_varmin.df <- get_difference_between_group_means(rg_mot_varmin.df) %>% 
        mutate(assignment_method = "VarMin")
      
      
      # Random assignment
      rg_mot_random.df <- rg_mot.df %>% 
        ungroup() %>% 
        mutate(group_str = rep(c("1_Pacing", "2_FocusedAtt", "3_DividedAtt", "4_Combined", "5_No-Contact"), length.out = n()))
      mean_rg_task_perf_random.df <- get_difference_between_group_means(rg_mot_random.df) %>% 
        mutate(assignment_method = "Random")
      
      # Merge everything together 
      mean_rg_task_perf.df <- rbind(mean_rg_task_perf_varmin.df, 
                                   mean_rg_task_perf_random.df)  %>% 
        mutate(i_sim = i_sim)
      
      if (i_sim == 1) {
        mot_rg_varmin.df <- mean_rg_task_perf.df
      } else {
        mot_rg_varmin.df <- rbind(mot_rg_varmin.df, mean_rg_task_perf.df)
      }
    }
    return(mot_rg_varmin.df)
  }
  
  # UI functions ===============================================================
  
  observeEvent(input$run_simulations_btn, {
    n_sims <- input$n_simulations
    simulation_results_new.df <- run_simulations(n_sims = n_sims)
    plot_default(FALSE)
    current.df(simulation_results_new.df)
  })

  output$Histogram_of_Differences <- renderPlot({
    if(plot_default()) {
      mot_default.plot
    } else {
      new_df <- current.df()
      make_difference_histograms(df = new_df)
    }
  })
  
  output$file_instructions <- renderText({
    "CSV File with columns:\n- subjectId: IDs of the subjects\n- group_str: strings representing groups\n- task_perf: column with values to match participants on"
  })
  
  output$simulation_progress <- renderText({
    simulation_progress()
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
