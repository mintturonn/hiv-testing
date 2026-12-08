// =====================================================================================
// HIV testing coverage model, United States 2000-2025 (base_model_sex_risk_recent.stan)
// Demographic flows in each step are calculated from the post-testing compartments.
//
// WHAT THE MODEL TRACKS
//   People, not tests. Within each cell of
//     age group   i = 1..7  (15-24, 25-34, 35-44, 45-54, 55-64, 65-74, 75+)
//     population  k = 1..3  (1 women, 2 MSW, 3 MSM)
//     need group  c = 1..2  (1 lower testing need, 2 higher testing need)
//   people are in one of 8 "bands" by time since their last HIV test:
//     NEVER (never tested), M0_6, M6_12 (tested in past 12 months),
//     M12_18, M18_24, M24_30, M30_36, M36PLUS (tested more than 36 months ago).
//   The model moves in half-year steps (tstep = 0.5).
//
// EACH HALF-YEAR STEP
//   1. Testing. Never-tested people are tested with probability q1 (first test).
//      People tested in the past 12 months are tested with probability qR (frequent testers).
//      People last tested more than 12 months ago are tested with probability q2 (repeat test).
//      Anyone tested moves to M0_6; anyone not tested moves one band to the right
//      (NEVER and M36PLUS stay where they are).
//   2. Demography. Ageing, deaths, new 15-year-olds, and moving from higher to lower need
//      when ageing. People keep their time since last test when they age.
//
// OUTPUTS (end of each calendar year)
//   ever tested           = everyone not in NEVER
//   tested past 12 months = M0_6 + M6_12
//   tested past 36 months = M0_6 ... M30_36
//
// TESTING PROBABILITIES (all annual; converted to a half-year step as 1 - (1 - p)^0.5)
//   beta[i,k,c,y]  first test (beta^1 in the supplement)
//   beta2[i,k,c,y] repeat test for people last tested more than 12 months ago (beta^2)
//   p_recent[k,c]  test for people tested in the past 12 months (frequent testers)
//
// ASSUMPTIONS ABOUT FREQUENT TESTERS (data: scenario)
//   0 none: people tested in the past 12 months are tested like everyone else (beta2)
//   1 main analysis: p_recent estimated separately by need group
//   2 only in higher need: lower-need people use beta2
//   3 equal across need: both need groups use the higher-need p_recent
// =====================================================================================

functions {
  // Multiply a probability by a relative rate on the logit scale, so the result stays in (0,1):
  // logit(p_new) = logit(p) + log(mult)
  real logit_mult(real mult, real prob) {
    return inv_logit(logit(prob) + log(mult));
  }

  // Convert an annual probability to the probability for one step of length tstep (years)
  real per_step(real p_annual, real tstep) {
    return 1 - pow(1 - p_annual, tstep);
  }
}

data {
  int timespan;               // number of calendar years (2000-2025 = 26)
  real tstep;                 // step length in years (0.5)
  int timestep;               // number of half-year steps
  array[timespan] int tlength;      // step index at the end of each calendar year
  array[timespan-2] int tlength_3yr;
  int ag;                     // age groups (7)
  int d;
  int s;                      // populations (3)
  int r;                      // need groups (2)
  vector[timestep] yrs;
  vector[timespan] yrs0;      // calendar years
  array[timestep] int year_idx;     // calendar year index of each step
  array[9] int dv;
  array[5] int dmsmv;               // NHBS model-year indices
  array[9] int dm;                  // NSFG annual estimates 2011-2019 (model-year indices)
  int idx_nhanes_risk;        // model-year index for pooled NHANES higher/lower-need ever-tested targets
  int d_denom;                // effective sample size per data point in the binomial likelihood
  int d_denom2;
  int d_denom3;
  array[ag,s] real bp0;             // ever tested at the start of 2000 (both need groups combined)
  array[3] int d_testvol;
  array[2] real beta_testcov;
  array[ag,9] int d_tested_f;
  array[ag,9] int d_tested_m;
  array[ag-2,5] int d_tested_msm;   // NHBS ever tested (MSM, higher need)

  array[3,9] int d_tested_f2;
  array[3,9] int d_tested_m2;
  array[3,9] int d_tested_msm2;

  array[7,14] int d_tested_f3;
  array[7,14] int d_tested_men3;

  array[3,9] int d_tested_recent_f2;   // NSFG tested past 12 months, women
  array[3,9] int d_tested_recent_m2;   // NSFG tested past 12 months, MSW
  array[3,9] int d_tested_recent_msm2;
  array[ag-2,5] int d_tested_recent_msm; // NHBS tested past 12 months (MSM, higher need)

  array[7,14] int d_tested_recent_f3;    // BRFSS tested past 12 months, women, 2011-2024
  array[7,14] int d_tested_recent_men3;  // BRFSS tested past 12 months, men, 2011-2024
  array[7,14] int d_tested_36m_f3;       // BRFSS tested past 36 months, women
  array[7,14] int d_tested_36m_men3;     // BRFSS tested past 36 months, men

  array[ag-2] int d_tested_f_r1;   // NHANES ever tested, women, lower need
  array[ag-2] int d_tested_f_r2;   // NHANES ever tested, women, higher need
  array[ag-2] int d_tested_m_r1;   // NHANES ever tested, MSW, lower need
  array[ag-2] int d_tested_m_r2;   // NHANES ever tested, MSW, higher need

  array[ag, s] real n0;            // population at the start of 2000
  array[ag-1] real aging;          // annual rate of moving to the next age group
  array[4,s] real mort;            // annual mortality, ages 45+ (age groups 4-7)
  array[s] real popgr;             // entrants per death (population growth)
  array[ag,s] real risk_pr;        // proportion with higher testing need
  array[ag-1,s] real risk_ageout;  // proportion of higher-need people moving to lower need when ageing

  array[5] real log_rr_f;
  array[5] real log_rr_m;
  int<lower=0, upper=3> scenario;  // assumption about frequent testers (see header)
}

transformed data {
  // band indices: time since last test
  int NEVER   = 1;
  int M0_6    = 2;
  int M6_12   = 3;
  int M12_18  = 4;
  int M18_24  = 5;
  int M24_30  = 6;
  int M30_36  = 7;
  int M36PLUS = 8;
  int nb = 8;

  int year2020 = 2020 - to_int(yrs0[1]) + 1;
  int year2013 = 2013 - to_int(yrs0[1]) + 1;
  array[3] int testvol_years;
  array[14] int brfss_years;
  vector[s] bp0_rr_min;

  if (tstep != 0.5) reject("Testing-history bands require tstep = 0.5.");
  for (k in 1:s) for (i in 1:ag) {
    real leave_rate = 0;
    if (i < ag) {
      if (aging[i] < 0) reject("Ageing rates must be nonnegative.");
      leave_rate += aging[i];
      if (risk_ageout[i,k] < 0 || risk_ageout[i,k] > 1)
        reject("Need-group transition proportions must be in [0,1].");
    }
    if (i >= 4) {
      if (mort[i-3,k] < 0) reject("Mortality rates must be nonnegative.");
      leave_rate += mort[i-3,k];
    }
    if (leave_rate*tstep > 1) reject("Demographic departures exceed compartment population.");
  }

  // Lower bound for bp0_rr (ratio of lower- to higher-need initial ever-tested coverage), so that
  // neither need group's initial coverage exceeds 1
  for (k in 1:s) {
    bp0_rr_min[k] = 0;
    for (i in 1:ag) {
      if (risk_pr[i,k] < 1) {
        bp0_rr_min[k] = fmax(bp0_rr_min[k], (bp0[i,k] - risk_pr[i,k]) / (1 - risk_pr[i,k]));
      }
    }
  }

  for (j in 1:3) testvol_years[j] = 2018 + j - to_int(yrs0[1]) + 1;   // 2019-2021
  for (j in 1:14) brfss_years[j] = 2010 + j - to_int(yrs0[1]) + 1;    // 2011-2024
}

parameters {
  // time-trend multipliers for first-time testing (higher need) at the 2009, 2014, 2019 and 2025 anchors
  real<lower=0> gamma_rr2_w;
  real<lower=0> gamma_rr3_w;
  real<lower=0> gamma_rr4_w;
  real<lower=0> gamma_rr5_w;

  real<lower=0> gamma_rr2_msw;
  real<lower=0> gamma_rr3_msw;
  real<lower=0> gamma_rr4_msw;
  real<lower=0> gamma_rr5_msw;

  real<lower=0> gamma_rr2_msm;
  real<lower=0> gamma_rr3_msm;
  real<lower=0> gamma_rr4_msm;
  real<lower=0> gamma_rr5_msm;

  array[4,s] real<lower=0> rr_rep_a;   // repeat-testing multiplier R: ages 15-24, 25-34, 35-44, 45+

  // lower- vs higher-need ratio: first-time testing (L1) and repeat testing (L2)
  real<lower=0, upper = 1> rr_lr_w;
  real<lower=0, upper = 1> rr_lr_msw;
  real<lower=0, upper = 1> rr_lr_msm;
  real<lower=0, upper = 1> rr_lr2_w;
  real<lower=0, upper = 1> rr_lr2_msw;
  real<lower=0, upper = 1> rr_lr2_msm;

  array[s] real<lower=0, upper = 1> rr2020;          // 2020 reduction in testing

  array[4,s] real<lower=0, upper = 1> beta_scr_a;    // first-time testing in 2000, ages 15-24 .. 45-54
  array[s] real age_slope;                           // logit change per 10-year age group beyond 45-54
  vector<lower=bp0_rr_min, upper=1>[s] bp0_rr; // lower/higher-need ratio of initial ever tested
  array[s,2] real<lower=0, upper = 1> p_recent;      // frequent testers: annual probability of being tested
                                               // among people tested in the past 12 months [population, need]
}

transformed parameters {
  array[ag,s] real<lower=0, upper = 1> beta_scr;          // first-time testing in 2000 by age
  array[ag,s] real<lower=0> rr_rep;                       // repeat-testing multiplier by age (45+ shared)
  array[ag,s,r,timespan] real<lower=0, upper = 1> beta;   // first-test probability
  array[ag,s,r,timespan] real<lower=0, upper = 1> beta2;  // repeat-test probability (last test >12 months ago)
  array[s,r] real p_rec_eff;  // probability for frequent testers used in each need group; -1 = none (use beta2)

  array[ag,s,r,timespan] real<lower=0> test_nums;       // tests in calendar year
  array[ag,s,r,timespan] real<lower=0> test_rec_nums;   // repeat tests in calendar year
  array[ag,s,timespan] real<lower=0, upper = 1> pr_tested;          // ever tested
  array[ag,2,timespan] real<lower=0, upper = 1> pr_tested2;         // ever tested, women / men
  array[ag,s,timespan] real<lower=0, upper = 1> pr_tested_r1;       // ever tested, lower need
  array[ag,s,timespan] real<lower=0, upper = 1> pr_tested_r2;       // ever tested, higher need
  array[ag,s,timespan] real<lower=0, upper = 1> pr_rec_tested;      // tested past 12 months
  array[ag,2,timespan] real<lower=0, upper = 1> pr_rec_tested2;     // tested past 12 months, women / men
  array[ag,s,timespan] real<lower=0, upper = 1> pr_rec_tested_r1;   // tested past 12 months, lower need
  array[ag,s,timespan] real<lower=0, upper = 1> pr_rec_tested_r2;   // tested past 12 months, higher need
  array[ag,2,timespan-2] real<lower=0, upper = 1> pr_rec36m_tested; // tested past 36 months, women / men
  array[3] real testvol_est;                                        // total tests 2019-2021
  array[ag,s,r,timespan] real<lower=0> Ntot_risk;                   // population at end of each year

  // ---------------------------------------------------------------------------------
  // 1. Testing probabilities by age, population, need and year
  // ---------------------------------------------------------------------------------
  for (i in 1:ag) for (k in 1:s) rr_rep[i,k] = rr_rep_a[min(i,4),k];

  // first-time testing in 2000: estimated for ages 15-54; ages 55+ extrapolated on the logit scale
  for (k in 1:s) {
    for (i in 1:4) beta_scr[i,k] = beta_scr_a[i,k];
    for (i in 5:ag) beta_scr[i,k] = inv_logit(logit(beta_scr_a[4,k]) + age_slope[k]*(i-4));
  }

  {
    // collect population-specific parameters into arrays [population]
    array[s,4] real gamma_rr;   // time-trend multipliers for the 2009, 2014, 2019, 2025 anchors
    array[s] real L1;           // lower/higher-need ratio, first-time testing
    array[s] real L2;           // lower/higher-need ratio, repeat testing
    gamma_rr[1,1] = gamma_rr2_w;   gamma_rr[1,2] = gamma_rr3_w;   gamma_rr[1,3] = gamma_rr4_w;   gamma_rr[1,4] = gamma_rr5_w;
    gamma_rr[2,1] = gamma_rr2_msw; gamma_rr[2,2] = gamma_rr3_msw; gamma_rr[2,3] = gamma_rr4_msw; gamma_rr[2,4] = gamma_rr5_msw;
    gamma_rr[3,1] = gamma_rr2_msm; gamma_rr[3,2] = gamma_rr3_msm; gamma_rr[3,3] = gamma_rr4_msm; gamma_rr[3,4] = gamma_rr5_msm;
    L1[1] = rr_lr_w;  L1[2] = rr_lr_msw;  L1[3] = rr_lr_msm;
    L2[1] = rr_lr2_w; L2[2] = rr_lr2_msw; L2[3] = rr_lr2_msm;

    for (k in 1:s) {
      for (i in 1:ag) {
        // anchors for first-time testing, higher need: 2004 (= 2000 value), 2009, 2014, 2019, 2025
        real a2004 = beta_scr[i,k];
        real a2009 = logit_mult(gamma_rr[k,1], a2004);
        real a2014 = logit_mult(gamma_rr[k,2], a2009);
        real a2019 = logit_mult(gamma_rr[k,3], a2014);
        real a2025 = logit_mult(gamma_rr[k,4], a2019);

        for (y in 1:timespan) {
          real yr = yrs0[y];
          if (yr == 2020) {
            // 2020: all testing reduced relative to 2019
            beta[i,k,2,y]  = rr2020[k] * beta[i,k,2,y-1];
            beta2[i,k,2,y] = rr2020[k] * beta2[i,k,2,y-1];
            beta[i,k,1,y]  = rr2020[k] * beta[i,k,1,y-1];
            beta2[i,k,1,y] = rr2020[k] * beta2[i,k,1,y-1];
          } else {
            // first-time testing, higher need: linear between anchors
            if (yr <= 2004)      beta[i,k,2,y] = beta_scr[i,k] + (a2004 - beta_scr[i,k]) * (yr - 2000) / (2004 - 2000);
            else if (yr <= 2009) beta[i,k,2,y] = a2004 + (a2009 - a2004) * (yr - 2004) / (2009 - 2004);
            else if (yr <= 2014) beta[i,k,2,y] = a2009 + (a2014 - a2009) * (yr - 2009) / (2014 - 2009);
            else if (yr <= 2019) beta[i,k,2,y] = a2014 + (a2019 - a2014) * (yr - 2014) / (2019 - 2014);
            else                 beta[i,k,2,y] = beta[i,k,2,year2020] + (a2025 - beta[i,k,2,year2020]) * (yr - 2020) / (2025 - 2020);
            // repeat testing, higher need: first-time testing x R (logit scale)
            beta2[i,k,2,y] = logit_mult(rr_rep[i,k], beta[i,k,2,y]);
            // lower need: higher-need probabilities x L1 (first test) and L2 (repeat test)
            beta[i,k,1,y]  = L1[k] * beta[i,k,2,y];
            beta2[i,k,1,y] = L2[k] * beta2[i,k,2,y];
          }
        }
      }
    }
  }

  // ---------------------------------------------------------------------------------
  // 2. Frequent testers: which probability applies to people tested in the past 12 months
  //    (-1 means none: they are tested with beta2 like other previously tested people)
  // ---------------------------------------------------------------------------------
  for (k in 1:s) {
    if (scenario == 0) {          // none
      p_rec_eff[k,1] = -1;
      p_rec_eff[k,2] = -1;
    } else if (scenario == 1) {   // main analysis: estimated by need group
      p_rec_eff[k,1] = p_recent[k,1];
      p_rec_eff[k,2] = p_recent[k,2];
    } else if (scenario == 2) {   // only in higher need
      p_rec_eff[k,1] = -1;
      p_rec_eff[k,2] = p_recent[k,2];
    } else {                      // equal across need
      p_rec_eff[k,1] = p_recent[k,2];
      p_rec_eff[k,2] = p_recent[k,2];
    }
  }

  // ---------------------------------------------------------------------------------
  // 3. Population model: half-year steps from the start of 2000
  // ---------------------------------------------------------------------------------
  {
    array[ag,s,r,nb] real X;            // people by band at the start of the step
    array[ag,s,r,nb] real Xn;           // people by band at the end of the step
    array[ag,s,r,nb] real Xpost;        // snapshot after testing, before demography
    array[ag,s,r,timestep] real N_ts;   // population
    array[ag,s,r,timestep] real E_ts;   // ever tested
    array[ag,s,r,timestep] real R12_ts; // tested in past 12 months
    array[ag,s,r,timestep] real R36_ts; // tested in past 36 months
    array[ag,s,r,timestep] real T_ts;   // cumulative tests
    array[ag,s,r,timestep] real TR_ts;  // cumulative repeat tests
    real q1;   // per-step probability: first test (never tested)
    real q2;   // per-step probability: repeat test, last test more than 12 months ago
    real qR;   // per-step probability: tested in the past 12 months (frequent testers)

    // --- 3a. Start of 2000: split ever tested between need groups ----------------------
    // Ever-tested coverage bp0 applies to both need groups combined; lower-need coverage is
    // bp0_rr times higher-need coverage. All initially ever-tested people start in M36PLUS.
    for (k in 1:s) for (i in 1:ag) {
      real denom = risk_pr[i,k] + (1-risk_pr[i,k])*bp0_rr[k];
      real b_lo  = (1-risk_pr[i,k])*bp0_rr[k]*bp0[i,k]*n0[i,k] / denom;  // ever tested, lower need
      real b_hi  = risk_pr[i,k]*bp0[i,k]*n0[i,k] / denom;                // ever tested, higher need
      for (b in 1:nb) { X[i,k,1,b] = 0; X[i,k,2,b] = 0; }
      X[i,k,1,NEVER]   = (1-risk_pr[i,k])*n0[i,k] - b_lo;
      X[i,k,2,NEVER]   = risk_pr[i,k]*n0[i,k] - b_hi;
      X[i,k,1,M36PLUS] = b_lo;
      X[i,k,2,M36PLUS] = b_hi;
      for (c in 1:r) for (b in 1:nb)
        if (is_nan(X[i,k,c,b]) || is_inf(X[i,k,c,b]) || X[i,k,c,b] < 0)
          reject("Invalid initial population: age=", i, ", population=", k, ", need=", c, ", band=", b);
    }

    // --- 3b. Burn-in: give the initially ever-tested people a testing history ------------
    // 10 half-year steps (5 years) of repeat testing at year-2000 probabilities;
    // no first tests and no demography.
    for (it in 1:10) for (i in 1:ag) for (k in 1:s) for (c in 1:r) {
      q2 = per_step(beta2[i,k,c,1], tstep);
      if (p_rec_eff[k,c] < 0) qR = q2;
      else qR = per_step(p_rec_eff[k,c], tstep);
      Xn[i,k,c,NEVER]   = X[i,k,c,NEVER];
      Xn[i,k,c,M0_6]    = qR*(X[i,k,c,M0_6] + X[i,k,c,M6_12])
                          + q2*(X[i,k,c,M12_18] + X[i,k,c,M18_24] + X[i,k,c,M24_30] + X[i,k,c,M30_36] + X[i,k,c,M36PLUS]);
      Xn[i,k,c,M6_12]   = (1-qR)*X[i,k,c,M0_6];
      Xn[i,k,c,M12_18]  = (1-qR)*X[i,k,c,M6_12];
      Xn[i,k,c,M18_24]  = (1-q2)*X[i,k,c,M12_18];
      Xn[i,k,c,M24_30]  = (1-q2)*X[i,k,c,M18_24];
      Xn[i,k,c,M30_36]  = (1-q2)*X[i,k,c,M24_30];
      Xn[i,k,c,M36PLUS] = (1-q2)*(X[i,k,c,M30_36] + X[i,k,c,M36PLUS]);
      for (b in 1:nb) {
        if (is_nan(Xn[i,k,c,b]) || is_inf(Xn[i,k,c,b]) || Xn[i,k,c,b] < 0)
          reject("Invalid burn-in population: iteration=", it, ", age=", i, ", population=", k, ", need=", c, ", band=", b);
        X[i,k,c,b] = Xn[i,k,c,b];
      }
    }

    // record the starting state
    for (i in 1:ag) for (k in 1:s) for (c in 1:r) {
      N_ts[i,k,c,1]   = sum(X[i,k,c,]);
      E_ts[i,k,c,1]   = N_ts[i,k,c,1] - X[i,k,c,NEVER];
      R12_ts[i,k,c,1] = X[i,k,c,M0_6] + X[i,k,c,M6_12];
      R36_ts[i,k,c,1] = sum(X[i,k,c,M0_6:M30_36]);
      T_ts[i,k,c,1] = 0;
      TR_ts[i,k,c,1] = 0;
    }

    // --- 3c. Half-year steps ---------------------------------------------------------------
    for (t in 2:timestep) {
      int y = year_idx[t];   // calendar year of this step

      // Testing
      for (k in 1:s) {
        for (i in 1:ag) for (c in 1:r) {
          real tested_first;   // first tests this step
          real tested_repeat;  // repeat tests this step (frequent testers + others)
          real p2020;          // 2020 reduction for frequent testers (1 in other years)
          if (yrs0[y] == 2020) p2020 = rr2020[k];
          else p2020 = 1;

          q1 = per_step(beta[i,k,c,y], tstep);
          q2 = per_step(beta2[i,k,c,y], tstep);
          if (p_rec_eff[k,c] < 0) qR = q2;                          // no frequent testers in this group
          else qR = per_step(p2020 * p_rec_eff[k,c], tstep);        // frequent testers

          // not tested: move one band to the right; tested: move to M0_6
          Xn[i,k,c,NEVER]   = (1-q1)*X[i,k,c,NEVER];
          Xn[i,k,c,M0_6]    = q1*X[i,k,c,NEVER] + qR*(X[i,k,c,M0_6] + X[i,k,c,M6_12])
                              + q2*(X[i,k,c,M12_18] + X[i,k,c,M18_24] + X[i,k,c,M24_30] + X[i,k,c,M30_36] + X[i,k,c,M36PLUS]);
          Xn[i,k,c,M6_12]   = (1-qR)*X[i,k,c,M0_6];
          Xn[i,k,c,M12_18]  = (1-qR)*X[i,k,c,M6_12];
          Xn[i,k,c,M18_24]  = (1-q2)*X[i,k,c,M12_18];
          Xn[i,k,c,M24_30]  = (1-q2)*X[i,k,c,M18_24];
          Xn[i,k,c,M30_36]  = (1-q2)*X[i,k,c,M24_30];
          Xn[i,k,c,M36PLUS] = (1-q2)*(X[i,k,c,M30_36] + X[i,k,c,M36PLUS]);

          // count tests (people tested this step)
          tested_repeat = qR*(X[i,k,c,M0_6] + X[i,k,c,M6_12])
                          + q2*(X[i,k,c,M12_18] + X[i,k,c,M18_24] + X[i,k,c,M24_30] + X[i,k,c,M30_36] + X[i,k,c,M36PLUS]);
          tested_first  = q1*X[i,k,c,NEVER];
          T_ts[i,k,c,t]  = T_ts[i,k,c,t-1]  + (tested_first + tested_repeat);
          TR_ts[i,k,c,t] = TR_ts[i,k,c,t-1] + tested_repeat;
        }
      }

      // Demography: ageing, deaths (ages 45+), entrants at age 15, higher -> lower need on ageing.
      // Calculate all flows from the same post-testing snapshot. Demography preserves
      // these bands; testing has already advanced the time since last test.
      Xpost = Xn;
      for (k in 1:s) {
        real entrants = 0;   // new 15-year-olds per year: popgr x deaths
        for (i in 4:ag) for (c in 1:r) entrants += popgr[k]*mort[i-3,k]*sum(Xpost[i,k,c,]);

        for (b in 1:nb) {
          for (i in 1:ag) {
            real leave_rate = 0;   // annual rate of leaving age group i (ageing out + deaths)
            real out_lo; real out_hi; real in_lo = 0; real in_hi = 0;
            if (i < ag) leave_rate += aging[i];
            if (i >= 4) leave_rate += mort[i-3,k];
            out_lo = Xpost[i,k,1,b]*leave_rate;
            out_hi = Xpost[i,k,2,b]*leave_rate;
            if (i > 1) {
              // arriving from the younger age group; a share of higher-need people move to lower need
              in_lo = aging[i-1]*(Xpost[i-1,k,1,b] + risk_ageout[i-1,k]*Xpost[i-1,k,2,b]);
              in_hi = aging[i-1]*(1-risk_ageout[i-1,k])*Xpost[i-1,k,2,b];
            } else if (b == NEVER) {
              // new 15-year-olds enter as never tested
              in_lo = (1-risk_pr[1,k])*entrants;
              in_hi = risk_pr[1,k]*entrants;
            }
            Xn[i,k,1,b] += (in_lo - out_lo)*tstep;
            Xn[i,k,2,b] += (in_hi - out_hi)*tstep;
          }
        }
      }

      // update the state and record it
      for (i in 1:ag) for (k in 1:s) for (c in 1:r) {
        for (b in 1:nb) {
          if (is_nan(Xn[i,k,c,b]) || is_inf(Xn[i,k,c,b]) || Xn[i,k,c,b] < 0)
            reject("Invalid population: step=", t, ", age=", i, ", population=", k, ", need=", c, ", band=", b);
          X[i,k,c,b] = Xn[i,k,c,b];
        }
        N_ts[i,k,c,t]   = sum(X[i,k,c,]);
        E_ts[i,k,c,t]   = N_ts[i,k,c,t] - X[i,k,c,NEVER];
        R12_ts[i,k,c,t] = X[i,k,c,M0_6] + X[i,k,c,M6_12];
        R36_ts[i,k,c,t] = sum(X[i,k,c,M0_6:M30_36]);
      }
    }

    // --- 3d. Annual outputs at the end of each calendar year -------------------------------
    for (y0 in 1:timespan) {
      int t1 = tlength[y0];                          // last step of year y0
      int t0 = (y0 == 1) ? 1 : tlength[y0-1];         // last step of the previous year
      for (i in 1:ag) for (k in 1:s) {
        for (c in 1:r) {
          test_nums[i,k,c,y0]     = T_ts[i,k,c,t1]  - T_ts[i,k,c,t0];
          test_rec_nums[i,k,c,y0] = TR_ts[i,k,c,t1] - TR_ts[i,k,c,t0];
          Ntot_risk[i,k,c,y0]     = N_ts[i,k,c,t1];
        }
        pr_tested[i,k,y0]        = (E_ts[i,k,1,t1] + E_ts[i,k,2,t1]) / (N_ts[i,k,1,t1] + N_ts[i,k,2,t1]);
        pr_tested_r1[i,k,y0]     = E_ts[i,k,1,t1] / N_ts[i,k,1,t1];
        pr_tested_r2[i,k,y0]     = E_ts[i,k,2,t1] / N_ts[i,k,2,t1];
        pr_rec_tested[i,k,y0]    = (R12_ts[i,k,1,t1] + R12_ts[i,k,2,t1]) / (N_ts[i,k,1,t1] + N_ts[i,k,2,t1]);
        pr_rec_tested_r1[i,k,y0] = R12_ts[i,k,1,t1] / N_ts[i,k,1,t1];
        pr_rec_tested_r2[i,k,y0] = R12_ts[i,k,2,t1] / N_ts[i,k,2,t1];
      }
      for (i in 1:ag) {
        // women (1) and all men (2 = MSW + MSM), for BRFSS
        pr_tested2[i,1,y0]     = pr_tested[i,1,y0];
        pr_rec_tested2[i,1,y0] = pr_rec_tested[i,1,y0];
        pr_tested2[i,2,y0]     = (sum(E_ts[i,2,,t1]) + sum(E_ts[i,3,,t1])) / (sum(N_ts[i,2,,t1]) + sum(N_ts[i,3,,t1]));
        pr_rec_tested2[i,2,y0] = (sum(R12_ts[i,2,,t1]) + sum(R12_ts[i,3,,t1])) / (sum(N_ts[i,2,,t1]) + sum(N_ts[i,3,,t1]));
      }
    }
    // tested in past 36 months, women and men; index y0 refers to the year two years earlier
    // (BRFSS year y is compared with pr_rec36m_tested[, , y-2])
    for (y0 in 1:(timespan-2)) {
      int t1 = tlength[y0+2];
      for (i in 1:ag) {
        pr_rec36m_tested[i,1,y0] = sum(R36_ts[i,1,,t1]) / sum(N_ts[i,1,,t1]);
        pr_rec36m_tested[i,2,y0] = (sum(R36_ts[i,2,,t1]) + sum(R36_ts[i,3,,t1])) / (sum(N_ts[i,2,,t1]) + sum(N_ts[i,3,,t1]));
      }
    }
  }

  // total tests 2019-2021 (comparison with laboratory data; not a calibration target)
  for (j in 1:3) {
    int y = testvol_years[j];
    testvol_est[j] = 0;
    for (k in 1:s) for (c in 1:r) testvol_est[j] += sum(test_nums[,k,c,y]);
  }
}

model {
  // ---- priors ----------------------------------------------------------------------------
  bp0_rr ~ beta(14, 6);                      // truncated to [bp0_rr_min, 1] by its declaration

  for (i in 1:4) {
    for (k in 1:2) beta_scr_a[i,k] ~ beta(1, 5);   // women, MSW
    beta_scr_a[i,3] ~ beta(2, 6);                  // MSM
  }
  age_slope ~ normal(-0.7, 0.5);

  gamma_rr2_w ~ gamma(5, 5);   gamma_rr3_w ~ gamma(5, 5);   gamma_rr4_w ~ gamma(5, 5);   gamma_rr5_w ~ gamma(5, 5);
  gamma_rr2_msw ~ gamma(5, 5); gamma_rr3_msw ~ gamma(5, 5); gamma_rr4_msw ~ gamma(5, 5); gamma_rr5_msw ~ gamma(5, 5);
  gamma_rr2_msm ~ gamma(5, 5); gamma_rr3_msm ~ gamma(5, 5); gamma_rr4_msm ~ gamma(5, 5); gamma_rr5_msm ~ gamma(5, 5);

  for (k in 1:s) for (j in 1:4) rr_rep_a[j,k] ~ gamma(2, 0.5);
  rr2020 ~ beta(40, 10);
  rr_lr_w ~ beta(2, 2);  rr_lr_msw ~ beta(2, 2);  rr_lr_msm ~ beta(2, 2);
  rr_lr2_w ~ beta(2, 2); rr_lr2_msw ~ beta(2, 2); rr_lr2_msm ~ beta(2, 2);
  for (k in 1:s) for (c in 1:2) p_recent[k,c] ~ beta(2, 2);

  // ---- likelihood: binomial with effective sample size d_denom per data point -------------
  // NHANES ever tested by need (pooled cycles; compared at model year idx_nhanes_risk), women and MSW, ages 15-64
  for (i in 1:5) {
    d_tested_f_r1[i] ~ binomial(d_denom2, pr_tested_r1[i,1,idx_nhanes_risk]);
    d_tested_m_r1[i] ~ binomial(d_denom2, pr_tested_r1[i,2,idx_nhanes_risk]);
    d_tested_f_r2[i] ~ binomial(d_denom2, pr_tested_r2[i,1,idx_nhanes_risk]);
    d_tested_m_r2[i] ~ binomial(d_denom2, pr_tested_r2[i,2,idx_nhanes_risk]);
  }
  // NHBS (MSM, higher need), ages 15-64: ever tested and tested in past 12 months
  for (i in 1:5) {
    for (j in 1:5) {
      int y = dmsmv[j];
      d_tested_msm[i,j] ~ binomial(d_denom3, pr_tested_r2[i,3,y]);
      d_tested_recent_msm[i,j] ~ binomial(d_denom2, pr_rec_tested_r2[i,3,y]);
    }
  }
  // NSFG tested in past 12 months, women and MSW, ages 15-44, 2011-2019
  for (i in 1:3) {
    for (j in 1:9) {
      int y = dm[j];
      d_tested_recent_m2[i,j] ~ binomial(d_denom2, pr_rec_tested[i,2,y]);
      d_tested_recent_f2[i,j] ~ binomial(d_denom2, pr_rec_tested[i,1,y]);
    }
  }
  // BRFSS tested in past 12 and 36 months, women and men, all ages, 2011-2024
  for (i in 1:ag) {
    for (j in 1:14) {
      int y = brfss_years[j];
      d_tested_recent_f3[i,j]   ~ binomial(d_denom, pr_rec_tested2[i,1,y]);
      d_tested_recent_men3[i,j] ~ binomial(d_denom, pr_rec_tested2[i,2,y]);
      d_tested_36m_f3[i,j]      ~ binomial(d_denom, pr_rec36m_tested[i,1,y-2]);
      d_tested_36m_men3[i,j]    ~ binomial(d_denom, pr_rec36m_tested[i,2,y-2]);
    }
  }
}

generated quantities {
  array[ag,s,timespan] real Ntot;                    // population by age and population group
  array[ag,s,r,timespan] real Nrisk_prop;            // share in each need group
  array[ag, s, 2, timespan] real prop_retest;  // share of tests in the year that are repeat tests
  for (y0 in 1:timespan) for (i in 1:ag) for (k in 1:s) {
    Ntot[i,k,y0] = Ntot_risk[i,k,1,y0] + Ntot_risk[i,k,2,y0];
    for (c in 1:r) {
      Nrisk_prop[i,k,c,y0] = Ntot_risk[i,k,c,y0] / Ntot[i,k,y0];
      prop_retest[i,k,c,y0] = test_nums[i,k,c,y0] > 0 ? test_rec_nums[i,k,c,y0] / test_nums[i,k,c,y0] : 0;
    }
  }
}
