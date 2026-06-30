<<<<<<< HEAD
# Set up data for running the dynamic model.
# Base model with temperature

# load in packages
using Pkg
#Pkg.add("RData")

using BasisMatrices,LinearAlgebra,Parameters,Optim,QuantEcon,DataFrames,SparseArrays,Arpack,Roots,Interpolations,Distributions, CSV, RData
using JLD2,Random,JLD, StatsPlots, Statistics, Dates

#############################################################
########### SEtup Data   ####################################
#############################################################

# different data frame
df = CSV.read("Data/Step3_Hur_large.csv", DataFrame)

const SCALE = 1622.4
df.tfl_bin .= df.tfl_bin ./ SCALE

# generate random variables.
T = length(unique(df.trip)) # 470
N = length(unique(df.id)) # 166
# guess of parameters
first_guess = [-3., 19., 17., 5.]
#       cons, lin inv, quad inv, hur c,

#############################################################
########### Build Value Function ############################
#############################################################


@with_kw mutable struct HHModel
    δ::Float64 = 0.95   # Discount Factor

    # don't use two of the sizes, had to adjust option set

   
    x_vec = [0.0, 96.0, 101.4, 128., 192.0, 202.8, 256.0, 288.0, 304.2, 
            384.0, 405.6, 512.0, 811.2, 1216.8, 1622.4] ./ SCALE

    ī = 1.0
    i̲ = 8 / SCALE

  
    # expected values of omegas
    ev96 = mean(skipmissing(df[:,:om96_hur]))
    ev101 = mean(skipmissing(df[:,:om101_hur]))
    ev128 = mean(skipmissing(df[:,:om128_hur]))
    ev192 = mean(skipmissing(df[:,:om192_hur]))
    ev202 = mean(skipmissing(df[:,:om202_hur]))
    ev256 = mean(skipmissing(df[:,:om256_hur]))
    ev288 = mean(skipmissing(df[:,:om288_hur]))
    ev304 = mean(skipmissing(df[:,:om304_hur]))
    ev405 = mean(skipmissing(df[:,:om405_hur]))
    ev512 = mean(skipmissing(df[:,:om512_hur]))
    ev384 = mean(skipmissing(df[:,:om384_hur]))
    ev811 = mean(skipmissing(df[:,:om811_hur]))
    ev1216 = mean(skipmissing(df[:,:om1216_hur]))
    ev1622 = mean(skipmissing(df[:,:om1622_hur]))

    om_vec = [0.0, ev96, ev101, ev128, ev192, ev202, ev256, ev288, ev304, ev384, ev405,ev512, ev811, ev1216, ev1622]

    Nh = 3
    Πh = [1. 0. 0.
          0. 0. 1.
          1. 0. 0.]

    #Inventory Grid Parameters
    Ni::Int64 = 30 #Number of grid points for splines

    #Solution
    k::Int = 1 #type of interpolation
    Vf::Vector{Interpoland} = Interpoland[]
    cf::Vector{Interpoland} = Interpoland[]
end;


function setupgrids(HH::HHModel)
    @unpack i̲,ī,Ni,k,Nh = HH

    #Compute grid on inventory
    igrid = LinRange(i̲,ī,Ni)
    
    #First guess of interpolation functions
    ibasis = Basis(SplineParams(igrid, 0, k))
    i = nodes(ibasis)[1]    

    Vf = HH.Vf = Vector{Interpoland}(undef,Nh)
    cf = HH.cf = Vector{Interpoland}(undef,Nh)
    for s in 1:Nh
        c = @. i+0.0001
        V = (c)./(1-0.95)

        Vf[s]= Interpoland(ibasis,V)
        cf[s]= Interpoland(ibasis,c)
    end

end;

# Test
# HH = HHModel()
# setupgrids(HH)

function optimalPolicy(HH, i, Vf′, h, guess)
    @unpack x_vec, om_vec, δ, Nh, Πh = HH
    γ, β_1, β_2, α_1 = guess

    hur = (h == 3) ? 1.0 : 0.0

    Nx = length(x_vec)
    V_vec = zeros(Float64, Nx)
    c_vec = similar(x_vec)

    for idx in 1:Nx
        x_val = x_vec[idx]
        om = om_vec[idx]

        # ✅ scalar objective (correct for bounded optimize)
        function objf(c)
            i′ = i + x_val - c

            if c <= 0.0 || i′ <= 0.0
                return Inf
            end

            # ✅ properly scaled components
            
            flow = γ*log(1+c) + 10* α_1 * hur * log(1+c)

            cost = β_1 * i′ + β_2 * i′^2 +5.0 * exp(-5.0 * i′)

            cont = 0.0
            @inbounds for h′ in 1:Nh
                cont += Vf′[h′](i′) * Πh[h, h′]
            end

            value = flow - 1.5*cost + 0.1*om + δ * cont- c^2

            return -value   # negative for minimization
        end

        # ✅ correct bounded scalar optimization
        res = optimize(objf, 1e-6, i + x_val - 1e-6)

        c_star = Optim.minimizer(res)
        V_vec[idx] = -Optim.minimum(res)
        c_vec[idx] = c_star
    end

    # ✅ log-sum-exp aggregation
    maxV = maximum(V_vec)
    logsum = maxV + log(sum(exp.(V_vec .- maxV)))

    return (V = logsum, c_vec = c_vec)
end


function iterateBellman(HH,Vf′,guess)
    @unpack Ni,Nh = HH
    Vf = Vector{Interpoland}(undef,length(Vf′))
    Vout = zeros(Ni)
   
    # 
    for h in 1:Nh
        basis = Vf′[h].basis
        grid = nodes(basis)[1]
        
        Threads.@threads for i in 1:Ni
            Vout[i] = optimalPolicy(HH,grid[i],Vf′,h,guess).V
        end 

        Vf[h] = Interpoland(basis,Vout)
    end
 
    return Vf
end;


function solveBellman!(guess)
    HH = HHModel()
    setupgrids(HH)
 
    Nh = HH.Nh
    diff_old = 100_000.
    diff_new = 100.
    num_diff_great = 0.

    Vf′ = copy(HH.Vf)

    # change it so that it changes the criteria down a magnitude each time. If the magnitude gets bigger than -2 to bad guess. 
    diff_crit = 1e-4

    while diff_new > diff_crit
        HH.Vf = iterateBellman(HH,Vf′,guess)
        diff_old = diff_new
        
        diff_new = 0.0
        for h in 1:Nh
            d = norm(Vf′[h].coefs .- HH.Vf[h].coefs, Inf)
            if d > diff_new
                diff_new = d
            end
        end

        #println(diff_new)
        Vf′ = HH.Vf

        if diff_new>diff_old
            num_diff_great = num_diff_great+1
            #println(num_diff_great)
        end

        if num_diff_great >= 50.
            break
        end

    
    end

    println("Value Function Found")
    return HH,Vf′
end;

#@time HH,Vf′ = solveBellman!(first_guess)
# best time 19.37 seconds sec

# test that bellman is changing for different guesses

#HH1, Vf1 = solveBellman!(first_guess)
#HH2, Vf2 = solveBellman!(first_guess .+ [1.0,0,0,0])

#println(maximum(abs.(Vf1[1].coefs .- Vf2[1].coefs)))

#############################################################
########### Solve For Consumption ###########################
#############################################################


function SolveConsumption(HH, guess, x, i, hur, h, Vf′)
    @unpack δ, Nh, Πh = HH
    γ, β_1, β_2, α_1 = guess

    function objf(z)
        c = z[1]
        i′ = i + x - c

        if c <= 0.0 || i′ < 0.0
            return 1e10
        end    
        
        cont = 0.0
        for h′ in 1:Nh
            cont += Vf′[h′](i′) * Πh[h, h′]
        end

       
        flow = γ*log(1+c) + 10* α_1 * hur * log(1+c)

        cost = β_1 * i′ + β_2 * i′^2 +  5.0 * exp(-5.0 * i′)


        value = flow -1.5* cost +δ*cont - c^2
        return -value
    end

    res = optimize(objf, [max(0.1, i/2)])

    return -res.minimum[1], res.minimizer[1]
end


# fill in the unobserved data over time and calculate the simplified value function. 
function UpdateData(HH, guess, df, Vf′)
    @unpack i̲, ī, Ni = HH

    n = nrow(df)

    # Arrays
    i_arr = zeros(Float64, n)
    c_arr = zeros(Float64, n)
    M_arr = zeros(Float64, n)

    # Extract columns once
    trip = df.trip
    xdata = df.tfl_bin
    hur_data = df.Landfall
    hstate = df.hstate

    # Initial inventory distribution
    igrid = LinRange(i̲, ī, Ni)
    i_mean = mean(igrid)
    i_sd = std(igrid)

    Random.seed!(10171996)

    ##################################################
    # FIRST SEGMENT: ONLY BUILD i PATH (no need for M/c storage)
    ##################################################

    for t in 1:(n-1)
        if trip[t] > 10
            continue
        end

        if trip[t] == 1
            i_arr[t] = rand(Truncated(Normal(i_mean, i_sd), 0.0, Inf))
        end

        i = i_arr[t]
        x = xdata[t]
        hur = hur_data[t]
        h = hstate[t]

        # Only compute c (ignore M)
        _, c = SolveConsumption(HH, guess, x, i, hur, h, Vf′)

        if trip[t] < 10
            i_arr[t+1] = i + x - c
        end
    end

    ##################################################
    # Estimate distribution at t = 10
    ##################################################

    mask10 = (trip .== 10)
    i_mean2 = mean(i_arr[mask10])
    i_sd2 = std(i_arr[mask10])

    ##################################################
    # SECOND SEGMENT: FULL COMPUTATION
    ##################################################

    for t in 1:(n-1)
        if trip[t] <= 10
            continue
        end

        if trip[t] == 11
            i_arr[t] = rand(Truncated(Normal(i_mean2, i_sd2), 0.0, Inf))
        end

        i = i_arr[t]
        x = xdata[t]
        hur = hur_data[t]
        h = hstate[t]

        M_arr[t], c_arr[t] = SolveConsumption(HH, guess, x, i, hur, h, Vf′)

        if trip[t] < 470
            i_arr[t+1] = i + x - c_arr[t]
        end
    end

    ##################################################
    # Return ONLY second segment (what you actually use)
    ##################################################

    keep_mask = (trip .> 10)

    df2 = df[keep_mask, :]
    df2.i = i_arr[keep_mask]
    df2.c = c_arr[keep_mask]
    df2.M = M_arr[keep_mask]

    return df2
end


#@time newdf=UpdateData(HH,guess,df,Vf′)
# time 3.71 sec

#plot(c_data[:,1:5]*1624)
#plot(i_data[:,1:5]*1624)
#plot(M_data[:,1:5])

#############################################################
########### Maximize Likelihoood ############################
#############################################################
function GetPolicyRule(HH, Vf′, guess)
    Nh = length(Vf′)
    Nx = length(HH.x_vec)

    Cf = [Vector{Interpoland}(undef, Nx) for _ in 1:Nh]

    for s in 1:Nh
        basis = Vf′[s].basis
        grid = nodes(basis)[1]

        # ✅ call optimalPolicy ONCE per grid point
        pol = [optimalPolicy(HH, i, Vf′, s, guess) for i in grid]

        for choice in 1:Nx
            cvals = [pol[j].c_vec[choice] for j in 1:length(grid)]
            Cf[s][choice] = Interpoland(basis, cvals)
        end
    end

    return Vf′, nothing, nothing, Cf
end

# test that policy is updating correctly
#_, _, _, Cf1 = GetPolicyRule(HH1, Vf1, first_guess)
#_, _, _, Cf2 = GetPolicyRule(HH2, Vf2, first_guess .+ [1.0,0,0,0])

#println(maximum(abs.(Cf1[1][1].coefs .- Cf2[1][1].coefs)))


function EvalPolicy(HH, guess, x_index, x, i, hur, h, Vf′, Cf)
    @unpack δ, Nh, Πh = HH
    γ, β_1, β_2, α_1 = guess

    
    c_raw = Cf[h][x_index](i)

    # enforce feasibility
    c = clamp(c_raw, 1e-6, i + x - 1e-6)

    om = HH.om_vec[x_index]

    val = c
    if !isfinite(val) || val <= 1e-8
        return -100.
    end

    i′ = i + x - c
    if !isfinite(i′) || i′ <= 0
        return -100.
    end

    # objective (same as before)
    
    flow = γ*log(1+c) + 10*α_1 * hur * log(1+c)

    cost = β_1 * i′ + β_2 * i′^2 +  5.0 * exp(-5.0 * i′)


    cont = 0.0
    for h′ in 1:Nh
        cont += Vf′[h′](i′) * Πh[h, h′]
    end

    return flow -1.5* cost + 0.1*om + δ*cont -c^2
end


function SolveInd(hhdf, t, x_vec, guess, Vf′, HH, Cf, M_cache)

    x = hhdf.tfl_bin[t]
    hur = hhdf.Landfall[t]
    h = hhdf.hstate[t]
    i = hhdf.i[t]

   @views om_new_vec = Vector(hhdf[t, 9:22])

    # --- compute M values for all choices using policy ---
    @inbounds for choice in 1:length(x_vec)
       M_cache[choice] = EvalPolicy(HH, guess, choice, x_vec[choice], i,hur, h, Vf′, Cf)
    end

    # --- build utility vector ---
    vals = similar(M_cache)

    # choice 1 (x = 0, no omega/epsilon)
    
    om_centered = om_new_vec .- mean(om_new_vec)

    
    vals[1] = 3.0 * M_cache[1] + 0.1 * (-mean(om_new_vec))

    for choice in 2:length(x_vec)
        vals[choice] = 0.1 * om_centered[choice-1] + 3.0 * M_cache[choice]
    end

    max_val = maximum(vals)

    # subtract max BEFORE exponentiation (standard log-sum-exp trick)
    vals_shifted = vals .- max_val
    
    denom = sum(exp.(vals_shifted))

    denom_log = max_val + log(denom)


    # --- index of observed choice ---
   
    x_index = findfirst(isequal(x), x_vec)

    if x_index === nothing
        return -50.0   # safe fallback consistent with your truncation
    end


    # --- log probability ---
    log_p = vals[x_index] - denom_log
    log_p = max(log_p, -25.0)


    return log_p
end

# Solve for the likelihood of the purchases seen given the geussed parameters.
function CalculateLike(HH, guess, df, Vf′)

    if length(Vf′) == 0
        return NaN
    end

    @unpack x_vec = HH

    Random.seed!(10171996)

    newdf = UpdateData(HH, guess, df, Vf′)

    # preserve trimming
    newdf = newdf[newdf.trip .<= T-10, :]

    # compute policy once
    Vf, iprimef, xf, Cf = GetPolicyRule(HH, Vf′, guess)

    prob_vec = Vector{Float64}(undef, N)

    # ✅ PRECOMPUTE household indices (CRITICAL FIX)
    id = newdf.id
    id_groups = [findall(id .== n) for n in 1:N]

    Threads.@threads for n in 1:N

        M_cache = Vector{Float64}(undef, length(x_vec))
        idx = id_groups[n]

        ll_sum = 0.0

        for k in 1:(length(idx)-1)
            t = idx[k]

            log_p = SolveInd(newdf, t, x_vec, guess, Vf′, HH, Cf, M_cache)

            if !isnan(log_p) && isfinite(log_p)
                ll_sum += log_p
            end
        end

        prob_vec[n] = ll_sum
    end

    return mean(prob_vec)
end

# @time CalculateLike(HH,guess,df,Vf′)
# old code time and likelihood: time = 780; LL = 95.9743
# new time = 261.4743; LL = 95.9743

#LL1 = CalculateLike(HH1, first_guess, df, Vf1)
#LL2 = CalculateLike(HH2, first_guess .+ [1.0,0,0,0], df, Vf2)

#println(LL1-LL2)


#Function that takes the negative log likelihood and guess of parameters to solve for the parameters that will maximize the LL.

function Solver(guess,df,best_obj_so_far,last_good_guess,iter_since_last,best_guess_so_far)
        guess = guess

    function EstimatorObjective(guess)

        iter_since_last[1] += 1.
        likelihood = 0.0
        
        try
            HH,Vf′ = solveBellman!(guess)

            likelihood = -1*CalculateLike(HH,guess,df,Vf′)
    
        catch y
            println("Got an error: $y")
            println("\tguess was $guess")
            println("\tlast_good_guess is $last_good_guess")
            if y == InterruptException()
            throw(y)
            end
            return NaN
        end

        if likelihood < best_obj_so_far[1]
            best_obj_so_far[1] = likelihood
            best_guess_so_far = guess
            save("Data/best/estimator_Hur.jld", "best_params", best_guess_so_far, "best_obj", likelihood)
        end
        
        if iter_since_last[1] > 50.
            println("It's been 50 executions. Current best is $(best_obj_so_far[1]) with parameters $(best_guess_so_far)")
            iter_since_last[1] = 0.
        end
        
        println("Guess was $guess, likelihood is $likelihood, iter $iter_since_last")
        
    return likelihood
    end

    res = optimize(EstimatorObjective,guess)

    return res
end

#best_save = load("Data/best/estimator_Hur.jld") 
#guess = best_save["best_params"] 
#       cons,  temp,  lin inv, quad inv
#best_obj_so_far = [best_save["best_obj"]] 

#guess = [10., 10., 10., 10.]
best_obj_so_far = [100_000.]
last_good_guess = first_guess
iter_since_last = [0.0]
best_guess_so_far = first_guess
res = Solver(first_guess,df,best_obj_so_far,last_good_guess,iter_since_last,best_guess_so_far)


beta_vec = res.minimizer
final_like = -res.minimum   

# betas c = -21.908998304709282, -30.474578190832425, 185.46009431660627, -26.136293351381553
# LL = -656.569680834551

save("Data/best/results_large.jld", "hur_parameters", beta_vec, "hur_likelihood", final_like)

res = load("Data/best/results_large.jld")
beta_vec = res["hur_parameters"] 

###########################
### Get Stardard Errors ###
###########################


function FullLikelihood(HH, guess, df, Vf′)

    if length(Vf′) == 0
        return NaN
    end

    @unpack x_vec = HH

    Random.seed!(10171996)

    newdf = UpdateData(HH, guess, df, Vf′)

    # preserve trimming
    newdf = newdf[newdf.trip .<= T-10, :]

    # compute policy once
    Vf, iprimef, xf, Cf = GetPolicyRule(HH, Vf′, guess)

    prob_vec = Vector{Float64}(undef, N)

    # ✅ PRECOMPUTE household indices (CRITICAL FIX)
    id = newdf.id
    id_groups = [findall(id .== n) for n in 1:N]

    for n in 1:N

        M_cache = Vector{Float64}(undef, length(x_vec))
        idx = id_groups[n]

        ll_sum = 0.0

        for k in 1:(length(idx)-1)
            t = idx[k]

            log_p = SolveInd(newdf, t, x_vec, guess, Vf′, HH, Cf, M_cache)

            if !isnan(log_p) && isfinite(log_p)
                ll_sum += log_p
            end
        end

        prob_vec[n] = ll_sum
    end

    return prob_vec
end



function StandardErrors(new_guess,df)
    println("Generating standard errors...")
    HH,Vf′ = solveBellman!(new_guess)
    base_like = FullLikelihood(HH,new_guess,df,Vf′)
    P = length(new_guess)
  
    # reserve space
    diff_likes = Array{Float64}(undef, N, P)
    diff_vec   = zeros(Float64, P)

    for p in 1:P
        diff = 0.05 * max(abs(new_guess[p]), 1.0)
        diff_vec[p] = diff

        new_par = deepcopy(new_guess)
        new_par[p] += diff

        HH_new, Vf_new = solveBellman!(new_par)
        diff_likes[:,p] = FullLikelihood(HH_new, new_par, df, Vf_new)
    end

    # correct elementwise division
    grads = similar(diff_likes)
    for p in 1:P
        grads[:,p] = (diff_likes[:,p] .- base_like) ./ diff_vec[p]
    end

    infomat = Array{BigFloat}(undef, P,P) 
    infomat = (grads[1,:] * grads[1,:]')
    for n in 2:N
      infomat .+= (grads[n,:] * grads[n,:]')
    end
  
    std_err = sqrt.(LinearAlgebra.diag(inv(infomat)))
  
    # now print it out
    println("Standard errors!")
  
    #println("Weighted Log Likelihood & $(sum(base_like)) \\")
    #println("Observations & $(length(base_like))")

    return std_err
end

#best_save = load("Data/best/estimator_best.jld")
# beta_vec = best_save["best_params"]
#new_guess = beta_vec

std_errors = StandardErrors(beta_vec,df)
# standard errors: 0.009036049957176986
# 0.00017773677716741935
# 0.0009938043274224304
# 8.901369861979941e8

#########################################
### Get Outputs for graphs and charts ###
#########################################
function GetFinalPolicy(HH, Vf′, guess)

    Nh = length(Vf′)
    Nx = length(HH.x_vec)

    Cf  = Vector{Interpoland}(undef, Nh)
    Ipf = Vector{Interpoland}(undef, Nh)
    Xpf = Vector{Interpoland}(undef, Nh)

    for s in 1:Nh
        basis = Vf′[s].basis
        grid  = nodes(basis)[1]

        cvals  = zeros(length(grid))
        ipvals = zeros(length(grid))
        xvals  = zeros(length(grid))

        # pre-solve policies
        pol = [optimalPolicy(HH, i, Vf′, s, guess) for i in grid]

        for j in 1:length(grid)
            i = grid[j]

            c_choices  = pol[j].c_vec
            ip_choices = similar(c_choices)

            for choice in 1:Nx
                ip_choices[choice] = i + HH.x_vec[choice] - c_choices[choice]
            end

            # -------------------------------------------------
            # Reconstruct V_choices (needed for probabilities)
            # -------------------------------------------------
            V_choices = zeros(Nx)

            for choice in 1:Nx
                x = HH.x_vec[choice]
                c = c_choices[choice]
                i′ = ip_choices[choice]

                flow = guess[1]*log(1+c) + 10*guess[4] *((s==3) ? 1.0 : 0.0) * log(1+c)

                cost = guess[2] * i′ + guess[3] * i′^2 +  5.0 * exp(-5.0 * i′)

                cont = 0.0
                for h′ in 1:HH.Nh
                    cont += Vf′[h′](i′) * HH.Πh[s,h′]
                end

                V_choices[choice] =
                    flow - 1.5*cost +
                    0.1*HH.om_vec[choice] +
                    HH.δ*cont - c^2
            end

            # -------------------------------------------------
            # Logit probabilities
            # -------------------------------------------------
            vmax = maximum(V_choices)
            probs = exp.(V_choices .- vmax)
            probs ./= sum(probs)

            # -------------------------------------------------
            # Expected policies
            # -------------------------------------------------
            cvals[j]  = sum(probs .* c_choices)
            ipvals[j] = sum(probs .* ip_choices)
            xvals[j]  = sum(probs .* HH.x_vec)
        end

        Cf[s]  = Interpoland(basis, cvals)
        Ipf[s] = Interpoland(basis, ipvals)
        Xpf[s] = Interpoland(basis, xvals)
    end

    return Vf′, Ipf, Xpf, Cf
end

HH,Vf′ = solveBellman!(beta_vec)
Vf,iprimef,xf,Cf = GetFinalPolicy(HH,Vf′,beta_vec)
igrid = LinRange(0,HH.ī,HH.Ni)*SCALE

plot(igrid,Vf[1].coefs,xlabel="Inventory Today",ylabel="Value", label="clear skies", legend=true, size=(1600, 1000), thickness_scaling=2)
plot!(igrid,Vf[2].coefs, label="threat")
plot!(igrid,Vf[2].coefs, label = "landfall")

plot(igrid,iprimef[1].coefs*SCALE,xlabel="Inventory Today",ylabel="Inventory Tomorrow", label = "clear skies",legend = true,size=(1600, 1000), thickness_scaling=2)
plot!(igrid, iprimef[2].coefs*SCALE, label = "threat")
plot!(igrid, iprimef[3].coefs*SCALE, label = "landfall")

plot(igrid,xf[1].coefs*SCALE,xlabel="Inventory Today",ylabel="Purchases",label = "clear skies", legend = true,size=(1600, 1000), thickness_scaling=2)
plot!(igrid,xf[2].coefs*SCALE, label="threat")
plot!(igrid,xf[3].coefs*SCALE, label = "landfall")

plot(igrid,Cf[1].coefs*SCALE,xlabel="Inventory Today",ylabel="Consumption",label="clear skies",legend = true,size=(1600, 1000), thickness_scaling=2)
plot!(igrid,Cf[2].coefs*SCALE, label = "threat")
plot!(igrid,Cf[3].coefs*SCALE, label = "landfall")

final_df  = UpdateData(HH, beta_vec, df, Vf′)

CSV.write("Data/Final_Hur_large.csv" , final_df)
=======
# Set up data for running the dynamic model.
# Base model with temperature

# load in packages
using Pkg
#Pkg.add("RData")

using BasisMatrices,LinearAlgebra,Parameters,Optim,QuantEcon,DataFrames,SparseArrays,Arpack,Roots,Interpolations,Distributions, CSV, RData
using JLD2,Random,JLD, StatsPlots, Statistics, Dates

#############################################################
########### SEtup Data   ####################################
#############################################################

# different data frame
df = CSV.read("Data/Step3_Hur_large.csv", DataFrame)

const SCALE = 1622.4
df.tfl_bin .= df.tfl_bin ./ SCALE

# generate random variables.
T = length(unique(df.trip)) # 470
N = length(unique(df.id)) # 166
# guess of parameters
first_guess = [-3., 19., 17., 5.]
#       cons, lin inv, quad inv, hur c,

#############################################################
########### Build Value Function ############################
#############################################################


@with_kw mutable struct HHModel
    δ::Float64 = 0.95   # Discount Factor

    # don't use two of the sizes, had to adjust option set

   
    x_vec = [0.0, 96.0, 101.4, 128., 192.0, 202.8, 256.0, 288.0, 304.2, 
            384.0, 405.6, 512.0, 811.2, 1216.8, 1622.4] ./ SCALE

    ī = 1.0
    i̲ = 8 / SCALE

  
    # expected values of omegas
    ev96 = mean(skipmissing(df[:,:om96_hur]))
    ev101 = mean(skipmissing(df[:,:om101_hur]))
    ev128 = mean(skipmissing(df[:,:om128_hur]))
    ev192 = mean(skipmissing(df[:,:om192_hur]))
    ev202 = mean(skipmissing(df[:,:om202_hur]))
    ev256 = mean(skipmissing(df[:,:om256_hur]))
    ev288 = mean(skipmissing(df[:,:om288_hur]))
    ev304 = mean(skipmissing(df[:,:om304_hur]))
    ev405 = mean(skipmissing(df[:,:om405_hur]))
    ev512 = mean(skipmissing(df[:,:om512_hur]))
    ev384 = mean(skipmissing(df[:,:om384_hur]))
    ev811 = mean(skipmissing(df[:,:om811_hur]))
    ev1216 = mean(skipmissing(df[:,:om1216_hur]))
    ev1622 = mean(skipmissing(df[:,:om1622_hur]))

    om_vec = [0.0, ev96, ev101, ev128, ev192, ev202, ev256, ev288, ev304, ev384, ev405,ev512, ev811, ev1216, ev1622]

    Nh = 3
    Πh = [1. 0. 0.
          0. 0. 1.
          1. 0. 0.]

    #Inventory Grid Parameters
    Ni::Int64 = 30 #Number of grid points for splines

    #Solution
    k::Int = 1 #type of interpolation
    Vf::Vector{Interpoland} = Interpoland[]
    cf::Vector{Interpoland} = Interpoland[]
end;


function setupgrids(HH::HHModel)
    @unpack i̲,ī,Ni,k,Nh = HH

    #Compute grid on inventory
    igrid = LinRange(i̲,ī,Ni)
    
    #First guess of interpolation functions
    ibasis = Basis(SplineParams(igrid, 0, k))
    i = nodes(ibasis)[1]    

    Vf = HH.Vf = Vector{Interpoland}(undef,Nh)
    cf = HH.cf = Vector{Interpoland}(undef,Nh)
    for s in 1:Nh
        c = @. i+0.0001
        V = (c)./(1-0.95)

        Vf[s]= Interpoland(ibasis,V)
        cf[s]= Interpoland(ibasis,c)
    end

end;

# Test
# HH = HHModel()
# setupgrids(HH)

function optimalPolicy(HH, i, Vf′, h, guess)
    @unpack x_vec, om_vec, δ, Nh, Πh = HH
    γ, β_1, β_2, α_1 = guess

    hur = (h == 3) ? 1.0 : 0.0

    Nx = length(x_vec)
    V_vec = zeros(Float64, Nx)
    c_vec = similar(x_vec)

    for idx in 1:Nx
        x_val = x_vec[idx]
        om = om_vec[idx]

        # ✅ scalar objective (correct for bounded optimize)
        function objf(c)
            i′ = i + x_val - c

            if c <= 0.0 || i′ <= 0.0
                return Inf
            end

            # ✅ properly scaled components
            
            flow = γ*log(1+c) + 10* α_1 * hur * log(1+c)

            cost = β_1 * i′ + β_2 * i′^2 +5.0 * exp(-5.0 * i′)

            cont = 0.0
            @inbounds for h′ in 1:Nh
                cont += Vf′[h′](i′) * Πh[h, h′]
            end

            value = flow - 1.5*cost + 0.1*om + δ * cont- c^2

            return -value   # negative for minimization
        end

        # ✅ correct bounded scalar optimization
        res = optimize(objf, 1e-6, i + x_val - 1e-6)

        c_star = Optim.minimizer(res)
        V_vec[idx] = -Optim.minimum(res)
        c_vec[idx] = c_star
    end

    # ✅ log-sum-exp aggregation
    maxV = maximum(V_vec)
    logsum = maxV + log(sum(exp.(V_vec .- maxV)))

    return (V = logsum, c_vec = c_vec)
end


function iterateBellman(HH,Vf′,guess)
    @unpack Ni,Nh = HH
    Vf = Vector{Interpoland}(undef,length(Vf′))
    Vout = zeros(Ni)
   
    # 
    for h in 1:Nh
        basis = Vf′[h].basis
        grid = nodes(basis)[1]
        
        Threads.@threads for i in 1:Ni
            Vout[i] = optimalPolicy(HH,grid[i],Vf′,h,guess).V
        end 

        Vf[h] = Interpoland(basis,Vout)
    end
 
    return Vf
end;


function solveBellman!(guess)
    HH = HHModel()
    setupgrids(HH)
 
    Nh = HH.Nh
    diff_old = 100_000.
    diff_new = 100.
    num_diff_great = 0.

    Vf′ = copy(HH.Vf)

    # change it so that it changes the criteria down a magnitude each time. If the magnitude gets bigger than -2 to bad guess. 
    diff_crit = 1e-4

    while diff_new > diff_crit
        HH.Vf = iterateBellman(HH,Vf′,guess)
        diff_old = diff_new
        
        diff_new = 0.0
        for h in 1:Nh
            d = norm(Vf′[h].coefs .- HH.Vf[h].coefs, Inf)
            if d > diff_new
                diff_new = d
            end
        end

        #println(diff_new)
        Vf′ = HH.Vf

        if diff_new>diff_old
            num_diff_great = num_diff_great+1
            #println(num_diff_great)
        end

        if num_diff_great >= 50.
            break
        end

    
    end

    println("Value Function Found")
    return HH,Vf′
end;

#@time HH,Vf′ = solveBellman!(first_guess)
# best time 19.37 seconds sec

# test that bellman is changing for different guesses

#HH1, Vf1 = solveBellman!(first_guess)
#HH2, Vf2 = solveBellman!(first_guess .+ [1.0,0,0,0])

#println(maximum(abs.(Vf1[1].coefs .- Vf2[1].coefs)))

#############################################################
########### Solve For Consumption ###########################
#############################################################


function SolveConsumption(HH, guess, x, i, hur, h, Vf′)
    @unpack δ, Nh, Πh = HH
    γ, β_1, β_2, α_1 = guess

    function objf(z)
        c = z[1]
        i′ = i + x - c

        if c <= 0.0 || i′ < 0.0
            return 1e10
        end    
        
        cont = 0.0
        for h′ in 1:Nh
            cont += Vf′[h′](i′) * Πh[h, h′]
        end

       
        flow = γ*log(1+c) + 10* α_1 * hur * log(1+c)

        cost = β_1 * i′ + β_2 * i′^2 +  5.0 * exp(-5.0 * i′)


        value = flow -1.5* cost +δ*cont - c^2
        return -value
    end

    res = optimize(objf, [max(0.1, i/2)])

    return -res.minimum[1], res.minimizer[1]
end


# fill in the unobserved data over time and calculate the simplified value function. 
function UpdateData(HH, guess, df, Vf′)
    @unpack i̲, ī, Ni = HH

    n = nrow(df)

    # Arrays
    i_arr = zeros(Float64, n)
    c_arr = zeros(Float64, n)
    M_arr = zeros(Float64, n)

    # Extract columns once
    trip = df.trip
    xdata = df.tfl_bin
    hur_data = df.Landfall
    hstate = df.hstate

    # Initial inventory distribution
    igrid = LinRange(i̲, ī, Ni)
    i_mean = mean(igrid)
    i_sd = std(igrid)

    Random.seed!(10171996)

    ##################################################
    # FIRST SEGMENT: ONLY BUILD i PATH (no need for M/c storage)
    ##################################################

    for t in 1:(n-1)
        if trip[t] > 10
            continue
        end

        if trip[t] == 1
            i_arr[t] = rand(Truncated(Normal(i_mean, i_sd), 0.0, Inf))
        end

        i = i_arr[t]
        x = xdata[t]
        hur = hur_data[t]
        h = hstate[t]

        # Only compute c (ignore M)
        _, c = SolveConsumption(HH, guess, x, i, hur, h, Vf′)

        if trip[t] < 10
            i_arr[t+1] = i + x - c
        end
    end

    ##################################################
    # Estimate distribution at t = 10
    ##################################################

    mask10 = (trip .== 10)
    i_mean2 = mean(i_arr[mask10])
    i_sd2 = std(i_arr[mask10])

    ##################################################
    # SECOND SEGMENT: FULL COMPUTATION
    ##################################################

    for t in 1:(n-1)
        if trip[t] <= 10
            continue
        end

        if trip[t] == 11
            i_arr[t] = rand(Truncated(Normal(i_mean2, i_sd2), 0.0, Inf))
        end

        i = i_arr[t]
        x = xdata[t]
        hur = hur_data[t]
        h = hstate[t]

        M_arr[t], c_arr[t] = SolveConsumption(HH, guess, x, i, hur, h, Vf′)

        if trip[t] < 470
            i_arr[t+1] = i + x - c_arr[t]
        end
    end

    ##################################################
    # Return ONLY second segment (what you actually use)
    ##################################################

    keep_mask = (trip .> 10)

    df2 = df[keep_mask, :]
    df2.i = i_arr[keep_mask]
    df2.c = c_arr[keep_mask]
    df2.M = M_arr[keep_mask]

    return df2
end


#@time newdf=UpdateData(HH,guess,df,Vf′)
# time 3.71 sec

#plot(c_data[:,1:5]*1624)
#plot(i_data[:,1:5]*1624)
#plot(M_data[:,1:5])

#############################################################
########### Maximize Likelihoood ############################
#############################################################
function GetPolicyRule(HH, Vf′, guess)
    Nh = length(Vf′)
    Nx = length(HH.x_vec)

    Cf = [Vector{Interpoland}(undef, Nx) for _ in 1:Nh]

    for s in 1:Nh
        basis = Vf′[s].basis
        grid = nodes(basis)[1]

        # ✅ call optimalPolicy ONCE per grid point
        pol = [optimalPolicy(HH, i, Vf′, s, guess) for i in grid]

        for choice in 1:Nx
            cvals = [pol[j].c_vec[choice] for j in 1:length(grid)]
            Cf[s][choice] = Interpoland(basis, cvals)
        end
    end

    return Vf′, nothing, nothing, Cf
end

# test that policy is updating correctly
#_, _, _, Cf1 = GetPolicyRule(HH1, Vf1, first_guess)
#_, _, _, Cf2 = GetPolicyRule(HH2, Vf2, first_guess .+ [1.0,0,0,0])

#println(maximum(abs.(Cf1[1][1].coefs .- Cf2[1][1].coefs)))


function EvalPolicy(HH, guess, x_index, x, i, hur, h, Vf′, Cf)
    @unpack δ, Nh, Πh = HH
    γ, β_1, β_2, α_1 = guess

    
    c_raw = Cf[h][x_index](i)

    # enforce feasibility
    c = clamp(c_raw, 1e-6, i + x - 1e-6)

    om = HH.om_vec[x_index]

    val = c
    if !isfinite(val) || val <= 1e-8
        return -100.
    end

    i′ = i + x - c
    if !isfinite(i′) || i′ <= 0
        return -100.
    end

    # objective (same as before)
    
    flow = γ*log(1+c) + 10*α_1 * hur * log(1+c)

    cost = β_1 * i′ + β_2 * i′^2 +  5.0 * exp(-5.0 * i′)


    cont = 0.0
    for h′ in 1:Nh
        cont += Vf′[h′](i′) * Πh[h, h′]
    end

    return flow -1.5* cost + 0.1*om + δ*cont -c^2
end


function SolveInd(hhdf, t, x_vec, guess, Vf′, HH, Cf, M_cache)

    x = hhdf.tfl_bin[t]
    hur = hhdf.Landfall[t]
    h = hhdf.hstate[t]
    i = hhdf.i[t]

   @views om_new_vec = Vector(hhdf[t, 9:22])

    # --- compute M values for all choices using policy ---
    @inbounds for choice in 1:length(x_vec)
       M_cache[choice] = EvalPolicy(HH, guess, choice, x_vec[choice], i,hur, h, Vf′, Cf)
    end

    # --- build utility vector ---
    vals = similar(M_cache)

    # choice 1 (x = 0, no omega/epsilon)
    
    om_centered = om_new_vec .- mean(om_new_vec)

    
    vals[1] = 3.0 * M_cache[1] + 0.1 * (-mean(om_new_vec))

    for choice in 2:length(x_vec)
        vals[choice] = 0.1 * om_centered[choice-1] + 3.0 * M_cache[choice]
    end

    max_val = maximum(vals)

    # subtract max BEFORE exponentiation (standard log-sum-exp trick)
    vals_shifted = vals .- max_val
    
    denom = sum(exp.(vals_shifted))

    denom_log = max_val + log(denom)


    # --- index of observed choice ---
   
    x_index = findfirst(isequal(x), x_vec)

    if x_index === nothing
        return -50.0   # safe fallback consistent with your truncation
    end


    # --- log probability ---
    log_p = vals[x_index] - denom_log
    log_p = max(log_p, -25.0)


    return log_p
end

# Solve for the likelihood of the purchases seen given the geussed parameters.
function CalculateLike(HH, guess, df, Vf′)

    if length(Vf′) == 0
        return NaN
    end

    @unpack x_vec = HH

    Random.seed!(10171996)

    newdf = UpdateData(HH, guess, df, Vf′)

    # preserve trimming
    newdf = newdf[newdf.trip .<= T-10, :]

    # compute policy once
    Vf, iprimef, xf, Cf = GetPolicyRule(HH, Vf′, guess)

    prob_vec = Vector{Float64}(undef, N)

    # ✅ PRECOMPUTE household indices (CRITICAL FIX)
    id = newdf.id
    id_groups = [findall(id .== n) for n in 1:N]

    Threads.@threads for n in 1:N

        M_cache = Vector{Float64}(undef, length(x_vec))
        idx = id_groups[n]

        ll_sum = 0.0

        for k in 1:(length(idx)-1)
            t = idx[k]

            log_p = SolveInd(newdf, t, x_vec, guess, Vf′, HH, Cf, M_cache)

            if !isnan(log_p) && isfinite(log_p)
                ll_sum += log_p
            end
        end

        prob_vec[n] = ll_sum
    end

    return mean(prob_vec)
end

# @time CalculateLike(HH,guess,df,Vf′)
# old code time and likelihood: time = 780; LL = 95.9743
# new time = 261.4743; LL = 95.9743

#LL1 = CalculateLike(HH1, first_guess, df, Vf1)
#LL2 = CalculateLike(HH2, first_guess .+ [1.0,0,0,0], df, Vf2)

#println(LL1-LL2)


#Function that takes the negative log likelihood and guess of parameters to solve for the parameters that will maximize the LL.

function Solver(guess,df,best_obj_so_far,last_good_guess,iter_since_last,best_guess_so_far)
        guess = guess

    function EstimatorObjective(guess)

        iter_since_last[1] += 1.
        likelihood = 0.0
        
        try
            HH,Vf′ = solveBellman!(guess)

            likelihood = -1*CalculateLike(HH,guess,df,Vf′)
    
        catch y
            println("Got an error: $y")
            println("\tguess was $guess")
            println("\tlast_good_guess is $last_good_guess")
            if y == InterruptException()
            throw(y)
            end
            return NaN
        end

        if likelihood < best_obj_so_far[1]
            best_obj_so_far[1] = likelihood
            best_guess_so_far = guess
            save("Data/best/estimator_Hur.jld", "best_params", best_guess_so_far, "best_obj", likelihood)
        end
        
        if iter_since_last[1] > 50.
            println("It's been 50 executions. Current best is $(best_obj_so_far[1]) with parameters $(best_guess_so_far)")
            iter_since_last[1] = 0.
        end
        
        println("Guess was $guess, likelihood is $likelihood, iter $iter_since_last")
        
    return likelihood
    end

    res = optimize(EstimatorObjective,guess)

    return res
end

#best_save = load("Data/best/estimator_Hur.jld") 
#guess = best_save["best_params"] 
#       cons,  temp,  lin inv, quad inv
#best_obj_so_far = [best_save["best_obj"]] 

#guess = [10., 10., 10., 10.]
best_obj_so_far = [100_000.]
last_good_guess = first_guess
iter_since_last = [0.0]
best_guess_so_far = first_guess
res = Solver(first_guess,df,best_obj_so_far,last_good_guess,iter_since_last,best_guess_so_far)


beta_vec = res.minimizer
final_like = -res.minimum   

# betas c = -21.908998304709282, -30.474578190832425, 185.46009431660627, -26.136293351381553
# LL = -656.569680834551

save("Data/best/results_large.jld", "hur_parameters", beta_vec, "hur_likelihood", final_like)

res = load("Data/best/results_large.jld")
beta_vec = res["hur_parameters"] 

###########################
### Get Stardard Errors ###
###########################


function FullLikelihood(HH, guess, df, Vf′)

    if length(Vf′) == 0
        return NaN
    end

    @unpack x_vec = HH

    Random.seed!(10171996)

    newdf = UpdateData(HH, guess, df, Vf′)

    # preserve trimming
    newdf = newdf[newdf.trip .<= T-10, :]

    # compute policy once
    Vf, iprimef, xf, Cf = GetPolicyRule(HH, Vf′, guess)

    prob_vec = Vector{Float64}(undef, N)

    # ✅ PRECOMPUTE household indices (CRITICAL FIX)
    id = newdf.id
    id_groups = [findall(id .== n) for n in 1:N]

    for n in 1:N

        M_cache = Vector{Float64}(undef, length(x_vec))
        idx = id_groups[n]

        ll_sum = 0.0

        for k in 1:(length(idx)-1)
            t = idx[k]

            log_p = SolveInd(newdf, t, x_vec, guess, Vf′, HH, Cf, M_cache)

            if !isnan(log_p) && isfinite(log_p)
                ll_sum += log_p
            end
        end

        prob_vec[n] = ll_sum
    end

    return prob_vec
end



function StandardErrors(new_guess,df)
    println("Generating standard errors...")
    HH,Vf′ = solveBellman!(new_guess)
    base_like = FullLikelihood(HH,new_guess,df,Vf′)
    P = length(new_guess)
  
    # reserve space
    diff_likes = Array{Float64}(undef, N, P)
    diff_vec   = zeros(Float64, P)

    for p in 1:P
        diff = 0.05 * max(abs(new_guess[p]), 1.0)
        diff_vec[p] = diff

        new_par = deepcopy(new_guess)
        new_par[p] += diff

        HH_new, Vf_new = solveBellman!(new_par)
        diff_likes[:,p] = FullLikelihood(HH_new, new_par, df, Vf_new)
    end

    # correct elementwise division
    grads = similar(diff_likes)
    for p in 1:P
        grads[:,p] = (diff_likes[:,p] .- base_like) ./ diff_vec[p]
    end

    infomat = Array{BigFloat}(undef, P,P) 
    infomat = (grads[1,:] * grads[1,:]')
    for n in 2:N
      infomat .+= (grads[n,:] * grads[n,:]')
    end
  
    std_err = sqrt.(LinearAlgebra.diag(inv(infomat)))
  
    # now print it out
    println("Standard errors!")
  
    #println("Weighted Log Likelihood & $(sum(base_like)) \\")
    #println("Observations & $(length(base_like))")

    return std_err
end

#best_save = load("Data/best/estimator_best.jld")
# beta_vec = best_save["best_params"]
#new_guess = beta_vec

std_errors = StandardErrors(beta_vec,df)
# standard errors: 0.009036049957176986
# 0.00017773677716741935
# 0.0009938043274224304
# 8.901369861979941e8

#########################################
### Get Outputs for graphs and charts ###
#########################################
function GetFinalPolicy(HH, Vf′, guess)

    Nh = length(Vf′)
    Nx = length(HH.x_vec)

    Cf  = Vector{Interpoland}(undef, Nh)
    Ipf = Vector{Interpoland}(undef, Nh)
    Xpf = Vector{Interpoland}(undef, Nh)

    for s in 1:Nh
        basis = Vf′[s].basis
        grid  = nodes(basis)[1]

        cvals  = zeros(length(grid))
        ipvals = zeros(length(grid))
        xvals  = zeros(length(grid))

        # pre-solve policies
        pol = [optimalPolicy(HH, i, Vf′, s, guess) for i in grid]

        for j in 1:length(grid)
            i = grid[j]

            c_choices  = pol[j].c_vec
            ip_choices = similar(c_choices)

            for choice in 1:Nx
                ip_choices[choice] = i + HH.x_vec[choice] - c_choices[choice]
            end

            # -------------------------------------------------
            # Reconstruct V_choices (needed for probabilities)
            # -------------------------------------------------
            V_choices = zeros(Nx)

            for choice in 1:Nx
                x = HH.x_vec[choice]
                c = c_choices[choice]
                i′ = ip_choices[choice]

                flow = guess[1]*log(1+c) + 10*guess[4] *((s==3) ? 1.0 : 0.0) * log(1+c)

                cost = guess[2] * i′ + guess[3] * i′^2 +  5.0 * exp(-5.0 * i′)

                cont = 0.0
                for h′ in 1:HH.Nh
                    cont += Vf′[h′](i′) * HH.Πh[s,h′]
                end

                V_choices[choice] =
                    flow - 1.5*cost +
                    0.1*HH.om_vec[choice] +
                    HH.δ*cont - c^2
            end

            # -------------------------------------------------
            # Logit probabilities
            # -------------------------------------------------
            vmax = maximum(V_choices)
            probs = exp.(V_choices .- vmax)
            probs ./= sum(probs)

            # -------------------------------------------------
            # Expected policies
            # -------------------------------------------------
            cvals[j]  = sum(probs .* c_choices)
            ipvals[j] = sum(probs .* ip_choices)
            xvals[j]  = sum(probs .* HH.x_vec)
        end

        Cf[s]  = Interpoland(basis, cvals)
        Ipf[s] = Interpoland(basis, ipvals)
        Xpf[s] = Interpoland(basis, xvals)
    end

    return Vf′, Ipf, Xpf, Cf
end

HH,Vf′ = solveBellman!(beta_vec)
Vf,iprimef,xf,Cf = GetFinalPolicy(HH,Vf′,beta_vec)
igrid = LinRange(0,HH.ī,HH.Ni)*SCALE

plot(igrid,Vf[1].coefs,xlabel="Inventory Today",ylabel="Value", label="clear skies", legend=true, size=(1600, 1000), thickness_scaling=2)
plot!(igrid,Vf[2].coefs, label="threat")
plot!(igrid,Vf[2].coefs, label = "landfall")

plot(igrid,iprimef[1].coefs*SCALE,xlabel="Inventory Today",ylabel="Inventory Tomorrow", label = "clear skies",legend = true,size=(1600, 1000), thickness_scaling=2)
plot!(igrid, iprimef[2].coefs*SCALE, label = "threat")
plot!(igrid, iprimef[3].coefs*SCALE, label = "landfall")

plot(igrid,xf[1].coefs*SCALE,xlabel="Inventory Today",ylabel="Purchases",label = "clear skies", legend = true,size=(1600, 1000), thickness_scaling=2)
plot!(igrid,xf[2].coefs*SCALE, label="threat")
plot!(igrid,xf[3].coefs*SCALE, label = "landfall")

plot(igrid,Cf[1].coefs*SCALE,xlabel="Inventory Today",ylabel="Consumption",label="clear skies",legend = true,size=(1600, 1000), thickness_scaling=2)
plot!(igrid,Cf[2].coefs*SCALE, label = "threat")
plot!(igrid,Cf[3].coefs*SCALE, label = "landfall")

final_df  = UpdateData(HH, beta_vec, df, Vf′)

CSV.write("Data/Final_Hur_large.csv" , final_df)
>>>>>>> 607fa7880706d4bd7031eda6172564e2fe9dcb84
