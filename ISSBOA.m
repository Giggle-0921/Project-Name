function [Best_score, Best_pos, SBOA_IT_curve] = ISSBOA(N, T, lb, ub, dim, fobj)
    % Improved Secretary Bird Optimization Algorithm with Independent Thinking Mechanism
    % Input parameters:
    %   N        - Population size
    %   T        - Maximum number of iterations
    %   lb       - Lower bound of search space (scalar or 1*dim vector)
    %   ub       - Upper bound of search space (scalar or 1*dim vector)
    %   dim      - Dimension of the optimization problem
    %   fobj     - Objective function to be minimized
    % Output parameters:
    %   Best_score - Optimal fitness value obtained by the algorithm
    %   Best_pos   - Optimal position corresponding to the best fitness
    %   SBOA_IT_curve - Convergence curve of the algorithm during iterations
    % stagnation_threshold: Threshold for stagnation detection, default is 10
    
    stagnation_threshold = 10; % Default: stagnation is detected if no improvement for 10 consecutive iterations
    F = 0.8; % Differential evolution scaling factor
    
    % Initialize lower and upper bounds to 1*dim vectors
    lb = ones(1, dim) .* (lb);
    ub = ones(1, dim) .* (ub);
    
    %% Initialize population
    for i = 1:dim
        X(:, i) = lb(i) + rand(N, 1) .* (ub(i) - lb(i));
    end
    
    %% Calculate initial fitness values
    for i = 1:N
        M = X(i, :);
        fit(i) = fobj(M);
    end
    
    %% Initialize global optimal solution
    [best, location] = min(fit);
    Bast_P = X(location, :);
    fbest = best;
    
    %% Record historical optimal values for stagnation detection
    history_best = zeros(T, 1);
    stagnation_counter = 0; % Counter for stagnation iterations
    
    %% Main iteration loop
    for t = 1:T
        % Convergence factor (CF) calculation
        CF = (1 - t/T)^(2*t/T);
        
        %% Update global optimal solution
        [best, location] = min(fit);
        if best < fbest
            fbest = best;
            Bast_P = X(location, :);
            stagnation_counter = 0; % Reset stagnation counter when improvement occurs
        else
            stagnation_counter = stagnation_counter + 1; % Increment stagnation counter
        end
        
        history_best(t) = fbest;
        
        %% Trigger independent thinking mechanism
        if stagnation_counter >= stagnation_threshold
            % Reset stagnation counter
            stagnation_counter = 0;
            
            % Generate independent thinking solutions (20% of population size)
            num_independent = ceil(N/5); 
            X_independent = zeros(num_independent, dim);
            
            for i = 1:num_independent
                % Randomly select independent thinking generation strategy
                strategy = randi(3);
                r = randperm(N, 3);  
                switch strategy
                    case 1 % Strategy 1: Differential evolution-based generation
                        % Randomly select 3 distinct individuals from population
                                 
                        aa = X(r(1), :);
                        bb = X(r(2), :);
                        cc = X(r(3), :);

                        % Mutation operation
                        X_independent(i, :) = aa + F * (bb - cc);
                        
                    case 2 % Strategy 2: Opposition-based learning generation
                        r = randperm(N, 3); 
                        X_independent(i, :) = lb + ub - X(r(1), :);
                        
                    case 3 % Strategy 3: Random solution generation
                        X_independent(i, :) = lb + rand(1, dim) .* (ub - lb);
                end
                
                % Boundary handling for independent thinking solutions
                X_independent(i, :) = max(X_independent(i, :), lb);
                X_independent(i, :) = min(X_independent(i, :), ub);
            end
            
            % Calculate fitness of independent thinking solutions
            fit_independent = zeros(num_independent, 1);
            for i = 1:num_independent
                fit_independent(i) = fobj(X_independent(i, :));
            end
            
            % Replace the worst solutions with independent thinking solutions
            [~, worst_idx] = sort(fit, 'descend');
            replace_num = min(num_independent, length(worst_idx));
            
            for i = 1:replace_num
                X(worst_idx(i), :) = X_independent(i, :);
                fit(worst_idx(i)) = fit_independent(i);
            end
            
            % Update global optimal after independent thinking
            [best, location] = min(fit);
            if best < fbest
                fbest = best;
                Bast_P = X(location, :);
            end
        end
        
        %% Secretary bird predation strategy (odd iterations)
        if mod(t, 2) == 1
            for i = 1:N
                if t < T/3  % Stage 1: Search for prey
                    Rn = size(X, 1);
                    X_random_1 = randi([1, Rn]);
                    X_random_2 = randi([1, Rn]);
                    R1 = rand(1, dim);
                    X1 = X(i, :) + (X(X_random_1, :) - X(X_random_2, :)) .* R1;
                elseif t > T/3 && t < 2*T/3  % Stage 2: Approach prey
                    RB = randn(1, dim);
                    X1 = Bast_P + exp((t/T)^4) * (RB - 0.5) .* (Bast_P - X(i, :));
                else       % Stage 3: Attack prey
                    RL = 0.5 * Levy(dim);
                    X1 = Bast_P + CF * X(i, :) .* RL;
                end
                
                % Boundary constraint handling
                X1 = max(X1, lb);
                X1 = min(X1, ub);
                f_newP1 = fobj(X1);
                
                % Update solution if new fitness is better
                if f_newP1 <= fit(i)
                    X(i, :) = X1;
                    fit(i) = f_newP1;
                end
            end
        else
            %% Secretary bird escape strategy (even iterations)
            r = rand;
            k = randperm(N, 1);
            Xrandom = X(k, :);
            
            for i = 1:N
                if r < 0.5
                    %% C1: Hide using environmental factors
                    RB = rand(1, dim);
                    temp = sin((1 - t/T) * pi/2);
                    X2 = Bast_P + temp*temp * (2*RB - 1) .* X(i, :); % Eq.(5) S1
                else
                    %% C2: Escape from predators
                    K = round(1 + rand(1, 1));
                    R2 = rand(1, dim);
                    X2 = X(i, :) + R2 .* (Xrandom - K .* X(i, :));
                end
                
                % Boundary constraint handling
                X2 = max(X2, lb);
                X2 = min(X2, ub);
                f_newP2 = fobj(X2);
                
                % Update solution if new fitness is better
                if f_newP2 <= fit(i)
                    X(i, :) = X2;
                    fit(i) = f_newP2;
                end
            end
        end
        
        %% Record convergence process
        SBOA_IT_curve(t) = fbest;
        average(t) = mean(fit);    
    end
    
    % Assign final results to output variables
    Best_score = fbest;
    Best_pos = Bast_P;
end

%% Levy flight function
function o = Levy(d)
    % Generate Levy flight step size for optimization algorithms
    % Input:
    %   d - Dimension of the step size vector
    % Output:
    %   o - Levy flight step size vector (1*d)
    beta = 1.5; % Levy flight parameter
    sigma = (gamma(1+beta)*sin(pi*beta/2)/(gamma((1+beta)/2)*beta*2^((beta-1)/2)))^(1/beta);
    u = randn(1, d)*sigma;
    v = randn(1, d);
    step = u./abs(v).^(1/beta);
    o = step;
end