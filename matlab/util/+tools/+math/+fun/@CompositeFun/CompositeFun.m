classdef CompositeFun < handle
    % This class provides a unified interface for combining multiple functions 
    % (and, possibly, Tran2D object for position-dependent component and the sequence of optimization for transmission parameters)
    % with parameter mapping and optimization support. 
    %
    % Author : D. Kovaleva (Oct 2025 - Dec 2025)
    %
    % Example - Basic Setup:
    %   % Create composite function
    %{   
        Model = tools.math.fun.CompositeFun();
    
       % Adding functions
       % Method 1: Auto-extract ArgNames from function handle(recommended)
       Model.addFun('Ozone transmission', @astro.transmission.ozoneTransmission, [], 'Par', [30, 300], 'FitPar', [false, false]);
       Model.addFun('Aerosol transmission', @astro.transmission.aerosolTransmission, [], 'Par', [30, 0.05, 1.2], 'FitPar', [false, true, false]);
       
       % Method 2: Explicit extractArgFuns helper function
       OzoneArgNames = Model.extractArgFuns(@astro.transmission.ozoneTransmission);
       Model.addFun('Ozone transmission', @astro.transmission.ozoneTransmission, OzoneArgNames, ...
                    'Par', [45, 300], 'FitPar', [false, true]);
    
       % Method 3: Manual ArgNames construction
       AerosolArgNames = struct('Name', {1, 2, 3}, ...
                               'Description', {'ZenithAngle_deg', 'TauAod500', 'AngstromExponent'}, ...
                               'Min', {0, 0.01, 0.5}, 'Max', {90, 0.5, 2.0});
       Model.addFun('Aerosol transmission', @astro.transmission.aerosolTransmission, AerosolArgNames, ...
                    'Par', [30, 0.05, 1.2], 'FitPar', [false, true, false]);
    
       % Method 4: Direct function call for ArgNames
       OzoneArgNames = astro.transmission.ozoneTransmission('GetArgNames', true);
    
       % Adding simple mathematical functions
       % Sin function: y = A * sin(x + B)
       SinArgNames = struct('Name', {1, 2}, 'Description', {'SinAmplitude', 'Phase'}, 'Min', {0, -pi}, 'Max', {10, pi});
       Model.addFun('Sine function', @(x, par) par(1) * sin(x + par(2)), SinArgNames, 'Par', [1, 0], 'FitPar', [true, false]);
    
       % Cos function: y = C * cos(D * x)
       CosArgNames = struct('Name', {1, 2}, 'Description', {'CosAmplitude', 'Frequency'}, 'Min', {0, 0}, 'Max', {5, 10});
       Model.addFun('Cosine function', @(x, par) par(1) * cos(par(2) * x), CosArgNames, 'Par', [2, 1], 'FitPar', [false, true]);
    
       % After functions are added, can also get ArgNames from model
       ArgNames1 = Model.Funs(1).ArgNames;     % Same as OzoneArgNames
       ArgNames2 = Model.Funs(2).ArgNames;     % Same as AerosolArgNames
    
       % It is possible to add function(s) without setting parameter values (NaN by default),
       % but fixed parameters (FitPar=false) must be set before calculations:
       Model.addFun('Aerosol transmission', @astro.transmission.aerosolTransmission, [], 'Par', [], 'FitPar', [false, true, false]);
       AllFunPar = Model.getAllFunPar();  % Get parameter structure
       % AllFunPar.Name shows parameter names and their global indices
       AllFunPar.Val(1) = 30;   % Set ZenithAngle_deg (fixed parameter)
       AllFunPar.Val(3) = 1.2;  % Set AngstromExponent (fixed parameter)
       % Parameter 2 (TauAod500) will be fitted, so can remain NaN initially
       Model.setAllFunPar(AllFunPar);  % Apply the values 
    
    % Example - Information Getters:
       % Get function summary
       FunsNames = Model.namesFuns();
       fprintf('Added %d functions\n', size(FunsNames, 1));
    
       % Get parameter information
       fprintf('Total parameters: %d\n', Model.numAllFunPar());
       fprintf('Fitted parameters: %d\n', Model.numFittedPar());
    
       AllNames = Model.namesAllFunPar();
       AllValues = Model.valuesAllFunPar();
       FittedNames = Model.namesFittedPar();
       FittedInfo = Model.getFittedPar();
    
       % Get detailed function information
       AllFuns = Model.allFunsStruct();    % Complete structure with all fields
       FunsNames = Model.namesFuns();      % Cell array: {Name, Description}
    
     % Example - Dynamic Parameter Management:
       % Get current parameter structure
       AllFunPar = Model.getAllFunPar();
    
       % Modify parameters and fit flags for optimization
       AllFunPar.Val(2) = 350;      % Change ozone value
       AllFunPar.FitPar(1) = false;    % Fix zenith angle
       AllFunPar.FitPar(3) = true;     % Fit aerosol parameter
       Model.setAllFunPar(AllFunPar);  % Handle class - modifies in place
    
      % Example - Pre-calculation and Evaluation:
       % Define wavelength grid for evaluation
       Lambda = (3000:20:11000)';  % Transmission wavelength grid [Angstrom], 401 points

       % Pre-calculate functions with fixed parameters (after setting fit flags)
       Model.preCalc(Lambda);
    
       % Method 1: Evaluate with all parameter values (direct input)
       NewAllValues = [45, 280, 0.08, 0.6];  % All parameters
       Transmission = Model.evaluateAllFunParInput(Lambda, NewAllValues);
    
       % Method 2: Evaluate with only fitted parameters (fixed parameters pre-set)
       % First set all fixed parameters using setAllFunParStruct (if not
       % set already)
       AllFunPar = Model.getAllFunPar();
       AllFunPar(1).Value = 45;    % Set zenith angle (fixed)
       AllFunPar(1).FitPar = false;
       AllFunPar(2).Value = 280;   % Set ozone value (fixed)
       AllFunPar(2).FitPar = false;
       AllFunPar(3).FitPar = true; % Fit aerosol AOD
       AllFunPar(4).FitPar = true; % Fit Angstrom exponent
       Model.setAllFunPar(AllFunPar);
       % Now evaluate with only fitted parameters
       FittedValues = [0.08, 0.6];  % Only fitted parameters
       Transmission = Model.evaluate(Lambda, FittedValues);
    
    % Example - Position-Dependent Corrections with Tran2D:
       % Step 1: Build base wavelength transmission model
       Model = tools.math.fun.CompositeFun();
       Model.addFun('Ozone', @astro.transmission.ozoneTransmission, [], ...
                    'Par', [30, 300], 'FitPar', [false, true]);
       Model.addFun('Aerosol', @astro.transmission.aerosolTransmission, [], ...
                    'Par', [30, 0.05, 1.2], 'FitPar', [false, true, false]);
    
       % Step 2: Create Tran2D object for position-dependent correction
       % Position correction is additive in magnitude space
       T2D = Tran2D('cheby1_4_xt');  % LAST field correction (10 parameters)
       % Set normalization for Chebyshev polynomials: [0, 1726] → [-1, +1]
       T2D.ParNX = [863, 863];  % (x - 863) / 863 maps center to 0, edges to ±1 for LAST 1726*1726 pix subimage
       T2D.ParNY = [863, 863];  % (y - 863) / 863 maps center to 0, edges to ±1
       % Initialize polynomial coefficients (will be fitted later)
       T2D.ParX = zeros(1, 10);  % [kx0, kx, kx2, kx3, kx4, ky, ky2, ky3, ky4, kxy]
       T2D.ParY = zeros(1, 10);  % Not used for photometry, but required by Tran2D
    
       % Step 3: Add Tran2D class object to the model with reference position
       X_ref = 863;  % Field center in pixel coordinates
       Y_ref = 863;  % (maps to (0,0) in normalized Chebyshev coordinates)
       Model.addTran2D(T2D, 'X_ref', X_ref, 'Y_ref', Y_ref, 'Verbose', true);
    
       % Step 4: Evaluate transmission at specific positions and wavelengths
       Lambda = linspace(4000, 9000, 100)';  % Wavelength grid [Angstrom]
       X = [200; 863; 1500];               % Source X positions [pixels]
       Y = [200; 863; 1500];               % Source Y positions [pixels]
    
       % Get transmission matrix [N_sources x N_lambda]
       Trans = Model.evaluateWithPosition(Lambda, X, Y);
       % Trans(i,j) = transmission for source i at wavelength j
    
       % Step 5: Update position coefficients (e.g., after optimization)
       PosParams_new = [0.01, 0.0001, -0.0002, 0.00015,-0.001, 0.1,-0.01, 0.001,-0.002,0.01];  % Fitted values
       Model.setTran2DParams(PosParams_new);
    
       % Step 7: Get combined parameter structure (wavelength + position)
       AllFunParams = Model.getAllFunParWithTran2D();
       fprintf('Total parameters: %d\n', length(AllFunParams.Val));
       fprintf('  Wavelength transmission: %d\n', Model.numAllFunPar());
       fprintf('  Position polynomial: %d\n', length(Model.Tran2DObj.ParX));
    
    % Example - Model Building with CompositeFun.model function:
       % Define function specification list (e.g., from YAML or manual)
       FunList(1).name = 'Ozone';
       FunList(1).handle = '@astro.transmission.ozoneTransmission';
       FunList(1).handletype = 'named';
       FunList(1).params = [30, 300];
       FunList(1).paraminfo(1).name = 'ZenithAngle_deg';
       FunList(1).paraminfo(1).min = 0;
       FunList(1).paraminfo(1).max = 90;
       FunList(1).paraminfo(2).name = 'DobsonUnits';
       FunList(1).paraminfo(2).min = 200;
       FunList(1).paraminfo(2).max = 400;
    
       FunList(2).name = 'Aerosol';
       FunList(2).handle = '@astro.transmission.aerosolTransmission';
       FunList(2).handletype = 'named';
       FunList(2).params = [30, 0.05, 1.2];
       FunList(2).paraminfo(1).name = 'ZenithAngle_deg';
       FunList(2).paraminfo(1).min = 0;
       FunList(2).paraminfo(1).max = 90;
       FunList(2).paraminfo(2).name = 'TauAod500';
       FunList(2).paraminfo(2).min = 0.0;
       FunList(2).paraminfo(2).max = 0.5;
       FunList(2).paraminfo(3).name = 'Alpha';
       FunList(2).paraminfo(3).min = 0.5;
       FunList(2).paraminfo(3).max = 2.5;
    
       % Build transmission model with Tran2D position corrections and metadata injection
       Model = tools.math.fun.CompositeFun.model(FunList, ...
           'MetadataValues', {'ZenithAngle_deg', acosd(1.0/1.2), ...
                              'Pressure_mbar', 965, 'Temperature_C', 15}, ...
           'UseTran2D', true, 'Tran2DType', 'cheby1_4_xt', ...
           'XPixel', 1726, 'YPixel', 1726, 'Verbose', true);
       % Or build model without position corrections
       Model = tools.math.fun.CompositeFun.model(FunList, ...
           'MetadataValues', {'ZenithAngle_deg', acosd(1.0/1.2)}, ...
           'UseTran2D', false);
    
    % Example - Cost Function Evaluation with costFun:
       % Simple direct comparison (Ninput == NCalUsed)
       Lambda = linspace(4000, 9000, 100)';
       ObservedValues = randn(100, 1);  % Simulated observations
       [Residuals, Cost, Predicted] = Model.costFun(Lambda, ObservedValues);
    
       % With position corrections (requires X, Y coordinates)
       X = [200; 863; 1500];  % 3 sources
       Y = [200; 863; 1500];
       ObservedValues = randn(3, 1);
       [Residuals, Cost, Predicted] = Model.costFun(Lambda, ObservedValues, ...
           'X', X, 'Y', Y);
    
       % Transmission mode with spectra (for photometric calibration)
       Lambda = (3000:20:11000)';   % Transmission wavelength grid [Angstrom], 401 points
       SpecWvl = (3360:20:10200)';  % Calibrator spectra wavelength grid [Angstrom], 343 points (e.g., Gaia DR3 XP)
       Spec = randn(343, 3);  % Simulated calibrator spectra [N_CalibWvl x N_calib]
       ObsFlux = [1e5; 2e5; 1.5e5];  % Observed photon counts
       X = [500; 1000; 1500];  % Pixel coordinates
       Y = [500; 1000; 1500];
       [Residuals, Cost, PredFlux] = Model.costFun(Lambda, ObsFlux, ...
           'WeightMatrix', Spec, 'TransmissionMode', true, ...
           'CalibWavelength', SpecWvl, 'X', X, 'Y', Y, ...
           'ExpTime', 20);
       % Residuals are magnitude differences: 2.5*log10(Predicted/Observed)
    
    % Example - Parameter Fitting with fitPar:
       % Setup: Mark parameters for fitting
       AllFunPar = Model.getAllFunPar();
       AllFunPar.FitPar(1) = false;  % Fix ZenithAngle_deg
       AllFunPar.FitPar(2) = false;   % Fix DobsonUnits
       AllFunPar.FitPar(4) = true;   % Fit TauAod500
       Model.setAllFunPar(AllFunPar);
    
       % Fit wavelength parameters only (no position corrections)
       Lambda = linspace(4000, 9000, 100)';
       ObservedFlux = randn(20, 1);  % 20 observations
       X = 200 + 1300 * rand(20, 1);  % Random positions
       Y = 200 + 1300 * rand(20, 1);
       [Model, Result] = Model.fitPar(Lambda, ObservedFlux, ...
           'FitTransmission', true, 'FitPosition', false, 'Verbose', true);
       fprintf('Final RMS: %.4f\n', Result.RMS);

       % Fit both wavelength and position parameters with sigma clipping
       [Model, Result] = Model.fitPar(Lambda, ObservedFlux, ...
           'X', X, 'Y', Y, 'FitTransmission', true, 'FitPosition', true, ...
           'SigmaClip', true, 'SigmaThresh', 3.0, 'SigmaIter', 5, 'Verbose', true);
       fprintf('Final RMS: %.4f, Clipped: %d outliers\n', ...
               Result.RMS, Result.NumClipped);
    
     Example - Transmission Mode for Photometric Calibration:
       % Build transmission model with Tran2D
       Model = tools.math.fun.CompositeFun();
       Model.addFun('Ozone', @astro.transmission.ozoneTransmission, [], ...
           'Par', [30, 300], 'FitPar', [false, false]);
       Model.addFun('Aerosol', @astro.transmission.aerosolTransmission, [], ...
           'Par', [30, 0.05, 1.2], 'FitPar', [false, true, false]);
       % Add Tran2D for field-dependent corrections
       T2D = Tran2D('cheby1_4_xt');
       T2D.ParNX = [863, 863]; T2D.ParNY = [863, 863];
       T2D.ParX = zeros(1, 10); T2D.ParY = zeros(1, 10);
       Model.addTran2D(T2D, 'X_ref', 863, 'Y_ref', 863);
    
       % Prepare calibration data
       Lambda = (3000:20:11000)';   % Transmission wavelength grid [Angstrom], 401 points
       SpecWvl = (3360:20:10200)';  % Calibrator spectra wavelength grid [Angstrom], 343 points (e.g., Gaia DR3 XP)
       N_calib = 20;
       % Generate synthetic spectra with varying spectral indices
        Spec = zeros(343, N_calib);
        for i = 1:N_calib
            alpha = -2 + 3.5 * (i-1)/(N_calib-1);  % -2 (blue) to +1.5 (red)
            Spec(:, i) = (3e-17) ./ (SpecWvl / 500).^alpha;
        end
       ObsFlux = 8e4 + 4e4 * rand(N_calib, 1);  % Observed photons [80k-120k]
       X = rand(N_calib, 1) * 1726;  % Source X positions [pixels]
       Y = rand(N_calib, 1) * 1726;  % Source Y positions [pixels]
    
       % Setup CostArgs for TransmissionMode
       % WeightMatrix = calibrator spectra (default: Gaia DR3 XP, or synthetic/model spectra)
       CostArgs = {'WeightMatrix', Spec, 'TransmissionMode', true, ...
           'CalibWavelength', SpecWvl, 'ExpTime', 20};
    
       % Fit transmission + position with sigma clipping
       % NOTE: FitPosition requires TransmissionMode (magnitude residuals)
       [Model, Result] = Model.fitPar(Lambda, ObsFlux, ...
           'CostArgs', CostArgs, 'X', X, 'Y', Y, ...
           'FitTransmission', true, 'FitPosition', true, ...
           'SigmaClip', true, 'SigmaThresh', 3.0, 'Verbose', true);
       fprintf('Final RMS: %.4f mag, Calibrators: %d/%d\n', ...
               Result.RMS, Result.NCalUsed, length(ObsFlux));
    
    % Example - Multi-Stage Optimization with OptimizationSequence:
       % Build transmission model with Tran2D (as above)
       Model = tools.math.fun.CompositeFun.model(FunList, ...
           'UseTran2D', true, 'Tran2DType', 'cheby1_4_xt', ...
           'XPixel', 1726, 'YPixel', 1726);
    
       % Define 2-stage optimization sequence
       % Stage 1: Fit aerosol optical depth with aggressive sigma clipping
       OptSeq(1).StageName = 'AerosolOpt';
       OptSeq(1).FreeParams(1).Function = 'Aerosol';
       OptSeq(1).FreeParams(1).Parameter = 'TauAod500';
       OptSeq(1).SigmaClip = true;
       OptSeq(1).SigmaThresh = 3.0;
       OptSeq(1).SigmaIter = 3;
       OptSeq(1).Description = 'Optimize aerosol optical depth';

       % Stage 2: Fit position-dependent field correction (linear fit)
       OptSeq(2).StageName = 'FieldCorr';
       OptSeq(2).FreeParams = [];  % Empty for field correction stage
       OptSeq(2).SigmaClip = true;
       OptSeq(2).SigmaThresh = 2.0;
       OptSeq(2).SigmaIter = 2;
       OptSeq(2).Description = 'Position-dependent field correction';
    
       % Prepare calibration data (same as above)
       Lambda = (300:2:1100)';   % Transmission wavelength grid [nm], 401 points
       SpecWvl = (336:2:1020)';  % Calibrator spectra wavelength grid [nm], 343 points (e.g., Gaia DR3 XP)
       N_calib = 20;
       Spec = zeros(343, N_calib);
       for i = 1:N_calib
           alpha = -2 + 3.5 * (i-1)/(N_calib-1);
           Spec(:, i) = (3e-17) ./ (SpecWvl / 500).^alpha;
       end
       ObsFlux = 8e4 + 4e4 * rand(N_calib, 1);
       X = rand(N_calib, 1) * 1726;
       Y = rand(N_calib, 1) * 1726;
    
       % Setup CostArgs for TransmissionMode
       CostArgs = {'WeightMatrix', Spec, 'TransmissionMode', true, ...
           'CalibWavelength', SpecWvl, 'ExpTime', 20};
    
       % Run multi-stage optimization
       [Model, FitResult] = Model.fitPar(Lambda, ObsFlux, ...
           'CostArgs', CostArgs, 'X', X, 'Y', Y, ...
           'OptimizationSequence', OptSeq, 'Verbose', true);
    
       % Access per-stage results
       fprintf('Stage 1 (Aerosol):     RMS=%.4f mag, NCalUsed=%d\n', ...
               FitResult(1).RMS, FitResult(1).NCalUsed);
       fprintf('Stage 2 (Field Corr):  RMS=%.4f mag, NCalUsed=%d\n', ...
               FitResult(2).RMS, FitResult(2).NCalUsed);
    
       % Get fitted position correction parameters
       PosParams = Model.Tran2DObj.ParX;  % [kx0, kx, kx2, ..., kxy]
       fprintf('Field correction parameters: [%.6f, %.6f, ...]\n', ...
               PosParams(1), PosParams(2));
    
       % Evaluate transmission at new positions
       X_test = [863; 500; 1400];
       Y_test = [863; 500; 1400];
       Trans = Model.evaluateWithPosition(Lambda, X_test, Y_test);
    %}
    
    % Methods:
    %   Constructor: CompositeFun() - Create composite function object
    %   addFun() - Add transmission function with parameters
    %   preCalc() - Pre-calculate functions with fixed parameters
    %   evaluate() - Evaluate composite function
    %   evaluateAllFunParInput() - Evaluate composite function with all-
    %                             parameters input
    %   checkOverlappingParamConsistency() - Validate parameter consistency across functions
    %
    % High-Level Methods (Model Building and Optimization):
    %   model() - Static method to build CompositeFun from specification list
    %   costFun() - General cost function for optimization (residuals, cost, predictions)
    %   fitPar() - Fit parameters with sigma clipping and optional multi-stage optimization
    %                          Supports single-stage (default) or multi-stage via OptimizationSequence
    %   fitMultiStage() - Execute multi-stage optimization sequence
    %   fitMCMC() - MCMC sampling for parameter uncertainty estimation (uses mcmcstat)
    %
    % MCMC Support Methods:
    %   getFreeParamVector() - Extract free parameters as vector for MCMC
    %   setFreeParamVector() - Set free parameters from vector
    %   buildMCMCParams() - Build mcmcstat-compatible parameter cell array
    %   buildMCMCModel() - Build mcmcstat model structure with ssfun
    %
    % Methods using Tran2D class object (Position-Dependent Corrections):
    %   addTran2D() - Add Tran2D object for spatial corrections
    %   resetTran2DParams() - Reset Tran2D parameters to zeros
    %   evaluateWithPosition() - Evaluate transmission with position corrections
    %   fitPositionPolynomial() - Fit position polynomial using Tran2D (wraps fitDesignMatrix)
    %   normalizePositionPolynomial() - Normalize position polynomial at reference
    %
    % Setters:
    %   setAllFunPar() - Update Par (Model.Funs.Par, Model.Funs.FitPar)
    %   setTran2DParams() - Update Tran2D parameters from vector
    %
    % Getters:
    %   numAllFunPar() - Count of all parameters (fitted + fixed)
    %   namesAllFunPar() - Names of all parameters, cell array
    %   valuesAllFunPar() - Values of all parameters, vector
    %   numFittedPar() - Count of fitted parameters only
    %   namesFittedPar() - Names of fitted parameters only, cell array
    %   namesFuns() - Names and descriptions of added functions as cell array
    %   allFunsStruct() - Complete Funs structure array
    %   getFittedPar() - Comprehensive fitted parameter details,
    %                            structure array
    %   getAllFunPar() - Get Par structure array
    %   getTran2DPar() - Get Tran2D parameters in standard format
    %   getAllFunParWithTran2D() - Get combined Funs + Tran2D parameters
    %
    % Status Logging Utilities:
    %   addStatus() - Add a status entry (error/warning/info) to StatusLog
    %   getStatus() - Get status log entries, optionally filtered by level
    %   clearStatus() - Clear all status log entries
    %   hasErrors() - Check if any error-level status entries exist
    %   hasWarnings() - Check if any warning-level status entries exist
    %
    % Internal methods:
    %   extractArgFuns() - Extract argument information from function handles
    %   argMapping() - Map global parameters for newly added functions (builds from Funs structure)
    %   calculateChi2DOF() - Calculate chi-squared and degrees of freedom from residuals
    %


    properties
        Funs        = struct('Name',[], 'Desc','', 'Handle',[], 'Par',[], 'FitPar',[], 'OptionalArgs',{}, ...
                              'ArgNames',[], 'ArgMapping',[], 'PreCalc',[]);
                            % Name - Function name
                            % Desc - Function description
                            % Handle - Function handle to function of the
                            %       form: Y=F(X, Par, OptionaArgs{:})
                            %       X and Y can be arrays of any dim.
                            %       Par is a vector of parameters of the
                            %       function.
                            %       OptionalArgs is a cell array of
                            %       arbitrary number of additional
                            %       arguments.
                            % Par - A vector of parameters.
                            % FitPar - a vector of logical (size is like Par)
                            %       that contains true for a parameter to
                            %       fit and false to parameter to hold
                            %       constant.
                            % OptionalArgs - A cell array of
                            %       arbitrary number of additional
                            %       arguments.
                            % ArgsNames - Structure array of Par information returned by ArgsNames=Fun()
                            %       Contains .Name = number of the parameter in the calling for a given function
                            %                .Description = name of the parameter
                            %                .Min
                            %                .Max
                            % ArgMapping - A vector with size equal to
                            %       size(Par) containing in each entry the
                            %       index of this parameter in the global
                            %       evaluation parameters order.
                            % PreCalc - Pre calculated Y - relevant when
                            %       all(FitPar==false).

        FunOperator = '*'

        OptSeq = []             % Optimization sequence (struct array defining multi-stage fitting strategy)
                                % Each stage is a struct with fields:
                                %   .StageName - Name of the optimization stage
                                %   .FreeParams - Struct array with .Function and .Parameter fields (empty for field correction)
                                %   .SigmaClip - Enable sigma clipping (true/false)
                                %   .SigmaThresh - Sigma threshold for outlier rejection
                                %   .SigmaIter - Number of sigma clipping iterations
                                %   .Description - Description of the stage
                                % Can be set directly or passed to fitPar via 'OptimizationSequence' argument

        % Position-dependent correction (Tran2D integration)
        Tran2DObj = []           % Tran2D object for spatial corrections
        UseTran2D logical = false  % Flag to enable Tran2D evaluation
        NameTran2D = ''          % Name/type of Tran2D transformation (e.g., 'cheby1_3', 'poly_2')

        % Fit quality metrics (set by fitPar)
        RMS = NaN                % RMS of residuals from last fit
        Chi2 = NaN               % Chi-squared value from last fit
        DOF = NaN                % Degrees of freedom from last fit

        % Status log for error/warning tracking (accumulated across method calls)
        StatusLog = struct('Function', {}, 'Level', {}, 'Message', {}, 'Identifier', {}, 'Timestamp', {})
                                 % Struct array with fields:
                                 %   .Function   - Method name that generated the status
                                 %   .Level      - 'error', 'warning', or 'info'
                                 %   .Message    - Status message text
                                 %   .Identifier - Error identifier (from ME.identifier)
                                 %   .Timestamp  - Time of occurrence (datestr)
    end

    methods % Constructor
        function Obj = CompositeFun()
            % Constructor for CompositeFun
            % Input  : None
            % Output : - CompositeFun object.
            % Author : D. Kovaleva (Oct 2025)
            % Example: Model = tools.math.fun.CompositeFun();

            % Initialize properties
            Obj.FunOperator = '*';
            Obj.Funs = [];
        end
    end

    methods % Status logging utilities
        function Obj = addStatus(Obj, FunctionName, Level, Message, Identifier)
            % Add a status entry to the log
            % Input  : - Obj - CompositeFun object
            %          - FunctionName - Name of the method generating the status
            %          - Level - 'error', 'warning', or 'info'
            %          - Message - Status message text
            %          - Identifier - (optional) Error identifier. Default is ''.
            % Output : - Obj - Updated object (for chaining)
            % Author : D. Kovaleva (Jan 2026)
            % Example: Model = Model.addStatus('fitPar', 'warning', 'Convergence issue', '');

            arguments
                Obj
                FunctionName char
                Level char
                Message char
                Identifier char = ''
            end

            NewEntry.Function = FunctionName;
            NewEntry.Level = Level;
            NewEntry.Message = Message;
            NewEntry.Identifier = Identifier;
            NewEntry.Timestamp = datestr(now, 'yyyy-mm-dd HH:MM:SS');

            if isempty(Obj.StatusLog) || isempty(fieldnames(Obj.StatusLog))
                Obj.StatusLog = NewEntry;
            else
                Obj.StatusLog(end+1) = NewEntry;
            end
        end

        function Log = getStatus(Obj, Level)
            % Get status log entries, optionally filtered by level
            % Input  : - Obj - CompositeFun object
            %          - Level - (optional) Filter: 'error', 'warning', 'info', or 'all'
            %                    Default is 'all'.
            % Output : - Log - Struct array of status entries
            % Author : D. Kovaleva (Jan 2026)
            % Example: Errors = Model.getStatus('error');

            arguments
                Obj
                Level char = 'all'
            end

            if isempty(Obj.StatusLog) || isempty(fieldnames(Obj.StatusLog))
                Log = struct('Function', {}, 'Level', {}, 'Message', {}, 'Identifier', {}, 'Timestamp', {});
                return;
            end

            if strcmp(Level, 'all')
                Log = Obj.StatusLog;
            else
                Mask = strcmp({Obj.StatusLog.Level}, Level);
                Log = Obj.StatusLog(Mask);
            end
        end

        function Obj = clearStatus(Obj)
            % Clear all status log entries
            % Input  : - Obj - CompositeFun object
            % Output : - Obj - Updated object (for chaining)
            % Author : D. Kovaleva (Jan 2026)
            % Example: Model = Model.clearStatus();

            Obj.StatusLog = struct('Function', {}, 'Level', {}, 'Message', {}, 'Identifier', {}, 'Timestamp', {});
        end

        function Result = hasErrors(Obj)
            % Check if any error-level status entries exist
            % Input  : - Obj - CompositeFun object
            % Output : - Result - Logical, true if errors present
            % Author : D. Kovaleva (Jan 2026)
            % Example: if Model.hasErrors(), disp('Errors occurred'); end

            if isempty(Obj.StatusLog) || isempty(fieldnames(Obj.StatusLog))
                Result = false;
            else
                Result = any(strcmp({Obj.StatusLog.Level}, 'error'));
            end
        end

        function Result = hasWarnings(Obj)
            % Check if any warning-level status entries exist
            % Input  : - Obj - CompositeFun object
            % Output : - Result - Logical, true if warnings present
            % Author : D. Kovaleva (Jan 2026)
            % Example: if Model.hasWarnings(), disp('Warnings occurred'); end

            if isempty(Obj.StatusLog) || isempty(fieldnames(Obj.StatusLog))
                Result = false;
            else
                Result = any(strcmp({Obj.StatusLog.Level}, 'warning'));
            end
        end
    end

    methods (Static) % Factory methods
        function Obj = model(FunList, Args)
            % Build CompositeFun model from function specification list
            % Input  : - FunList - Struct array of function specifications
            %                   Each element is a struct with fields:
            %                   .name - Function name (string)
            %                   .handle - Function handle string (e.g., '@func.name')
            %                   .handletype - 'named' or 'anonymous'
            %                   .params - Parameter values (numeric array)
            %                   .paraminfo - Struct array with fields: .name, .min, .max
            %                   .OptionalArgs - OPTIONAL cell array of
            %                        name-value pairs passed to the function
            %                        handle on every call (not fitted, not in
            %                        .paraminfo). Omit it for ordinary
            %                        functions.
            %          * ...,key,val,...
            %            'MetadataValues' - Cell array with metadata name-value pairs to inject
            %                   Format: {'Name1', Value1, 'Name2', Value2, ...}
            %                   Default is {}.
            %            'OptimizationSequence' - Optimization sequence struct array defining multi-stage fitting.
            %                   Default is [] (no optimization sequence set).
            %            'UseTran2D' - Enable position-dependent corrections using Tran2D
            %                   Default is false.
            %            'Tran2DType' - Tran2D transformation type (e.g., 'cheby1_4_xt')
            %            'XPixel' - Detector X dimension [pixels]. Default is 1726.
            %            'YPixel' - Detector Y dimension [pixels]. Default is 1726.
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : - Obj - CompositeFun object with all functions added
            % Author : D. Kovaleva (Dec 2025)
            % Example: FunList(1).Name = 'Func1';
            %          FunList(1).Handle = '@mypackage.myfunction';
            %          FunList(1).HandleType = 'named';
            %          FunList(1).Params = [1.0, 2.0];
            %          FunList(1).FitPar = [true, false];
            %          FunList(1).ParamInfo(1).Name = 'param1';
            %          FunList(1).ParamInfo(1).Min = 0;
            %          FunList(1).ParamInfo(1).Max = 10;
            %          FunList(1).ParamInfo(2).Name = 'param2';
            %          FunList(1).ParamInfo(2).Min = 0;
            %          FunList(1).ParamInfo(2).Max = 5;
            %          Metadata = {'param1', 1.5};
            %          Model = tools.math.fun.CompositeFun.model(FunList, ...
            %              'MetadataValues', Metadata, 'UseTran2D', true);

            arguments
                FunList struct
                Args.MetadataValues cell = {}
                Args.OptimizationSequence = []
                Args.UseTran2D logical = true
                Args.Tran2DType = 'cheby1_4_xt'
                Args.XPixel = 1716
                Args.YPixel = 1716
                Args.Verbose logical = false
            end

            % Create CompositeFun object
            Obj = tools.math.fun.CompositeFun();

            NumFunctions = length(FunList);

            if Args.Verbose
                fprintf('=== BUILDING COMPOSITEFUN MODEL ===\n');
                fprintf('Number of functions: %d\n', NumFunctions);
            end

            % Add all functions
            for I = 1:NumFunctions
                FunDef = FunList(I);

                % Extract function definition
                FunName = FunDef.Name;
                HandleStr = FunDef.Handle;
                HandleType = FunDef.HandleType;
                Params = FunDef.Params;
                ParamInfo = FunDef.ParamInfo;

                % Convert params from cell array to numeric array if needed (from YAML)
                if iscell(Params)
                    Params = cell2mat(Params);
                end

                % Convert paraminfo from cell array to struct array if needed (from YAML)
                if iscell(ParamInfo)
                    ParamInfo = [ParamInfo{:}];
                end

                % Convert to row vector
                if iscolumn(Params)
                    Params = Params';
                end

                % Extract FitPar array (or default to all false)
                NumParams = length(Params);
                if isfield(FunDef, 'FitPar')
                    FitPar = FunDef.FitPar;
                    % Ensure row vector
                    if iscolumn(FitPar)
                        FitPar = FitPar';
                    end
                else
                    FitPar = false(1, NumParams);
                end

                % Build ArgNames structure
                if NumParams == 0
                    % No parameters - create empty struct array with proper fields
                    ArgNames = struct('Name', {}, 'Description', {}, 'Min', {}, 'Max', {});
                else
                    ArgNames = struct([]);
                    for J = 1:NumParams
                        PInfo = ParamInfo(J);
                        ArgNames(J).Name = PInfo.Name;
                        ArgNames(J).Description = PInfo.Name;
                        ArgNames(J).Min = PInfo.Min;
                        ArgNames(J).Max = PInfo.Max;
                    end
                end

                % Convert string handle to function handle
                if strcmp(HandleType, 'anonymous')
                    FunHandle = str2func(HandleStr);
                elseif strcmp(HandleType, 'named')
                    if startsWith(HandleStr, '@')
                        HandleStr = HandleStr(2:end);
                    end
                    FunHandle = str2func(HandleStr);
                else
                    error('Unknown handletype: %s', HandleType);
                end

                % Optional non-parameter arguments forwarded to the
                % function handle on every call, e.g. the filter family and
                % band of astro.transmission.filterTransmission. They are
                % NOT fitted and carry no entry in ParamInfo. Legacy
                % FunLists have no such field, so this is a no-op for them.
                if isfield(FunDef, 'OptionalArgs') && ~isempty(FunDef.OptionalArgs)
                    OptArgsNV = {'OptionalArgs', FunDef.OptionalArgs};
                else
                    OptArgsNV = {};
                end

                % Add function to CompositeFun
                Obj.addFun(FunName, FunHandle, ArgNames, 'Par', Params, 'FitPar', FitPar, OptArgsNV{:});

                if Args.Verbose
                    fprintf('  [%d/%d] Added: %s (%d params)\n', I, NumFunctions, FunName, NumParams);
                end
            end

            % Inject metadata values if provided
            % MetadataValues is a cell array: {'Name1', Value1, 'Name2', Value2, ...}
            if ~isempty(Args.MetadataValues)
                if Args.Verbose
                    fprintf('\nInjecting metadata values:\n');
                end

                % Get all parameters structure from CompositeFun
                AllFunPar = Obj.getAllFunPar();

                % Iterate through name-value pairs
                for I = 1:2:length(Args.MetadataValues)
                    MetaName = Args.MetadataValues{I};
                    MetaValue = Args.MetadataValues{I+1};

                    % Find parameter with matching name
                    Idx = find(strcmp(AllFunPar.Name, MetaName), 1);
                    if ~isempty(Idx)
                        AllFunPar.Val(Idx) = MetaValue;
                        if Args.Verbose
                            fprintf('  Injected %s = %.3f\n', MetaName, MetaValue);
                        end
                    elseif Args.Verbose
                        fprintf('  Warning: Metadata "%s" not found in model parameters\n', MetaName);
                    end
                end

                % Apply updated parameters back to CompositeFun
                Obj.setAllFunPar(AllFunPar);
            end

            % Add Tran2D position-dependent corrections if requested
            if Args.UseTran2D
                if Args.Verbose
                    fprintf('\n=== ADDING TRAN2D POSITION CORRECTIONS ===\n');
                end

                % Calculate field center coordinates
                X_center = Args.XPixel / 2;
                Y_center = Args.YPixel / 2;

                % Create Tran2D object with specified transformation
                T2D = Tran2D(Args.Tran2DType);

                % Set normalization for coordinate transformation
                T2D.ParNX = [X_center, X_center];
                T2D.ParNY = [Y_center, Y_center];

                % Initialize polynomial coefficients to zero
                Nparams = length(T2D.FunX);
                T2D.ParX = zeros(1, Nparams);
                T2D.ParY = zeros(1, Nparams);

                % Add Tran2D to CompositeFun model without normalization
                % (normalization not needed for iterative optimization)
                Obj.addTran2D(T2D, 'Verbose', Args.Verbose);

                % Store Tran2D transformation name
                Obj.NameTran2D = Args.Tran2DType;

                if Args.Verbose
                    fprintf('Tran2D added: %s (%d parameters)\n', Args.Tran2DType, Nparams);
                    fprintf('Field center: (%.1f, %.1f)\n', X_center, Y_center);
                end
            end

            % Set optimization sequence if provided
            if ~isempty(Args.OptimizationSequence)
                Obj.OptSeq = Args.OptimizationSequence;
                if Args.Verbose
                    fprintf('Optimization sequence set: %d stages\n', length(Args.OptimizationSequence));
                end
            end

            if Args.Verbose
                fprintf('\n=== COMPOSITEFUN MODEL COMPLETE ===\n');
                fprintf('Total functions: %d, Total parameters: %d\n', ...
                        NumFunctions, Obj.numAllFunPar());
                if Args.UseTran2D
                    fprintf('Tran2D: %s, %d parameters\n', Args.Tran2DType, length(Obj.Tran2DObj.ParX));
                end
            end
        end
    end

    methods % setter/getters

        % All parameters (fitted + fixed)
        function NumParams = numAllFunPar(Obj)
            % Get total number of all global parameters (fitted + fixed)
            % Input  : - Obj - CompositeFun object.
            % Output : - NumParams - Number of all global parameters.
            % Author : D. Kovaleva (Nov 2025)

            if isempty(Obj.Funs)
                NumParams = 0;
            else
                NumParams = max([Obj.Funs.ArgMapping]);
            end
        end

        function ParamNames = namesAllFunPar(Obj)
            % Get list of all global parameter names (fitted + fixed)
            % Input  : - Obj - CompositeFun object.
            % Output : - ParamNames - Cell array of all parameter names.
            % Author : D. Kovaleva (Nov 2025)

            NumParams = Obj.numAllFunPar();
            ParamNames = cell(NumParams, 1);

            % Build names from Funs.ArgNames
            for Ifun = 1:numel(Obj.Funs)
                for Ipar = 1:length(Obj.Funs(Ifun).Par)
                    GlobalIndex = Obj.Funs(Ifun).ArgMapping(Ipar);
                    if ~isempty(Obj.Funs(Ifun).ArgNames) && length(Obj.Funs(Ifun).ArgNames) >= Ipar
                        ParamNames{GlobalIndex} = Obj.Funs(Ifun).ArgNames(Ipar).Description;
                    else
                        ParamNames{GlobalIndex} = sprintf('Param_%d', GlobalIndex);
                    end
                end
            end
        end

        function ParamValues = valuesAllFunPar(Obj)
            % Get current parameter values for all parameters (fitted + fixed)
            % Input  : - Obj - CompositeFun object.
            % Output : - ParamValues - Column vector of all parameter values.
            % Author : D. Kovaleva (Nov 2025)

            AllFunPar = getAllFunPar(Obj);
            ParamValues = AllFunPar.Val;
        end

        % Fitted parameters only
        function NumFittedPars = numFittedPar(Obj)
            % Get total number of fitted parameters only
            % Input  : - Obj - CompositeFun object.
            % Output : - NumFittedPars - Number of parameters marked for fitting.
            % Author : D. Kovaleva (Nov 2025)

            if isempty(Obj.Funs)
                NumFittedPars = 0;
                return;
            end

            % Vectorized 
            NumFittedPars = sum(arrayfun(@(f) sum(f.FitPar), Obj.Funs));
        end

        function FittedNames = namesFittedPar(Obj)
            % Get list of fitted parameter names only
            % Input  : - Obj - CompositeFun object.
            % Output : - FittedNames - Cell array of fitted parameter names.
            % Author : D. Kovaleva (Nov 2025)

            NumAllFunPar = Obj.numAllFunPar();
            if NumAllFunPar == 0
                FittedNames = {};
                return;
            end

            % Get all parameter names
            AllNames = Obj.namesAllFunPar();

            % Create a logical mask for fitted parameters across all global parameters
            IsFitted = false(NumAllFunPar, 1);

            % Single loop through all functions to mark fitted parameters
            for Ifun = 1:numel(Obj.Funs)
                for Ipar = 1:length(Obj.Funs(Ifun).Par)
                    if Obj.Funs(Ifun).FitPar(Ipar)
                        AllIndex = Obj.Funs(Ifun).ArgMapping(Ipar);
                        if AllIndex > 0 && AllIndex <= NumAllFunPar
                            IsFitted(AllIndex) = true;
                        end
                    end
                end
            end

            % Extract fitted parameter names 
            FittedNames = AllNames(IsFitted);
        end

        % Function information
        function FunsNames = namesFuns(Obj)
            % Get names and descriptions of added functions as cell array
            % Input  : - Obj - CompositeFun object.
            % Output : - FunsNames - Cell array with columns: {Name, Description}.
            % Author : D. Kovaleva (Nov 2025)

            if isempty(Obj.Funs)
                FunsNames = {};
                return;
            end

            FunsNames = cell(numel(Obj.Funs), 2);
            for Ifun = 1:numel(Obj.Funs)
                FunsNames{Ifun, 1} = Obj.Funs(Ifun).Name;
                FunsNames{Ifun, 2} = Obj.Funs(Ifun).Desc;
            end
        end

        function FunsStruct = allFunsStruct(Obj)
            % Get complete Funs structure: Name, Desc, Handle, Par, FitPar,
            %                              OptionalArgs, ArgNames, ArgMapping, Precalc
            % Input  : - Obj - CompositeFun object.
            % Output : - FunsStruct - Complete Funs structure array.
            % Author : D. Kovaleva (Nov 2025)

            FunsStruct = Obj.Funs;
        end

        function FittedInfo = getFittedPar(Obj)
            % Get comprehensive information about fitted parameters
            % Input  : - Obj - CompositeFun object.
            % Output : - FittedInfo - Structure with TotalFitted, FittedNames, FunctionMapping.
            % Author : D. Kovaleva (Nov 2025)

            FittedInfo.TotalFitted = numFittedPar(Obj);
            FittedInfo.FittedNames = namesFittedPar(Obj);

            % Map which global parameter indices each function uses for fitted params
            FittedInfo.FunctionMapping = {};
            for Ifun = 1:numel(Obj.Funs)
                FittedIndices = Obj.Funs(Ifun).ArgMapping(Obj.Funs(Ifun).FitPar);
                FittedInfo.FunctionMapping{Ifun} = FittedIndices(:)';  % Row vector
            end
        end

        function AllFunPar = getAllFunPar(Obj)
            % Get complete parameter structure for optimization
            % Input  : - Obj - CompositeFun object.
            % Output : - AllFunPar - Structure with Name, Val, FitPar, Min, Max.
            % Author : D. Kovaleva (Nov 2025)
            % Example: AllFunPar = Model.getAllFunPar();
            %   % Modify parameter values and fit flags as needed
            %   AllFunPar.Val(2) = 350;  % Change parameter value
            %   AllFunPar.FitPar(3) = true; % Mark parameter for fitting
            %   % Update the model
            %   Model.setAllFunPar(AllFunPar);

            AllFunPar = struct();

            % Initialize arrays
            NumAllFunPar = Obj.numAllFunPar();
            AllFunPar.Name = Obj.namesAllFunPar();
            AllFunPar.Val = zeros(NumAllFunPar, 1);
            AllFunPar.FitPar = false(NumAllFunPar, 1);
            AllFunPar.Min = -inf(NumAllFunPar, 1);  % Default: no lower bound
            AllFunPar.Max = inf(NumAllFunPar, 1);   % Default: no upper bound

            % Fill values, FitPar flags, and bounds by looking at all functions
            for Ifun = 1:numel(Obj.Funs)
                % Vectorized assignment for values and FitPar
                AllIndices = Obj.Funs(Ifun).ArgMapping;
                AllFunPar.Val(AllIndices) = Obj.Funs(Ifun).Par;
                AllFunPar.FitPar(AllIndices) = Obj.Funs(Ifun).FitPar;

                % Extract bounds from ArgNames
                if ~isempty(Obj.Funs(Ifun).ArgNames)
                    for Ipar = 1:min(length(Obj.Funs(Ifun).Par), length(Obj.Funs(Ifun).ArgNames))
                        ArgInfo = Obj.Funs(Ifun).ArgNames(Ipar);
                        AllIndex = AllIndices(Ipar);
                        if isfield(ArgInfo, 'Min') && ~isempty(ArgInfo.Min)
                            AllFunPar.Min(AllIndex) = ArgInfo.Min;
                        end
                        if isfield(ArgInfo, 'Max') && ~isempty(ArgInfo.Max)
                            AllFunPar.Max(AllIndex) = ArgInfo.Max;
                        end
                    end
                end
            end

            % Add metadata
            AllFunPar.TotalParams = NumAllFunPar;
            AllFunPar.NumFitted = sum(AllFunPar.FitPar);
            AllFunPar.NumFixed = sum(~AllFunPar.FitPar);
        end

        function setAllFunPar(Obj, AllFunPar)
            % Update all parameter values, FitPar flags, and bounds if provided
            % Input  : - Obj - CompositeFun object.
            %          - AllFunPar - Structure with Val and FitPar fields.
            %                            Val: vector of parameter values
            %                            FitPar: logical vector of fit flags
            %                            Min: (optional) vector of lower bounds
            %                            Max: (optional) vector of upper bounds
            % Output : - None (modifies object in-place - handle class).
            % Author : D. Kovaleva (Nov 2025)
            % Example:
            %   AllFunPar = Model.getAllFunPar();
            %   AllFunPar.Val(2) = 350;  % Change parameter value
            %   AllFunPar.FitPar(3) = true; % Mark parameter for fitting
            %   AllFunPar.Min(2) = 200;     % Set lower bound
            %   AllFunPar.Max(2) = 500;     % Set upper bound
            %   Model.setAllFunPar(AllFunPar);

            NumAllFunPar = Obj.numAllFunPar();

            % Check if bounds should be updated
            UpdateBounds = isfield(AllFunPar, 'Min') && isfield(AllFunPar, 'Max');

            % Update all functions with new values, FitPar flags, and bounds
            for Ifun = 1:numel(Obj.Funs)
                % Vectorized assignment for values and FitPar
                AllIndices = Obj.Funs(Ifun).ArgMapping;
                Obj.Funs(Ifun).Par = AllFunPar.Val(AllIndices);
                Obj.Funs(Ifun).FitPar = AllFunPar.FitPar(AllIndices);

                % Update bounds in ArgNames if provided (still need loop for structure access)
                if UpdateBounds && ~isempty(Obj.Funs(Ifun).ArgNames)
                    for Ipar = 1:min(length(Obj.Funs(Ifun).Par), length(Obj.Funs(Ifun).ArgNames))
                        AllIndex = AllIndices(Ipar);
                        Obj.Funs(Ifun).ArgNames(Ipar).Min = AllFunPar.Min(AllIndex);
                        Obj.Funs(Ifun).ArgNames(Ipar).Max = AllFunPar.Max(AllIndex);
                    end
                end
            end

            % Clear any pre-calculated values since parameters may have changed
            if ~isempty(Obj.Funs)
                [Obj.Funs.PreCalc] = deal([]);  % Vectorized assignment
            end
        end

        % ================================================================
        % MCMC SUPPORT METHODS
        % ================================================================

        function [ParamVec, ParamInfo] = getFreeParamVector(Obj, Args)
            % Get free parameter values as a vector for MCMC sampling
            % Description: Extracts all parameters marked with FitPar=true
            %              into a single vector, optionally including Tran2D
            %              position parameters.
            % Input  : - Obj - CompositeFun object.
            %          * ...,key,val,...
            %            'IncludeTran2D' - Include Tran2D position parameters.
            %                   Default is false (transmission params only).
            % Output : - ParamVec - Vector of free parameter values [N_free x 1].
            %          - ParamInfo - Structure with fields:
            %                   .Names - Cell array of parameter names
            %                   .Indices - Global indices of free parameters
            %                   .Min - Lower bounds
            %                   .Max - Upper bounds
            %                   .NumTrans - Number of transmission parameters
            %                   .NumPos - Number of position parameters (0 if not included)
            % Author : D. Kovaleva (Jan 2026)
            % Example: [ParVec, Info] = Model.getFreeParamVector();
            %          [ParVec, Info] = Model.getFreeParamVector('IncludeTran2D', true);

            arguments
                Obj
                Args.IncludeTran2D logical = false
            end

            % Get transmission parameters
            AllFunPar = Obj.getAllFunPar();
            FreeIndicesTrans = find(AllFunPar.FitPar);
            ParamVecTrans = AllFunPar.Val(FreeIndicesTrans);
            NamesTrans = AllFunPar.Name(FreeIndicesTrans);
            MinTrans = AllFunPar.Min(FreeIndicesTrans);
            MaxTrans = AllFunPar.Max(FreeIndicesTrans);

            % Initialize output
            ParamVec = ParamVecTrans(:);
            ParamInfo.Names = NamesTrans;
            ParamInfo.Indices = FreeIndicesTrans(:);
            ParamInfo.Min = MinTrans(:);
            ParamInfo.Max = MaxTrans(:);
            ParamInfo.NumTrans = length(ParamVecTrans);
            ParamInfo.NumPos = 0;

            % Add Tran2D parameters if requested
            if Args.IncludeTran2D && Obj.UseTran2D && ~isempty(Obj.Tran2DObj)
                PosPar = Obj.getTran2DPar();
                FreeIndicesPos = find(PosPar.FitPar);
                ParamVecPos = PosPar.Val(FreeIndicesPos);
                NamesPos = PosPar.Name(FreeIndicesPos);

                % Position parameters have physical bounds [-10, 10] mag
                % (typical field corrections are <0.1 mag, 10 is very conservative)
                NumPos = length(FreeIndicesPos);
                MinPos = -10 * ones(NumPos, 1);
                MaxPos = 10 * ones(NumPos, 1);

                % Concatenate
                ParamVec = [ParamVec; ParamVecPos(:)];
                ParamInfo.Names = [ParamInfo.Names; NamesPos];
                ParamInfo.Indices = [ParamInfo.Indices; ...
                    FreeIndicesPos(:) + length(AllFunPar.Val)];  % Offset for Tran2D
                ParamInfo.Min = [ParamInfo.Min; MinPos];
                ParamInfo.Max = [ParamInfo.Max; MaxPos];
                ParamInfo.NumPos = NumPos;
            end
        end

        function Obj = setFreeParamVector(Obj, ParamVec, Args)
            % Set free parameter values from a vector
            % Description: Updates parameters marked with FitPar=true from
            %              a vector, optionally including Tran2D parameters.
            % Input  : - Obj - CompositeFun object.
            %          - ParamVec - Vector of free parameter values.
            %          * ...,key,val,...
            %            'IncludeTran2D' - ParamVec includes Tran2D parameters.
            %                   Default is false.
            % Output : - Obj - Updated CompositeFun object.
            % Author : D. Kovaleva (Jan 2026)
            % Example: Model = Model.setFreeParamVector(NewParams);

            arguments
                Obj
                ParamVec
                Args.IncludeTran2D logical = false
            end

            ParamVec = ParamVec(:);

            % Get current parameter structure
            AllFunPar = Obj.getAllFunPar();
            FreeIndicesTrans = find(AllFunPar.FitPar);
            NumTrans = length(FreeIndicesTrans);

            % Update transmission parameters
            if length(ParamVec) >= NumTrans
                AllFunPar.Val(FreeIndicesTrans) = ParamVec(1:NumTrans);
                Obj.setAllFunPar(AllFunPar);
            else
                error('CompositeFun:setFreeParamVector:DimensionMismatch', ...
                    'ParamVec length (%d) is less than number of free transmission parameters (%d)', ...
                    length(ParamVec), NumTrans);
            end

            % Update Tran2D parameters if included
            if Args.IncludeTran2D && Obj.UseTran2D && ~isempty(Obj.Tran2DObj)
                PosPar = Obj.getTran2DPar();
                FreeIndicesPos = find(PosPar.FitPar);
                NumPos = length(FreeIndicesPos);

                if length(ParamVec) >= NumTrans + NumPos
                    PosParams = ParamVec(NumTrans+1:NumTrans+NumPos);
                    Obj.Tran2DObj.ParX(FreeIndicesPos) = PosParams;
                else
                    error('CompositeFun:setFreeParamVector:DimensionMismatch', ...
                        'ParamVec length (%d) is less than total free parameters (%d)', ...
                        length(ParamVec), NumTrans + NumPos);
                end
            end
        end

        function Params = buildMCMCParams(Obj, Args)
            % Build mcmcstat-compatible parameter cell array
            % Description: Creates the params structure for mcmcrun from
            %              the model's free parameters.
            % Input  : - Obj - CompositeFun object.
            %          * ...,key,val,...
            %            'IncludeTran2D' - Include Tran2D parameters. Default is false.
            %            'PriorType' - Prior type for all parameters:
            %                   'uniform' - Uniform prior (min, max bounds)
            %                   'none' - No prior (improper uniform)
            %                   Default is 'uniform'.
            % Output : - Params - Cell array for mcmcrun:
            %                   {{name, init, min, max, pri_mu, pri_sig}, ...}
            % Author : D. Kovaleva (Jan 2026)
            % Reference: mcmcstat toolbox by Marko Laine
            % Example: Params = Model.buildMCMCParams();

            arguments
                Obj
                Args.IncludeTran2D logical = false
                Args.PriorType = 'uniform'
            end

            [ParamVec, ParamInfo] = Obj.getFreeParamVector('IncludeTran2D', Args.IncludeTran2D);
            NumParams = length(ParamVec);

            Params = cell(1, NumParams);
            for I = 1:NumParams
                Name = ParamInfo.Names{I};
                Init = ParamVec(I);
                MinVal = ParamInfo.Min(I);
                MaxVal = ParamInfo.Max(I);

                % Set prior parameters based on type
                switch lower(Args.PriorType)
                    case 'uniform'
                        % Uniform prior: pri_mu and pri_sig not used by mcmcstat
                        % when bounds are finite
                        PriMu = NaN;
                        PriSig = Inf;
                    case 'none'
                        % Improper uniform (no bounds enforced by prior)
                        PriMu = NaN;
                        PriSig = Inf;
                    otherwise
                        PriMu = NaN;
                        PriSig = Inf;
                end

                % mcmcstat format: {name, initial, min, max, pri_mu, pri_sig}
                Params{I} = {Name, Init, MinVal, MaxVal, PriMu, PriSig};
            end
        end

        function Model = buildMCMCModel(Obj, InputValues, ObservedValues, Args)
            % Build mcmcstat-compatible model structure
            % Description: Creates the model structure for mcmcrun with
            %              ssfun wrapping the costFun method.
            % Input  : - Obj - CompositeFun object.
            %          - InputValues - Wavelength grid for transmission.
            %          - ObservedValues - Observed flux values.
            %          * ...,key,val,...
            %            'CostArgs' - Cell array of additional costFun arguments.
            %                   Default is {}.
            %            'X' - X coordinates for position correction. Default is [].
            %            'Y' - Y coordinates for position correction. Default is [].
            %            'IncludeTran2D' - Include Tran2D in parameter vector.
            %                   Default is false.
            % Output : - Model - Structure for mcmcrun with fields:
            %                   .ssfun - Sum-of-squares function handle
            %                   .N - Number of observations
            %                   (only mcmcstat-valid fields)
            % Author : D. Kovaleva (Jan 2026)
            % Example: Model = Obj.buildMCMCModel(Lambda, ObsFlux, 'CostArgs', CostArgs);

            arguments
                Obj
                InputValues
                ObservedValues
                Args.CostArgs cell = {}
                Args.X = []
                Args.Y = []
                Args.IncludeTran2D logical = false
            end

            % Capture data in closure (not in Model struct - mcmcstat rejects unknown fields)
            CapturedInputValues = InputValues;
            CapturedObservedValues = ObservedValues;
            CapturedCostArgs = Args.CostArgs;
            CapturedX = Args.X;
            CapturedY = Args.Y;
            CapturedIncludeTran2D = Args.IncludeTran2D;
            CapturedObj = Obj;  % Handle class - reference is captured

            % Build sum-of-squares function using closure
            % mcmcstat calls: ss = ssfun(par, data)
            % par = parameter vector, data = passed but we use closure instead
            Model.ssfun = @mcmcSSFun;
            Model.N = length(ObservedValues);

            % Nested function captures all data via closure
            function SS = mcmcSSFun(ParVec, ~)
                % Update model parameters (handle class - modifies in place)
                CapturedObj.setFreeParamVector(ParVec, 'IncludeTran2D', CapturedIncludeTran2D);

                % Call costFun to get residuals
                if ~isempty(CapturedX)
                    [~, ~, ~, Residuals] = CapturedObj.costFun(CapturedInputValues, CapturedObservedValues, ...
                        CapturedCostArgs{:}, 'X', CapturedX, 'Y', CapturedY);
                else
                    [~, ~, ~, Residuals] = CapturedObj.costFun(CapturedInputValues, CapturedObservedValues, ...
                        CapturedCostArgs{:});
                end

                % Sum of squared residuals (magnitude residuals)
                SS = sum(Residuals.^2);
            end
        end

    end

    methods % low level utilities

        function checkOverlappingParamConsistency(Obj)
            % Check for parameter value inconsistencies across functions and NaN fixed parameters
            % Input  : - Obj - CompositeFun object.
            % Output : - None (throws error if inconsistencies found, shows reminder for NaN fixed params).
            % Author : D. Kovaleva (Nov 2025)
            % Example: Model.checkOverlappingParamConsistency();  % Optional validation before calculations

            if isempty(Obj.Funs)
                return;  % Nothing to check
            end

            % Build mapping of global parameter index to {function, local parameter index, value}
            GlobalParamMap = containers.Map('KeyType', 'int32', 'ValueType', 'any');

            for Ifun = 1:numel(Obj.Funs)
                for Ipar = 1:length(Obj.Funs(Ifun).Par)
                    GlobalIndex = Obj.Funs(Ifun).ArgMapping(Ipar);
                    ParamValue = Obj.Funs(Ifun).Par(Ipar);
                    if ~isempty(Obj.Funs(Ifun).ArgNames) && length(Obj.Funs(Ifun).ArgNames) >= Ipar
                        ParamName = Obj.Funs(Ifun).ArgNames(Ipar).Description;
                    else
                        ParamName = sprintf('Param_%d', GlobalIndex);
                    end

                    if isKey(GlobalParamMap, GlobalIndex)
                        % Parameter already seen - check for consistency
                        ExistingEntries = GlobalParamMap(GlobalIndex);

                        % Check if any existing value differs from current value
                        for Ientry = 1:length(ExistingEntries)
                            ExistingValue = ExistingEntries{Ientry}{3};
                            % Check for NaN inconsistencies or numerical differences
                            if isnan(ParamValue) ~= isnan(ExistingValue) || ...
                               (~isnan(ParamValue) && ~isnan(ExistingValue) && abs(ParamValue - ExistingValue) > 1e-12)
                                % Found inconsistency - display detailed information using fprintf
                                fprintf('\n=== PARAMETER INCONSISTENCY DETECTED ===\n');
                                fprintf('Global parameter %d (%s) has different values:\n', GlobalIndex, ParamName);

                                % Display existing conflicting values
                                for Jentry = 1:length(ExistingEntries)
                                    ExistFun = ExistingEntries{Jentry}{1};
                                    ExistVal = ExistingEntries{Jentry}{3};
                                    if isnan(ExistVal)
                                        fprintf('  Function %d (%s): NaN\n', ExistFun, Obj.Funs(ExistFun).Desc);
                                    else
                                        fprintf('  Function %d (%s): %.6g\n', ExistFun, Obj.Funs(ExistFun).Desc, ExistVal);
                                    end
                                end

                                % Display current conflicting value
                                if isnan(ParamValue)
                                    fprintf('  Function %d (%s): NaN\n', Ifun, Obj.Funs(Ifun).Desc);
                                else
                                    fprintf('  Function %d (%s): %.6g\n', Ifun, Obj.Funs(Ifun).Desc, ParamValue);
                                end

                                % Display recipe to fix - prefer non-NaN value
                                SuggestedValue = ExistingValue;
                                if isnan(ExistingValue) && ~isnan(ParamValue)
                                    SuggestedValue = ParamValue;
                                end

                                fprintf('\nRecipe to fix:\n');
                                fprintf('  AllFunPar = Model.getAllFunPar();\n');
                                if isnan(SuggestedValue)
                                    fprintf('  AllFunPar.Val(%d) = 45;  %% Set meaningful value (example)\n', GlobalIndex);
                                else
                                    fprintf('  AllFunPar.Val(%d) = %.6g;  %% Set consistent value\n', GlobalIndex, SuggestedValue);
                                end
                                fprintf('  Model.setAllFunPar(AllFunPar);\n');
                                fprintf('==========================================\n\n');

                                % Throw a concise error
                                error('CompositeFun:checkOverlappingParamConsistency:Inconsistency', ...
                                      'Parameter inconsistency detected for "%s". See details above.', ParamName);
                            end
                        end

                        % Add current entry to existing list
                        NewEntry = {Ifun, Ipar, ParamValue};
                        ExistingEntries{end+1} = NewEntry;  %#ok<AGROW>
                        GlobalParamMap(GlobalIndex) = ExistingEntries;
                    else
                        % First time seeing this global parameter
                        GlobalParamMap(GlobalIndex) = {{Ifun, Ipar, ParamValue}};
                    end
                end
            end

            % Check for NaN fixed parameters (informational warning, not error)
            % Pre-allocate cell array to avoid size-changing in loop
            TotalParams = sum(arrayfun(@(f) length(f.Par), Obj.Funs));
            NaNFixedParamsCell = cell(1, TotalParams);
            NaNCount = 0;
            for Ifun = 1:numel(Obj.Funs)
                for Ipar = 1:length(Obj.Funs(Ifun).Par)
                    if ~Obj.Funs(Ifun).FitPar(Ipar) && isnan(Obj.Funs(Ifun).Par(Ipar))
                        GlobalIndex = Obj.Funs(Ifun).ArgMapping(Ipar);
                        if ~isempty(Obj.Funs(Ifun).ArgNames) && length(Obj.Funs(Ifun).ArgNames) >= Ipar
                            ParamName = Obj.Funs(Ifun).ArgNames(Ipar).Description;
                        else
                            ParamName = sprintf('Param_%d', GlobalIndex);
                        end
                        NaNCount = NaNCount + 1;
                        NaNFixedParamsCell{NaNCount} = {GlobalIndex, Ifun, Ipar, ParamName, Obj.Funs(Ifun).Desc};
                    end
                end
            end
            % Trim to actual size
            NaNFixedParamsCell = NaNFixedParamsCell(1:NaNCount);

            % Convert to matrix if there are any NaN fixed params
            if ~isempty(NaNFixedParamsCell)
                NaNFixedParams = zeros(length(NaNFixedParamsCell), 3);
                NaNFixedParamsNames = cell(length(NaNFixedParamsCell), 2);
                for i = 1:length(NaNFixedParamsCell)
                    NaNFixedParams(i,:) = [NaNFixedParamsCell{i}{1:3}];
                    NaNFixedParamsNames{i,1} = NaNFixedParamsCell{i}{4};
                    NaNFixedParamsNames{i,2} = NaNFixedParamsCell{i}{5};
                end
            else
                NaNFixedParams = [];
                NaNFixedParamsNames = {};
            end

            if ~isempty(NaNFixedParams)
                fprintf('\n=== REMINDER: NaN FIXED PARAMETERS DETECTED ===\n');
                fprintf('The following fixed parameters (FitPar=false) have NaN values:\n');
                for i = 1:size(NaNFixedParams, 1)
                    GlobalIndex = NaNFixedParams(i,1);
                    FunIndex = NaNFixedParams(i,2);
                    ParamName = NaNFixedParamsNames{i,1};
                    FunDesc = NaNFixedParamsNames{i,2};
                    fprintf('  Global parameter %d (%s) in function %d (%s)\n', GlobalIndex, ParamName, FunIndex, FunDesc);
                end

                fprintf('\nFixed parameters with NaN values cannot be used in calculations.\n');
                fprintf('Recipe to set values:\n');
                fprintf('  AllFunPar = Model.getAllFunPar();\n');

                % Show unique global indices to avoid duplicate settings
                UniqueGlobalIndices = unique(NaNFixedParams(:,1));
                for i = 1:length(UniqueGlobalIndices)
                    GlobalIndex = UniqueGlobalIndices(i);
                    % Find corresponding parameter name
                    ParamRow = find(NaNFixedParams(:,1) == GlobalIndex, 1);
                    ParamName = NaNFixedParamsNames{ParamRow,1};
                    fprintf('  AllFunPar.Val(%d) = 45;  %% Set meaningful value for %s (example)\n', GlobalIndex, ParamName);
                end

                fprintf('  Model.setAllFunPar(AllFunPar);\n');
                fprintf('===============================================\n\n');
            end

            % If we reach here, no inconsistencies found
        end

        function ArgNames = extractArgFuns(~, FunctionHandle)
            % Auto-extract ArgNames structure from function handle
            % Input  : - ~ - CompositeFun object (not used, static-like method).
            %          - FunctionHandle - Function handle to transmission function that supports GetArgNames flag.
            % Output : - ArgNames - Structure array with Name, Description, Min, Max fields.
            % Author : D. Kovaleva (Nov 2025)
            % Example: ArgNames = Model.extractArgFuns(@astro.transmission.ozoneTransmission);

            try
                % Call function with GetArgNames flag to get parameter info
                ArgNames = FunctionHandle('GetArgNames', true);
            catch ME
                error('CompositeFun:extractArgFuns:Failed', ...
                      'Cannot extract ArgNames from function handle: %s', ME.message);
            end
        end

    end

    methods % utilities

        function addFun(Obj, Desc, Handle, ArgNames, varargin)
            % Add a function component to Funs
            % Input  : - Obj - CompositeFun object.
            %          - Desc - Description string (obligatory).
            %          - Handle - Function handle (obligatory).
            %          - ArgNames - Argument names structure array (optional) for ParamMatrix elements.
            %                     For each ParamMatrix element: .Name - consecutive number in ParamMatrix,
            %                                                 .Description - parameter name,
            %                                                 .Min - lower bound,
            %                                                 .Max - upper bound.
            %                     If not submitted, ArgNames will be uploaded from the function.
            %          * ...,key,val,...
            %            'Par' - Parameter values for ParamMatrix (default from Handle).
            %                   Vector corresponding to one row of transmission function's ParamMatrix.
            %            'FitPar' - Logical vector for fitting ParamMatrix elements (default all false).
            %            'OptionalArgs' - Cell array for transmission function's optional arguments.
            % Output : - None (modifies object in-place - handle class).
            % Author : D. Kovaleva (Nov 2025)
            % Example: Model.addFun('Ozone', @astro.transmission.ozoneTransmission, [], 'Par', [45, 300]);
            %          ArgNames = Model.extractArgFuns(@astro.transmission.ozoneTransmission); % Explicit generation

            % Check obligatory inputs
            if nargin < 3
                error('CompositeFun:addFun:MissingInputs', 'Desc and Handle are obligatory');
            end

            % Auto-extract ArgNames if not provided
            if nargin < 4 || isempty(ArgNames)
                ArgNames = extractArgFuns(Obj, Handle);
            end

            % Parse optional key-value pairs
            Par = [];
            FitPar = logical([]);
            OptionalArgs = {};

            for I = 1:2:length(varargin)
                if I+1 <= length(varargin)
                    switch varargin{I}
                        case 'Par'
                            Par = varargin{I+1};
                        case 'FitPar'
                            FitPar = varargin{I+1};
                        case 'OptionalArgs'
                            OptionalArgs = varargin{I+1};
                    end
                end
            end

            % Handle empty Par - parameters can be provided later
            if isempty(Par)
                % Get number of parameters from ArgNames to set up structure
                NumParams = length(ArgNames);
                Par = NaN(1, NumParams);    % Initialize with NaN as placeholder
            end

            % Set FitPar default if not provided
            if isempty(FitPar)
                FitPar = false(size(Par));  % Already returns logical
            end

            % Create an entry for new function 
            NewFun = struct();

            % Name is the function number in order of adding
            if isempty(Obj.Funs)
                NewFun.Name = 1;
            else
                NewFun.Name = numel(Obj.Funs) + 1;
            end

            NewFun.Desc = Desc;
            NewFun.Handle = Handle;
            NewFun.Par = Par(:)';
            NewFun.FitPar = FitPar(:);  
            NewFun.OptionalArgs = OptionalArgs;
            NewFun.ArgNames = ArgNames;  % Store ArgNames structure directly
            NewFun.ArgMapping = [];  % Will be filled by argMapping
            NewFun.PreCalc = [];  % Placeholder - will come from function cache if available

            % Add to Funs array 
            if isempty(Obj.Funs)
                Obj.Funs = NewFun;
            else
                Obj.Funs(end+1) = NewFun;
            end

            % Update ArgMapping for the new function
            argMapping(Obj);
        end

        function argMapping(Obj)
            % Map parameters of the last added function to global parameter indices
            % Input  : - Obj - CompositeFun object.
            % Output : - None (modifies object in-place - handle class).
            % Author : D. Kovaleva (Nov 2025)

            if isempty(Obj.Funs)
                return;
            end

            % Process the last added function
            CurrentFun = Obj.Funs(end);
            NumParams = length(CurrentFun.Par);

            % Build current global parameter name list from existing functions
            % Find maximum global index first to pre-allocate
            MaxGlobalIndex = 0;
            for Ifun = 1:(numel(Obj.Funs)-1)
                if ~isempty(Obj.Funs(Ifun).ArgMapping)
                    MaxGlobalIndex = max(MaxGlobalIndex, max(Obj.Funs(Ifun).ArgMapping));
                end
            end

            % Pre-allocate GlobalParamNames
            GlobalParamNames = cell(1, MaxGlobalIndex);
            NextGlobalIndex = MaxGlobalIndex + 1;

            % First, process all existing functions (except the last one) to build current state
            for Ifun = 1:(numel(Obj.Funs)-1)
                for Ipar = 1:length(Obj.Funs(Ifun).Par)
                    ExistingGlobalIndex = Obj.Funs(Ifun).ArgMapping(Ipar);
                    % Build parameter name from ArgNames
                    if ~isempty(Obj.Funs(Ifun).ArgNames) && length(Obj.Funs(Ifun).ArgNames) >= Ipar
                        ParamName = Obj.Funs(Ifun).ArgNames(Ipar).Description;
                        GlobalParamNames{ExistingGlobalIndex} = ParamName;
                    end
                end
            end

            % Now process the last function's parameters
            for Ipar = 1:NumParams
                % Get parameter name (stored in Description field)
                ParamName = CurrentFun.ArgNames(Ipar).Description;

                % Check if parameter exists in global list
                ExistingIndex = find(strcmp(GlobalParamNames, ParamName), 1);

                if isempty(ExistingIndex)
                    % New parameter, assign next available index
                    GlobalIndex = NextGlobalIndex;
                    NextGlobalIndex = NextGlobalIndex + 1;
                else
                    % Parameter exists, use existing index
                    GlobalIndex = ExistingIndex;
                end

                % Store mapping for this function
                Obj.Funs(end).ArgMapping(Ipar) = GlobalIndex;
            end
        end

        function preCalc(Obj, X)
            % Pre-calculate function values for functions with all fixed parameters
            % Input  : - Obj - CompositeFun object.
            %          - X - Input values (e.g., wavelengths).
            % Output : - None (modifies object in-place - handle class).
            % Author : D. Kovaleva (Nov 2025)

            if nargin < 2 || isempty(X)
                return;
            end

            Nfun = numel(Obj.Funs);
            for Ifun = 1:Nfun
                if all(~Obj.Funs(Ifun).FitPar)
                    % Check for NaN parameters before pre-calculation
                    if any(isnan(Obj.Funs(Ifun).Par))
                        error('CompositeFun:preCalc:NaNParameters', ...
                              'Cannot pre-calculate function %d (%s): contains NaN parameter values. Use setAllFunPar() to set parameter values first.', ...
                              Ifun, Obj.Funs(Ifun).Desc);
                    end

                    % All parameters are fixed - calculate once and store result
                    try
                        % Calculate result once
                        Obj.Funs(Ifun).PreCalc = Obj.Funs(Ifun).Handle(X, Obj.Funs(Ifun).Par, Obj.Funs(Ifun).OptionalArgs{:});

                        % Future calls to evaluate() will use this PreCalc value via 'Return' argument
                        % instead of recalculating

                    catch ME
                        % Configuration error check
                        error('CompositeFun:preCalc:CalculationFailed', ...
                              'Pre-calculation failed for function %d (%s): %s', ...
                              Ifun, Obj.Funs(Ifun).Desc, ME.message);
                    end
                else
                    % Some parameters will be fitted - clear any existing PreCalc
                    Obj.Funs(Ifun).PreCalc = [];
                end
            end
        end
    end

    methods % evaluation
        function Y=evaluateAllFunParInput(Obj, X, AllFunPar)
            % Evaluate the composite function
            % Input  : - Obj - CompositeFun object.
            %          - X - Input values (e.g., wavelengths), a vector.
            %          - AllFunPars - Full parameter matrix (optional).
            %                       If vector: single parameter set.
            %                       If matrix: each row is a parameter set.
            %                       If not provided, uses stored parameter values.
            % Output : - Y - Output values matrix (wavelengths × parameter_sets).
            % Author : D. Kovaleva (Nov 2025)

            if nargin < 3
                AllFunPar = [];
            end

            % Determine number of parameter sets
            if ~isempty(AllFunPar)
                NumParamSets = size(AllFunPar, 1);
            else
                NumParamSets = 1;
            end

            Nfun = numel(Obj.Funs);

            switch Obj.FunOperator                       % there may be more FunOperator options
                case '*'

                    Y = ones(length(X), NumParamSets);
                    for Ifun=1:1:Nfun
                        % Check if all parameters for this function are fixed and pre-calculated
                        if ~isempty(Obj.Funs(Ifun).PreCalc) && all(~Obj.Funs(Ifun).FitPar)
                            % Use pre-calculated values - replicate for all parameter sets
                            Y = Y .* repmat(Obj.Funs(Ifun).PreCalc(:), 1, NumParamSets);
                        else
                            % Build parameter matrix for this function
                            if ~isempty(AllFunPar)
                                % Extract parameters for this function from AllFunPar matrix
                                ParMatrix = zeros(NumParamSets, length(Obj.Funs(Ifun).Par));
                                for Ipar = 1:length(Obj.Funs(Ifun).Par)
                                    AllIndex = Obj.Funs(Ifun).ArgMapping(Ipar);
                                    ParMatrix(:, Ipar) = AllFunPar(:, AllIndex);
                                end
                            else
                                % Use stored parameter values - single parameter set
                                ParMatrix = Obj.Funs(Ifun).Par(:)';
                            end

                            % Check for NaN parameters
                            if any(isnan(ParMatrix(:)))
                                Obj.addStatus('evaluateAllFunParInput', 'error', ...
                                    'Cannot evaluate: some parameters contain NaN values. Use setAllFunParsStruct() to set parameter values first.', ...
                                    'CompositeFun:evaluate:NaNParameters');
                                Y = nan(length(X), NumParamSets);
                                return;
                            end

                            % If all rows of ParMatrix are identical, evaluate once and replicate
                            % (avoids passing multi-row input to functions that don't support it)
                            if NumParamSets > 1 && size(ParMatrix, 1) > 1 && ...
                               all(all(ParMatrix == ParMatrix(1,:), 2))
                                FunResult = Obj.Funs(Ifun).Handle(X, ParMatrix(1,:), Obj.Funs(Ifun).OptionalArgs{:});
                                FunResult = repmat(FunResult(:), 1, NumParamSets);
                            else
                                FunResult = Obj.Funs(Ifun).Handle(X, ParMatrix, Obj.Funs(Ifun).OptionalArgs{:});
                            end
                            Y = Y .* FunResult;
                        end
                    end
                otherwise
                    error('Composite function Operator: %s - not supported yet',Obj.FunOperator);
            end

        end

        function Y=evaluate(Obj, X, FittedPars)
            % Evaluate the composite function using only fitted parameters
            % Input  : - Obj - CompositeFun object.
            %          - X - Input values (e.g., wavelengths), a vector.
            %          - FittedPars - Fitted parameter matrix only.
            %                          If vector: single parameter set.
            %                          If matrix: each row is a parameter set.
            %                          Fixed parameters are taken from stored Obj.Funs.Par values.
            % Output : - Y - Output values matrix (wavelengths × parameter_sets).
            % Author : D. Kovaleva (Nov 2025)

            % Validate FittedPars size
            NumFittedPars = Obj.numFittedPar();
            if size(FittedPars, 2) ~= NumFittedPars
                error('CompositeFun:evaluate:FittedParsSizeMismatch', ...
                      'FittedPars has %d columns but %d fitted parameters expected', ...
                      size(FittedPars, 2), NumFittedPars);
            end

            NumParamSets = size(FittedPars, 1);
            Nfun = numel(Obj.Funs);

            % Track fitted parameter usage across all functions
            FittedParIndex = 0;

            switch Obj.FunOperator
                case '*'
                    Y = ones(length(X), NumParamSets);
                    for Ifun=1:1:Nfun
                        % Check if all parameters for this function are fixed and pre-calculated
                        if ~isempty(Obj.Funs(Ifun).PreCalc) && all(~Obj.Funs(Ifun).FitPar)
                            % Use pre-calculated values - replicate for all parameter sets
                            Y = Y .* repmat(Obj.Funs(Ifun).PreCalc(:), 1, NumParamSets);
                        else
                            % Build parameter matrix for this function
                            NumFunParams = length(Obj.Funs(Ifun).Par);
                            ParMatrix = zeros(NumParamSets, NumFunParams);

                            for Ipar = 1:NumFunParams
                                if Obj.Funs(Ifun).FitPar(Ipar)
                                    % This is a fitted parameter - take from FittedPars input
                                    FittedParIndex = FittedParIndex + 1;
                                    ParMatrix(:, Ipar) = FittedPars(:, FittedParIndex);
                                else
                                    % This is a fixed parameter - take from stored Obj.Funs.Par
                                    FixedValue = Obj.Funs(Ifun).Par(Ipar);
                                    if isnan(FixedValue)
                                        error('CompositeFun:evaluate:NaNFixedParameter', ...
                                              'Fixed parameter %d in function %d (%s) has NaN value. Use setAllFunPar() to set fixed parameters first.', ...
                                              Ipar, Ifun, Obj.Funs(Ifun).Name);
                                    end
                                    ParMatrix(:, Ipar) = FixedValue;
                                end
                            end

                            FunResult = Obj.Funs(Ifun).Handle(X, ParMatrix, Obj.Funs(Ifun).OptionalArgs{:});
                            Y = Y .* FunResult;
                        end
                    end
                otherwise
                    error('Composite function Operator: %s - not supported yet',Obj.FunOperator);
            end
        end

    end

    % ===================================================================
    % Tran2D Integration Methods
    % ===================================================================

    methods
        function addTran2D(Obj, Tran2DObj, Args)
            % Add position-dependent correction using Tran2D object
            % Input  : - Tran2DObj: Tran2D object for spatial corrections
            %          * ...,key,val,...
            %            'X_ref' - Reference X coordinate for normalization.
            %                   If provided with Y_ref, normalizes polynomial immediately.
            %                   Default is [] (no normalization).
            %            'Y_ref' - Reference Y coordinate for normalization.
            %                   If provided with X_ref, normalizes polynomial immediately.
            %                   Default is [] (no normalization).
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : None (modifies Obj in place)
            % Author : D. Kovaleva (Nov 2025)
            % Example: Model.addTran2D(Tran2DObj, 'Verbose', true);
            %          Model.addTran2D(Tran2DObj, 'X_ref', 1000, 'Y_ref', 1000);

            arguments
                Obj
                Tran2DObj
                Args.X_ref = []
                Args.Y_ref = []
                Args.Verbose logical = false
            end

            % Validate input is a Tran2D object
            if ~isa(Tran2DObj, 'Tran2D')
                error('CompositeFun:addTran2D:InvalidInput', ...
                      'Input must be a Tran2D object');
            end

            % Store the Tran2D object and enable flag
            Obj.Tran2DObj = Tran2DObj;
            Obj.UseTran2D = true;

            if Args.Verbose
                fprintf('Tran2D position correction added to CompositeFun\n');
                fprintf('  Number of ParX parameters: %d\n', length(Tran2DObj.ParX));
                fprintf('  Number of ParY parameters: %d\n', length(Tran2DObj.ParY));
            end

            % Optionally normalize at reference position
            if ~isempty(Args.X_ref) && ~isempty(Args.Y_ref)
                Obj.normalizePositionPolynomial(Args.X_ref, Args.Y_ref, 'Verbose', Args.Verbose);
            elseif ~isempty(Args.X_ref) || ~isempty(Args.Y_ref)
                warning('CompositeFun:addTran2D:IncompleteReference', ...
                        'Both X_ref and Y_ref must be provided for normalization. Skipping normalization.');
            end
        end

        function resetTran2DParams(Obj, Args)
            % Reset Tran2D position polynomial parameters to zeros
            % Input  : * ...,key,val,...
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : None (modifies Obj in place)
            % Author : D. Kovaleva (Nov 2025)
            % Example: Model.resetTran2DParams('Verbose', true);

            arguments
                Obj
                Args.Verbose logical = false
            end

            if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                warning('CompositeFun:resetTran2DParams:NoTran2D', ...
                        'Tran2D not initialized. Nothing to reset.');
                return;
            end

            % Reset ParX and ParY to zeros
            Obj.Tran2DObj.ParX = zeros(size(Obj.Tran2DObj.ParX));
            Obj.Tran2DObj.ParY = zeros(size(Obj.Tran2DObj.ParY));

            if Args.Verbose
                fprintf('Tran2D parameters reset to zeros\n');
                fprintf('  ParX: %d parameters\n', length(Obj.Tran2DObj.ParX));
                fprintf('  ParY: %d parameters\n', length(Obj.Tran2DObj.ParY));
            end
        end

        function Transmission = evaluateWithPosition(Obj, Lambda, X, Y, Args)
            % Evaluate transmission including position-dependent corrections
            % Input  : - Lambda: Wavelength grid [N_lambda x 1]
            %          - X: X coordinates [N_sources x 1]
            %          - Y: Y coordinates [N_sources x 1]
            %          * ...,key,val,...
            %            'TransParams' - Wavelength-dependent transmission parameters.
            %                   If empty, uses current values from Obj. Default is [].
            %            'PosParams' - Position-dependent polynomial parameters (ParX).
            %                   If empty, uses current values from Tran2DObj. Default is [].
            %            'ValInp' - Boolean flag for validation of inputs. Default is true.
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : - Transmission: [N_sources x N_lambda] matrix
            %                   Transmission(i,j) = transmission for source i at wavelength j
            % Author : D. Kovaleva (Nov 2025)
            % Example: Trans = Model.evaluateWithPosition(Lambda, X, Y);

            arguments
                Obj
                Lambda
                X
                Y
                Args.TransParams = []
                Args.PosParams = []
                Args.ValInp logical = true
                Args.Verbose logical = false
            end

            % Ensure column vectors
            Lambda = Lambda(:);
            X = X(:);
            Y = Y(:);

            N_lambda = length(Lambda);
            N_sources = length(X);

            if Args.ValInp
                if length(Y) ~= N_sources
                    error('CompositeFun:evaluateWithPosition:DimensionMismatch', ...
                          'X and Y must have same length (X: %d, Y: %d)', N_sources, length(Y));
                end
            end

            % Step 1: Evaluate base transmission (wavelength-dependent)
            if isempty(Args.TransParams)
                Transmission_base = Obj.evaluateAllFunParInput(Lambda);
            else
                Transmission_base = Obj.evaluateAllFunParInput(Lambda, Args.TransParams);
            end
            Transmission_base = Transmission_base(:);  % Ensure column vector

            % Step 2: Check if Tran2D is enabled
            if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                % No position correction - replicate base transmission for all sources
                Transmission = repmat(Transmission_base', N_sources, 1);

                if Args.Verbose
                    fprintf('Position correction disabled - returning replicated base transmission\n');
                end
                return;
            end

            % Step 3: Update Tran2D parameters if provided
            if ~isempty(Args.PosParams)
                Obj.Tran2DObj.ParX = Args.PosParams(:)';  % Ensure row vector
            end

            % Step 4: Calculate position-dependent correction in magnitude space
            % Use Tran2D's forward() method - it returns [Xi, Yi] where Xi is the magnitude correction
%             Coo = [X, Y];
            [FieldCorrectionMag, ~] = Obj.Tran2DObj.forward([X, Y]);
            FieldCorrectionMag = FieldCorrectionMag(:);  % [N_sources x 1]

            % Check for invalid values from Tran2D
            if any(isnan(FieldCorrectionMag)) || any(isinf(FieldCorrectionMag))
                error('CompositeFun:evaluateWithPosition:InvalidTran2D', ...
                      'Tran2D.forward() produced NaN or Inf values.\n  ParX range: %.4e - %.4e\n  Coordinates: X=[%.2f - %.2f], Y=[%.2f - %.2f]', ...
                      min(Obj.Tran2DObj.ParX), max(Obj.Tran2DObj.ParX), min(X), max(X), min(Y), max(Y));
            end

            % Step 5: Convert magnitude correction to transmission space
            % Polynomial was fitted to residuals: MagResid = Observed - Predicted (positive when model too bright)
            % At each position, FieldCorrectionMag = Hx*ParX where ParX was fitted to MagResid directly
            % Since we multiply in transmission space,
            % we use: T_corrected = T_base × 10^(-0.4 × FieldCorrectionMag)
         
            FieldCorrectionTransmission = 10.^(-0.4 * FieldCorrectionMag);  % [N_sources x 1]

            % Step 6: Build 2D transmission matrix [N_sources x N_lambda]
            Transmission_base_replicated = repmat(Transmission_base', N_sources, 1);
            FieldCorrectionTransmission_replicated = repmat(FieldCorrectionTransmission, 1, N_lambda);
            Transmission = Transmission_base_replicated .* FieldCorrectionTransmission_replicated;

            % Check for unphysical transmission values
            if any(Transmission(:) > 1)
                warning('CompositeFun:evaluateWithPosition:UnphysicalTransmission', ...
                        ['Transmission exceeds 1.0 (max=%.4f). \n' ...
                         '  Base transmission range: %.4f - %.4f\n' ...
                         '  Field correction mag range: %.4f - %.4f mag\n' ...
                         '  Field correction transmission range: %.4f - %.4f\n' ...
                         '  Final transmission range: %.4f - %.4f'], ...
                        max(Transmission(:)), min(Transmission_base), max(Transmission_base), ...
                        min(FieldCorrectionMag), max(FieldCorrectionMag), ...
                        min(FieldCorrectionTransmission), max(FieldCorrectionTransmission), ...
                        min(Transmission(:)), max(Transmission(:)));
            end

            if Args.Verbose
                fprintf('Position-dependent transmission calculated\n');
                fprintf('  Sources: %d, Wavelengths: %d\n', N_sources, N_lambda);
                fprintf('  Base transmission range: %.4f - %.4f\n', ...
                        min(Transmission_base), max(Transmission_base));
                fprintf('  Field correction range: %.4f - %.4f mag\n', ...
                        min(FieldCorrectionMag), max(FieldCorrectionMag));
                fprintf('  Field correction transmission range: %.4f - %.4f\n', ...
                        min(FieldCorrectionTransmission), max(FieldCorrectionTransmission));
                fprintf('  Total transmission range: %.4f - %.4f\n', ...
                        min(Transmission(:)), max(Transmission(:)));
            end
        end

        function normalizePositionPolynomial(Obj, X_ref, Y_ref, Args)
            % Normalize position polynomial so P(X_ref, Y_ref) = 1
            % This prevents degeneracy with wavelength transmission normalization
            %
            % NOTE: Normalization is OPTIONAL and not needed for iterative optimization
            % where position corrections are fitted separately from wavelength transmission.
            % Use only if you need to enforce a specific reference point constraint.
            %
            % Input  : - X_ref: Reference X coordinate (typically field center)
            %          - Y_ref: Reference Y coordinate (typically field center)
            %          * ...,key,val,...
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : None (modifies Obj.Tran2DObj.ParX in place)
            % Author : D. Kovaleva (Nov 2025)
            % Example: Model.normalizePositionPolynomial(863, 863);  % For 1726-pixel detector

            arguments
                Obj
                X_ref
                Y_ref
                Args.Verbose logical = false
            end

            if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                error('CompositeFun:normalizePositionPolynomial:NoTran2D', ...
                      'Tran2D not initialized. Call addTran2D() first.');
            end

            % Evaluate correction at reference position
            Coo_ref = [X_ref, Y_ref];
            [P_ref, ~] = Obj.Tran2DObj.forward(Coo_ref);

            if Args.Verbose
                fprintf('Normalizing position polynomial\n');
                fprintf('  Reference position: (%.1f, %.1f)\n', X_ref, Y_ref);
                fprintf('  Correction at reference before normalization: %.6f mag\n', P_ref);
            end

            % Normalize: subtract offset so P(X_ref, Y_ref) = 0 in magnitude space
            % This means transmission correction = 10^(-0.4 * 0) = 1 at reference
            % We do this by adjusting all parameters to shift the polynomial
            % Since P = sum(c_i * f_i(x,y)), we need to subtract P_ref from the result
            % This is typically done by adjusting the constant term

            % For Tran2D, ParX(1) is usually the constant term
            % Adjust it to make P(X_ref, Y_ref) = 0
            if ~isempty(Obj.Tran2DObj.ParX) && length(Obj.Tran2DObj.ParX) >= 1
                Obj.Tran2DObj.ParX(1) = Obj.Tran2DObj.ParX(1) - P_ref;

                % Verify normalization
                [P_ref_new, ~] = Obj.Tran2DObj.forward(Coo_ref);

                if Args.Verbose
                    fprintf('  Correction at reference after normalization: %.6f mag\n', P_ref_new);
                    fprintf('  Transmission factor at reference: %.6f\n', 10^(-0.4 * P_ref_new));
                end
            else
                warning('CompositeFun:normalizePositionPolynomial:NoConstantTerm', ...
                        'Cannot normalize - ParX is empty or has no constant term');
            end
        end

        function Par = getTran2DPar(Obj)
            % Get Tran2D parameters in standard format
            % Compatible with getAllFunPar format
            % Output : - Par: Structure with fields:
            %                   .Name - Parameter names
            %                   .Val - Parameter values
            %                   .FitPar - Fitted parameter flags
            % Author : D. Kovaleva (Nov 2025)
            % Example: PosPar = Model.getTran2DPar();

            if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                % Return empty structure
                Par.Name = {};
                Par.Val = [];
                Par.FitPar = [];
                return;
            end

            N_params = length(Obj.Tran2DObj.ParX);

            % Build parameter names (column cell array for consistency)
            Par.Name = cell(N_params, 1);
            for I = 1:N_params
                Par.Name{I} = sprintf('PosCoeff_%d', I);
            end

            % Get current parameter values 
            Par.Val = Obj.Tran2DObj.ParX(:);

            % By default, all position parameters are fittable (column vector)
            Par.FitPar = true(N_params, 1);
        end

        function setTran2DParams(Obj, ParValues, Args)
            % Set Tran2D parameters from vector
            % Input  : - ParValues: Vector of position polynomial coefficients
            %          * ...,key,val,...
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : None (modifies Obj.Tran2DObj.ParX in place)
            % Author : D. Kovaleva (Nov 2025)
            % Example: Model.setTran2DParams([0.1, 0.2, 0.3]);

            arguments
                Obj
                ParValues
                Args.Verbose logical = false
            end

            if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                error('CompositeFun:setTran2DParams:NoTran2D', ...
                      'Tran2D not initialized. Call addTran2D() first.');
            end

            % Ensure row vector
            ParValues = ParValues(:)';

            % Validate size
            N_expected = length(Obj.Tran2DObj.ParX);
            if length(ParValues) ~= N_expected
                error('CompositeFun:setTran2DParams:SizeMismatch', ...
                      'Expected %d parameters, got %d', N_expected, length(ParValues));
            end

            % Set parameters
            Obj.Tran2DObj.ParX = ParValues;

            if Args.Verbose
                fprintf('Tran2D parameters updated: %d coefficients\n', length(ParValues));
            end
        end

        function AllFunPar = getAllFunParWithTran2D(Obj)
            % Get all parameters including both function and Tran2D parameters
            % Output : - AllFunPar: Structure with fields:
            %                   .Name - Combined parameter names
            %                   .Val - Combined parameter values
            %                   .FitPar - Combined fitted parameter flags
            % Author : D. Kovaleva (Nov 2025)
            % Example: AllParams = Model.getAllFunParWithTran2D();

            % Get function parameters
            FunPar = Obj.getAllFunPar();

            % Get Tran2D parameters
            PosPar = Obj.getTran2DPar();

            % Combine them (vertical concatenation for column vectors)
            AllFunPar.Name = [FunPar.Name; PosPar.Name];
            AllFunPar.Val = [FunPar.Val; PosPar.Val];
            AllFunPar.FitPar = [FunPar.FitPar; PosPar.FitPar];
        end

        function [FitPosResult, Obj] = fitPositionPolynomial(Obj, X, Y, MagResid, Args)
            % Fit position polynomial using Tran2D's fitDesignMatrix method
            % Input  : - X: X coordinates [N_sources x 1]
            %          - Y: Y coordinates [N_sources x 1]
            %          - MagResid: Magnitude residuals [N_sources x 1]
            %                   (mag_obs - mag_model_base)
            %          * ...,key,val,...
            %            'Method' - Fitting method: '\' or 'lscov'. Default is '\'.
            %            'ErrMag' - Magnitude errors for lscov method. Default is [].
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : - FitPosResult: Structure with fit results from Tran2D.fitDesignMatrix
            %          - Obj: Updated CompositeFun object with fitted PosParams
            % Author : D. Kovaleva (Dec 2025)
            % Example: [FitPosResult, Model] = Model.fitPositionPolynomial(X, Y, MagResid);
            %
            % Note: This method wraps Tran2D's fitDesignMatrix for convenience.
            %       For position-dependent photometric corrections:
            %       - ParX contains the magnitude correction polynomial
            %       - ParY is not used (can be set to zeros or ignored)

            arguments
                Obj
                X
                Y
                MagResid
                Args.Method = '\';
                Args.ErrMag = [];
                Args.Verbose logical = false
            end

            if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                error('CompositeFun:fitPositionPolynomial:NoTran2D', ...
                      'Tran2D not initialized. Call addTran2D() first.');
            end

            % Ensure column vectors
            X = X(:);
            Y = Y(:);
            MagResid = MagResid(:);

            % Get design matrix using Tran2D
            Coo = [X, Y];
            [Hx, Hy] = Obj.Tran2DObj.design_matrix(Coo);

            % For photometric corrections, we only use ParX (magnitude correction)
            % ParY can be set to zeros since we don't need Y-coordinate transformation
            DummyY = zeros(size(MagResid));

            % Use Tran2D's fitDesignMatrix method
            % MagResid follows convention: Mag_obs - Mag_pred (positive when model too bright in flux)
            % ParX fitted to MagResid directly, so:
            %   - FieldCorrectionMag = Hx * ParX ≈ MagResid
            %   - T_correction = 10^(-0.4 * FieldCorrectionMag)
            %   - If model too bright (MagResid > 0), T_correction < 1, reducing transmission
            [FitPosResult, Obj.Tran2DObj] = Obj.Tran2DObj.fitDesignMatrix(Hx, Hy, MagResid, DummyY, ...
                                                                     'Method', Args.Method, ...
                                                                     'ErrX', Args.ErrMag, ...
                                                                     'ErrY', []);

            if Args.Verbose
                fprintf('Position polynomial fitted using Tran2D.fitDesignMatrix\n');
                fprintf('  Number of sources: %d\n', length(X));
                fprintf('  Number of parameters: %d\n', length(FitPosResult.ParX));
                fprintf('  RMS residual: %.4f mag\n', FitPosResult.RmsX);
                fprintf('  ParX range: [%.6f, %.6f]\n', min(FitPosResult.ParX), max(FitPosResult.ParX));
            end
        end

        function [Residuals, Cost, PredictedValues, UnweightedResiduals, MagErr] = costFun(Obj, InputValues, ObservedValues, Args)
            % Cost function for CompositeFun optimization with optional Tran2D
            % Input  : - Obj - CompositeFun object.
            %          - InputValues - Wavelength grid [N_input x 1].
            %          - ObservedValues - Observed flux [N_obs x 1].
            %          * ...,key,val,...
            %            'TransParams' - Parameter override vector. Default is [].
            %            'X' - Source X coordinates [N_obs x 1]. Default is [].
            %            'Y' - Source Y coordinates [N_obs x 1]. Default is [].
            %            'WeightMatrix' - Calibrator spectra [N_wvl x N_obs]. Default is [].
            %            'PrecomputedMagErr' - Pre-computed magnitude errors [N_obs x 1].
            %                   Must be computed before optimization via PhotCalibTrans.propagateCalibratorMagErr.
            %                   Default is [].
            %            'PrecomputedSpecFluxMatrix' - Pre-computed interpolated spectra [N_input x N_obs].
            %                   Calibrator spectra interpolated onto transmission wavelength grid.
            %                   Must be computed before optimization via PhotCalibTrans.resampleCalibratorSpectra.
            %                   Avoids repeated interpolation on every costFun call. Default is [].
            %            'IntegrationDim' - Integration dimension (1 or 2). Default is 2.
            %            'TransmissionMode' - Enable transmission mode. Default is false.
            %            'CalibWavelength' - Calibrator wavelength grid [Angstrom]. Default is SpecWvl.
            %            'ExpTime' - Exposure time [s]. Default is 20.
            %            'CostType' - 'sse', 'mae', or 'rmse'. Default is 'sse'.
            %            'ValInp' - Validate inputs. Default is true.
            %            'Verbose' - Verbose output. Default is false.
            % Output : - Residuals - Weighted residuals [N_obs x 1] (r/σ if MagErr available).
            %          - Cost - Scalar cost value.
            %          - PredictedValues - Model-predicted flux [N_obs x 1] (in TransmissionMode).
            %          - UnweightedResiduals - Unweighted magnitude residuals [N_obs x 1].
            %          - MagErr - Magnitude errors [N_obs x 1] (from PrecomputedMagErr).
            % Author : D. Kovaleva (Dec 2025)

            arguments
                Obj
                InputValues                           % Input values [N_input x 1]
                ObservedValues                        % Observed values [N_obs x 1]
                Args.TransParams = []                 % Parameter override
                Args.X = []                           % X coordinates [N_obs x 1]
                Args.Y = []                           % Y coordinates [N_obs x 1]
                Args.WeightMatrix = []                % Calibrator spectra [N_wvl x N_obs]
                Args.PrecomputedMagErr = []           % Pre-computed magnitude errors [N_obs x 1]
                Args.PrecomputedSpecFluxMatrix = []   % Pre-computed interpolated spectra [N_input x N_obs]
                Args.IntegrationDim = 2               % Integration dimension
                Args.TransmissionMode logical = false % Enable transmission-specific mode
                Args.CalibWavelength = CompositeFun.SpecWvl  % Calibrator wavelength grid [Angstrom]
                Args.ExpTime = 20                     % Exposure time [s]
                Args.PerSourceZenithAngles = []        % Per-source zenith angles [N_obs x 1]
                % Per-source FIXED atmospheric parameters. Each is a vector
                % of length N_obs. Overrides the corresponding column of
                % the broadcast PerSourceParams matrix. Meant for cases
                % where atmospheric parameters are derived from per-source
                % airmass via a lookup (e.g. astro.transmission.
                % atmParFromAirmass) and held FIXED during the fit.
                Args.PerSourcePWV_cm       = []
                Args.PerSourceTauAod500    = []
                Args.PerSourceCenter_Ang   = []
                Args.CostType = 'sse'                 % Cost function type
                Args.ValInp logical = true
                Args.Verbose logical = false
            end

            % Initialize outputs for early return on validation error
            Residuals = [];
            Cost = Inf;
            PredictedValues = [];
            UnweightedResiduals = [];
            MagErr = [];

          %      H = constant.h('SI');      % Planck constant [J·s]
                H = 6.62607015e-34;         % SI 2019 Plank constant
                C = constant.c('SI');      % Speed of light [m/s]

            % ====================================================================
            % STEP 1: VALIDATE INPUTS
            % ====================================================================

            if Args.ValInp
                if ~isa(Obj, 'tools.math.fun.CompositeFun')
                    Obj.addStatus('costFun', 'error', 'Obj must be a tools.math.fun.CompositeFun object', 'CompositeFun:InvalidObject');
                    Residuals = NaN;
                    PredictedValues = NaN;
                    UnweightedResiduals = NaN;
                    return;
                end
            end

            % Extract or validate parameters
            if isempty(Args.TransParams)
                TransParams = Obj.valuesAllFunPar();
                if Args.Verbose
                    fprintf('Extracted %d parameters from CompositeFun\n', length(TransParams));
                end
            else
                TransParams = Args.TransParams;
                if Args.ValInp
                    ExpectedNumParams = Obj.numAllFunPar();
                    if length(TransParams) ~= ExpectedNumParams
                        Obj.addStatus('costFun', 'error', sprintf('TransParams size (%d) does not match Obj parameter count (%d)', length(TransParams), ExpectedNumParams), 'CompositeFun:ParamCountMismatch');
                        Residuals = NaN;
                        PredictedValues = NaN;
                        UnweightedResiduals = NaN;
                        return;
                    end
                end
                if Args.Verbose
                    fprintf('Using provided TransParams (%d parameters)\n', length(TransParams));
                end
            end

            if Args.ValInp
                if any(isnan(TransParams))
                    Obj.addStatus('costFun', 'error', 'TransParams contains NaN', 'CompositeFun:NaNParams');
                    Residuals = NaN;
                    PredictedValues = NaN;
                    UnweightedResiduals = NaN;
                    return;
                end
            end

            % Ensure column vectors
            InputValues = InputValues(:);
            ObservedValues = ObservedValues(:);

            NCalUsed = length(ObservedValues);
            Ninput = length(InputValues);

            % Initialize outputs for all paths
            UnweightedResiduals = [];
            MagErr = [];

            if Args.ValInp
                if NCalUsed == 0
                    Obj.addStatus('costFun', 'error', 'ObservedValues is empty', 'CompositeFun:EmptyObserved');
                    Residuals = NaN;
                    PredictedValues = NaN;
                    UnweightedResiduals = NaN;
                    return;
                end
                if Ninput == 0
                    Obj.addStatus('costFun', 'error', 'InputValues is empty', 'CompositeFun:EmptyInput');
                    Residuals = NaN;
                    PredictedValues = NaN;
                    UnweightedResiduals = NaN;
                    return;
                end

                % Validate X, Y if using Tran2D and coordinates are provided
                if Obj.UseTran2D && ~isempty(Args.X) && ~isempty(Args.Y)
                    if length(Args.X) ~= NCalUsed
                        Obj.addStatus('costFun', 'error', sprintf('X size (%d) does not match number of observations (%d)', length(Args.X), NCalUsed), 'CompositeFun:XSizeMismatch');
                        Residuals = nan(NCalUsed, 1);
                        PredictedValues = nan(NCalUsed, 1);
                        UnweightedResiduals = nan(NCalUsed, 1);
                        return;
                    end
                    if length(Args.Y) ~= NCalUsed
                        Obj.addStatus('costFun', 'error', sprintf('Y size (%d) does not match number of observations (%d)', length(Args.Y), NCalUsed), 'CompositeFun:YSizeMismatch');
                        Residuals = nan(NCalUsed, 1);
                        PredictedValues = nan(NCalUsed, 1);
                        UnweightedResiduals = nan(NCalUsed, 1);
                        return;
                    end
                end

                % Validate WeightMatrix if provided (skip for TransmissionMode - different dimensions)
                if ~isempty(Args.WeightMatrix) && ~Args.TransmissionMode
                    [WRows, WCols] = size(Args.WeightMatrix);
                    if WRows ~= NCalUsed || WCols ~= Ninput
                        Obj.addStatus('costFun', 'error', sprintf('WeightMatrix size [%d x %d] must match [NCalUsed=%d x Ninput=%d]', WRows, WCols, NCalUsed, Ninput), 'CompositeFun:WeightMatrixSize');
                        Residuals = nan(NCalUsed, 1);
                        PredictedValues = nan(NCalUsed, 1);
                        UnweightedResiduals = nan(NCalUsed, 1);
                        return;
                    end
                end
            end

            if Args.Verbose
                fprintf('=== COMPOSITEFUN COST FUNCTION ===\n');
                fprintf('Number of observations: %d\n', NCalUsed);
                fprintf('Number of input points: %d\n', Ninput);
                fprintf('Input range: %.3f - %.3f\n', min(InputValues), max(InputValues));
            end

            % ====================================================================
            % STEP 2: CALCULATE PREDICTED VALUES AND RESIDUALS
            % ====================================================================

            UsePositionCorrections = Obj.UseTran2D && ~isempty(Args.X) && ~isempty(Args.Y);

            if Args.TransmissionMode
                % ============================================================
                % TRANSMISSION-SPECIFIC MODE
                % ============================================================
                if isempty(Args.WeightMatrix)
                    Obj.addStatus('costFun', 'error', 'TransmissionMode requires WeightMatrix (spectra)', 'CompositeFun:MissingWeightMatrix');
                    Residuals = nan(NCalUsed, 1);
                    PredictedValues = nan(NCalUsed, 1);
                    UnweightedResiduals = nan(NCalUsed, 1);
                    return;
                end

                % Per-source parameter mode: builds a [NCalUsed x Nparams]
                % matrix broadcast from the scalar TransParams, then
                % overwrites individual columns from the per-source
                % vectors that were supplied. Any combination of the
                % per-source args triggers the per-source path.
                UsePerSource = ~isempty(Args.PerSourceZenithAngles) || ...
                               ~isempty(Args.PerSourcePWV_cm)       || ...
                               ~isempty(Args.PerSourceTauAod500)    || ...
                               ~isempty(Args.PerSourceCenter_Ang);
                if UsePerSource
                    AllNames = Obj.namesAllFunPar();
                    PerSourceParams = repmat(TransParams(:)', NCalUsed, 1);
                    if ~isempty(Args.PerSourceZenithAngles)
                        Idx = find(strcmp(AllNames, 'ZenithAngle_deg'), 1);
                        if ~isempty(Idx)
                            PerSourceParams(:, Idx) = Args.PerSourceZenithAngles(:);
                        end
                    end
                    if ~isempty(Args.PerSourcePWV_cm)
                        Idx = find(strcmp(AllNames, 'PWV_cm'), 1);
                        if ~isempty(Idx)
                            PerSourceParams(:, Idx) = Args.PerSourcePWV_cm(:);
                        end
                    end
                    if ~isempty(Args.PerSourceTauAod500)
                        Idx = find(strcmp(AllNames, 'TauAod500'), 1);
                        if ~isempty(Idx)
                            PerSourceParams(:, Idx) = Args.PerSourceTauAod500(:);
                        end
                    end
                    if ~isempty(Args.PerSourceCenter_Ang)
                        Idx = find(strcmp(AllNames, 'Center_Ang'), 1);
                        if ~isempty(Idx)
                            PerSourceParams(:, Idx) = Args.PerSourceCenter_Ang(:);
                        end
                    end

                    % evaluateAllFunParInput returns [N_input x NCalUsed]
                    ModelOutput = Obj.evaluateAllFunParInput(InputValues, PerSourceParams);

                    % Apply Tran2D separately (evaluateWithPosition assumes single base)
                    if UsePositionCorrections
                        [FieldCorrectionMag, ~] = Obj.Tran2DObj.forward([Args.X, Args.Y]);
                        FieldCorrectionTrans = 10.^(-0.4 * FieldCorrectionMag(:));
                        ModelOutput = ModelOutput .* FieldCorrectionTrans';
                    end
                elseif UsePositionCorrections
                    % Single airmass with position corrections: [N_obs x N_input]
                    ModelOutput = Obj.evaluateWithPosition(InputValues, Args.X, Args.Y, ...
                        'TransParams', TransParams(:)');
                else
                    % Single airmass without position corrections: [N_input x 1]
                    ModelOutput = Obj.evaluateAllFunParInput(InputValues, TransParams(:)');
                end

                % Calibrator spectra [N_SpecWvl x N_obs] and wavelength grid [Angstrom]
                Spec = Args.WeightMatrix;
                SpecWvl = Args.CalibWavelength(:);

                % Use pre-computed interpolated spectra if provided, otherwise compute
                if ~isempty(Args.PrecomputedSpecFluxMatrix)
                    % Use pre-computed interpolated spectra matrix
                    SpecFluxMatrix = Args.PrecomputedSpecFluxMatrix;
                    if Args.Verbose
                        fprintf('Using pre-computed SpecFluxMatrix [%d x %d]\n', size(SpecFluxMatrix, 1), size(SpecFluxMatrix, 2));
                    end
                else
                    % Compute interpolated spectra (expensive, should be pre-computed for optimization)
                    % Calibrator spectral boundaries (e.g., Gaia XP: 3360-10200 Angstrom)
                    SpecWvlMin = min(SpecWvl);
                    SpecWvlMax = max(SpecWvl);

                    % Wavelength region masks for extrapolation
                    MaskGaia = (InputValues >= SpecWvlMin) & (InputValues <= SpecWvlMax);
                    MaskUV = (InputValues < SpecWvlMin);
                    MaskIR = (InputValues > SpecWvlMax);
                    WvlGaiaRegion = InputValues(MaskGaia);

                    % Interpolate calibrator spectra onto transmission grid (vectorized)
                    SpecFluxMatrix = zeros(Ninput, NCalUsed);
                    SpecFluxMatrix(MaskGaia, :) = interp1(SpecWvl, Spec, WvlGaiaRegion, 'linear');

                    % UV/IR extrapolation: constant boundary values
                    if any(MaskUV)
                        EdgeValuesUV = interp1(SpecWvl, Spec, SpecWvlMin, 'linear');
                        SpecFluxMatrix(MaskUV, :) = repmat(EdgeValuesUV, sum(MaskUV), 1);
                    end
                    if any(MaskIR)
                        EdgeValuesIR = interp1(SpecWvl, Spec, SpecWvlMax, 'linear');
                        SpecFluxMatrix(MaskIR, :) = repmat(EdgeValuesIR, sum(MaskIR), 1);
                    end
                end

                % Apply transmission to spectra
                % ModelOutput shapes:
                %   Per-source airmass:    [Ninput x NCalUsed]
                %   Position corrections:  [NCalUsed x Ninput]
                %   Single airmass:        [Ninput x 1]
                if ~isempty(Args.PerSourceZenithAngles)
                    if ~isequal(size(SpecFluxMatrix), size(ModelOutput))
                        fprintf(2, ['[costFun DIAG] PerSourceZenithAngles branch: shape mismatch\n', ...
                                    '  size(SpecFluxMatrix) = %s    size(ModelOutput) = %s\n', ...
                                    '  NCalUsed=%d  Ninput=%d  |X|=%d  |Y|=%d  |PSZA|=%d\n'], ...
                            mat2str(size(SpecFluxMatrix)), mat2str(size(ModelOutput)), ...
                            NCalUsed, Ninput, length(Args.X), length(Args.Y), ...
                            length(Args.PerSourceZenithAngles));
                    end
                    TransmittedSpectra = SpecFluxMatrix .* ModelOutput;   % [Ninput x NCalUsed]
                elseif UsePositionCorrections
                    if size(SpecFluxMatrix, 1) ~= size(ModelOutput, 2) || size(SpecFluxMatrix, 2) ~= size(ModelOutput, 1)
                        fprintf(2, ['[costFun DIAG] UsePositionCorrections branch: shape mismatch\n', ...
                                    '  size(SpecFluxMatrix) = %s    size(ModelOutput) = %s\n', ...
                                    '  size(ModelOutput'''') = %s\n', ...
                                    '  NCalUsed=%d  Ninput=%d  |X|=%d  |Y|=%d  |ObsVal|=%d\n'], ...
                            mat2str(size(SpecFluxMatrix)), mat2str(size(ModelOutput)), ...
                            mat2str(size(ModelOutput')), ...
                            NCalUsed, Ninput, length(Args.X), length(Args.Y), ...
                            length(ObservedValues));
                        if Obj.UseTran2D && ~isempty(Obj.Tran2DObj)
                            fprintf(2, '  Tran2DObj.ParX size = %s, first few = %s\n', ...
                                mat2str(size(Obj.Tran2DObj.ParX)), ...
                                mat2str(Obj.Tran2DObj.ParX(1:min(3, numel(Obj.Tran2DObj.ParX))), 4));
                        end
                    end
                    TransmittedSpectra = SpecFluxMatrix .* ModelOutput';  % [Ninput x NCalUsed]
                else
                    TransmittedSpectra = SpecFluxMatrix .* ModelOutput;   % [Ninput x NCalUsed] via broadcast
                end

                % Integrate: Int[Flux(Lambda) * T(Lambda) * Lambda] dLambda
                % Gaia flux is W/m^2/nm, so Lambda in nm for dimensional consistency
                LambdaNm = InputValues / 10;  % Angstrom to nm
                Integrand = TransmittedSpectra' .* LambdaNm(:)';  % [NCalUsed x Ninput]
                Avector = tools.math.integral.trapzmat(InputValues(:)', Integrand, 2);
                Avector = Avector(:);

                % Convert to photon counts. No geometric collecting area
                % (issue #1431): the Normalization parameter inside Avector
                % is the effective collecting area [m^2].
                B = H * C * 1e10;  % h*c with Angstrom-to-m conversion
                PredictedFlux = Args.ExpTime * Avector / B;

                % Magnitude errors: must be pre-computed and stored in SourceData
                % (computed once by PhotCalibTrans.propagateCalibratorMagErr before optimization)
                UseWeighting = ~isempty(Args.PrecomputedMagErr);
                if UseWeighting
                    MagErr = Args.PrecomputedMagErr(:);
                    if length(MagErr) ~= NCalUsed
                        Obj.addStatus('costFun', 'warning', ...
                            sprintf('PrecomputedMagErr length (%d) != NCalUsed (%d). Using unweighted.', ...
                            length(MagErr), NCalUsed), 'CompositeFun:MagErrMismatch');
                        if Args.Verbose
                            fprintf('Warning: PrecomputedMagErr length (%d) != NCalUsed (%d). Using unweighted.\n', ...
                                length(MagErr), NCalUsed);
                        end
                        UseWeighting = false;
                        MagErr = [];
                    end
                else
                    MagErr = [];
                end

                % Magnitude residuals: DiffMag = 2.5*log10(Pred/Obs) = Mag_obs - Mag_pred
                % Positive when model too bright in flux space
                DiffMag = 2.5 * log10(PredictedFlux ./ ObservedValues);
                DiffMag(isnan(DiffMag) | isinf(DiffMag)) = 0;

                % Apply weights if available (for lsqnonlin: r_weighted = r/sigma)
                if UseWeighting
                    Residuals = DiffMag ./ MagErr;
                else
                    Residuals = DiffMag;
                end
                UnweightedResiduals = DiffMag;
                PredictedValues = PredictedFlux;

                if Args.Verbose
                    fprintf('Transmission mode: %d wavelength points, flux range %.2e - %.2e\n', ...
                        Ninput, min(PredictedFlux), max(PredictedFlux));
                end

            elseif ~isempty(Args.WeightMatrix)
                % ============================================================
                % GENERAL WEIGHTED INTEGRATION MODE
                % ============================================================

                % Evaluate model
                if UsePositionCorrections
                    % Evaluate with position corrections: [N_obs x N_input]
                    ModelOutput = Obj.evaluateWithPosition(InputValues, Args.X, Args.Y, ...
                        'TransParams', TransParams(:)');
                    % WeightMatrix is [N_obs x N_input]
                    % Element-wise multiply then integrate
                    Integrand = ModelOutput .* Args.WeightMatrix;
                else
                    % Evaluate without position corrections: [N_input x 1]
                    ModelOutput = Obj.evaluateAllFunParInput(InputValues, TransParams(:)');
                    % WeightMatrix is [N_obs x N_input]
                    % Broadcast multiply
                    Integrand = Args.WeightMatrix .* ModelOutput';  % [N_obs x N_input]
                end

                % Integrate along specified dimension
                PredictedValues = sum(Integrand, Args.IntegrationDim);
                PredictedValues = PredictedValues(:);  % Ensure column vector

                % Calculate residuals for general weighted mode
                Residuals = PredictedValues - ObservedValues;

                if Args.Verbose
                    fprintf('Applied WeightMatrix integration (dim=%d)\n', Args.IntegrationDim);
                end

            else
                % ============================================================
                % DIRECT COMPARISON MODE
                % ============================================================

                % Evaluate model
                if UsePositionCorrections
                    % Evaluate with position corrections: [N_obs x N_input]
                    ModelOutput = Obj.evaluateWithPosition(InputValues, Args.X, Args.Y, ...
                        'TransParams', TransParams(:)');
                    % Need to reduce to [N_obs x 1] - use mean across input dimension
                    PredictedValues = mean(ModelOutput, 2);
                    if Args.Verbose
                        fprintf('Direct comparison: averaged position-dependent output\n');
                    end
                else
                    % Evaluate without position corrections: [N_input x 1]
                    ModelOutput = Obj.evaluateAllFunParInput(InputValues, TransParams(:)');
                    % Need to match with [N_obs x 1]
                    if Ninput == NCalUsed
                        PredictedValues = ModelOutput;
                    else
                        Obj.addStatus('costFun', 'error', sprintf('Direct comparison requires Ninput (%d) == NCalUsed (%d) or use WeightMatrix', Ninput, NCalUsed), 'CompositeFun:InputObsMismatch');
                        Residuals = nan(NCalUsed, 1);
                        PredictedValues = nan(NCalUsed, 1);
                        UnweightedResiduals = nan(NCalUsed, 1);
                        return;
                    end
                end

                % Calculate residuals for direct mode
                Residuals = PredictedValues - ObservedValues;
            end

            % ====================================================================
            % STEP 3: CALCULATE COST
            % ====================================================================

            switch lower(Args.CostType)
                case 'sse'
                    Cost = sum(Residuals.^2);
                case 'mae'
                    Cost = mean(abs(Residuals));
                case 'rmse'
                    Cost = sqrt(mean(Residuals.^2));
                otherwise
                    Obj.addStatus('costFun', 'error', sprintf('Unknown CostType: %s', Args.CostType), 'CompositeFun:UnknownCostType');
                    % Cost already initialized to Inf, Residuals already set
                    return;
            end

            % Set default UnweightedResiduals and MagErr for non-TransmissionMode paths
            if ~exist('UnweightedResiduals', 'var')
                UnweightedResiduals = Residuals;
            end
            if ~exist('MagErr', 'var')
                MagErr = [];
            end

            if Args.Verbose
                fprintf('Residuals: mean=%.4e, std=%.4e\n', mean(UnweightedResiduals), std(UnweightedResiduals));
                fprintf('Cost (%s): %.4e\n', Args.CostType, Cost);
                fprintf('=== COMPOSITEFUN COST FUNCTION COMPLETE ===\n\n');
            end
        end

        function [Obj, FitResult] = fitPar(Obj, InputValues, ObservedValues, Args)
            % General parameter fitting for CompositeFun with optional Tran2D and sigma clipping.
            % Fits free parameters by minimizing residuals between model predictions and observations.
            % Supports alternating optimization between base function parameters (nonlinear via
            % lsqNonLinWithFixed) and position parameters (linear via Tran2D.fitDesignMatrix).
            %
            % Input  : - Obj - CompositeFun object (modified in place)
            %          - InputValues - Independent variable grid where the CompositeFun is evaluated (e.g., wavelength grid)
            %                   Vector [N_input x 1]
            %          - ObservedValues - Observed values to be compared to
            %          the model [N_obs x 1] (e.g. observed flux)
            %          * ...,key,val,...
            %            'CostArgs' - Cell array with additional arguments to pass to Obj.costFun (key-value pairs)
            %                   Default is {}.
            %            'X' - Source X coordinates [N_obs x 1] for Tran2D corrections
            %                   Required if UseTran2D is true. Default is [].
            %            'Y' - Source Y coordinates [N_obs x 1] for Tran2D corrections
            %                   Required if UseTran2D is true. Default is [].
            %            'FitTransmission' - Fit base function parameters (nonlinear)
            %                   Default is true.
            %            'FitPosition' - Fit Tran2D position parameters (linear)
            %                   Only used if UseTran2D is true. Default is true.
            %            'FreeParamIndices' - Indices of parameters to fit
            %                   If empty, fits all parameters with FitPar=true.
            %                   Default is [].
            %            'SigmaClip' - Enable sigma clipping outlier rejection
            %                   Default is false.
            %            'SigmaThresh' - Threshold for sigma clipping [sigma units]
            %                   Default is 3.0.
            %            'SigmaIter' - Maximum sigma clipping iterations
            %                   Default is 5.
            %            'SigmaClipMethod' - Sigma clipping method:
            %                   'median' - Astropy-style iterative clipping on abs(residuals)
            %                              using median center and std scale (default)
            %                   'weighted' - Threshold on error-normalized residuals |r/σ| > N
            %            'MinCalibrators' - Minimum calibrators to keep during clipping.
            %                   If clipping would leave fewer, clipping stops. Default is 0 (no limit).
            %            'OptimOptions' - Options structure for lsqnonlin
            %                   Passed via tools.math.fit.lsqNonLinWithFixed wrapper.
            %                   Default is optimoptions('lsqnonlin', 'Display', 'off').
            %            'OptimizationSequence' - Multi-stage optimization sequence (struct array)
            %                   If provided, enables multi-stage sequence of optimization, describing which parameters are optimized at the current step.
            %                   When provided, it is stored in Obj.OptSeq for future use. If not provided, uses stored Obj.OptSeq if available.
            %                   Description of each stage is a struct with:
            %                   .StageName - Name of the stage
            %                   .FreeParams - Struct array with .Function and .Parameter fields
            %                                Empty [] for field correction stage (linear fit)
            %                   .SigmaClip - Enable sigma clipping for this stage
            %                   .SigmaThresh - Threshold for sigma clipping [sigma units]
            %                   .SigmaIter - Number of sigma clipping iterations
            %                   .SigmaClipMethod - Clipping method (optional, defaults to Args.SigmaClipMethod)
            %                   .MinCalibrators - Min calibrators to keep (optional, defaults to Args.MinCalibrators)
            %                   .Description - Description of the stage
            %                   Default is [] (single-stage mode if Obj.OptSeq is also empty).
            %            'ValInp' - Boolean flag for validation of inputs and setup. Default is true.
            %            'Tran2DPerturbStd' - Std-dev for one-shot N(0,std) randn-seeding of
            %                   Tran2D ParX before stage 1; 0 disables. Forwarded to
            %                   fitMultiStage's NONLIN_FC handler (where it seeds the LM
            %                   initial guess for the 10 FC coeffs at stage 4 entry only).
            %                   Default is 0.
            %            'Tran2DRngSeed' - rng seed for the Tran2DPerturbStd seeding (mirrors
            %                   Simone's np.random.seed(6)). Default is 6.
            %            'CollectCalibTrajectory' - Opt-in: record one per-iter snapshot in
            %                   the sigma-clipping loop. In single-stage mode each snapshot
            %                   is appended to FitResult.IterSnapshots; in multi-stage mode
            %                   each stage's snapshots are attached to FitResult(IStage).
            %                   IterSnapshots after fitMultiStage translates the per-snap
            %                   arrays from stage-entry local frame to fitMultiStage's
            %                   global frame and stamps StageIndex, StageName, OuterIter.
            %                   Each snapshot carries IterIndex (1-based inner iter),
            %                   plus four FULL-LENGTH arrays (length NCalUsedInitial in
            %                   single-stage; length NCalUsedInitial of the outer
            %                   fitMultiStage call after translation):
            %                       KeepMask      - true iff currently in survivor set
            %                       Residuals     - this iter's residual for survivors,
            %                                       LAST-KNOWN residual for calibrators
            %                                       discarded earlier in this stage (the
            %                                       residual at the moment of discard),
            %                                       NaN for calibrators clipped before
            %                                       this stage started (multi-stage only).
            %                       PredictedFlux - same three-way semantics
            %                       MagErr        - same three-way semantics
            %                   Plus scalar fields NumClipped (this iter's new outliers),
            %                   NumRemaining (= sum(KeepMask)), RMS. PhotCalibTrans.
            %                   calibrate assembles the per-snap full-row SourceData
            %                   catalog from these snapshots. Default is false
            %                   (accumulator stays empty, zero overhead).
            %            'Verbose' - Enable verbose output. Default is false.
            % Output : - Obj - Updated CompositeFun object with fitted parameters
            %                   Also sets Obj.Chi2 and Obj.DOF from the final fit.
            %          - FitResult - Structure with fields:
            %                   Single-stage mode:
            %                     .Cost - Final cost value
            %                     .RMS - RMS of residuals
            %                     .Residuals - Final residuals [N_obs x 1]
            %                     .WeightedResiduals - Weighted residuals (r/σ)
            %                     .NCalUsed - Number of observations after clipping
            %                     .NumClipped - Number of clipped outliers
            %                     .KeepMask - Logical mask of surviving observations
            %                     .ConvergedSigmaClip - True if sigma clipping converged
            %                     .Chi2 - Chi-squared value
            %                     .DOF - Degrees of freedom
            %                     .MagErr - Magnitude errors
            %                     .PredictedFlux - Model-predicted flux values
            %                     .IterSnapshots - struct array of per-inner-iter
            %                                 snapshots (empty unless
            %                                 CollectCalibTrajectory=true). Each:
            %                                 .IterIndex .KeepMask .Residuals
            %                                 .PredictedFlux .MagErr .NumClipped
            %                                 .NumRemaining .RMS.
            %                   Multi-stage mode: Array of structs with per-stage results
            %                     FitResult(i).StageName, .Method, .Cost, .RMS, .Residuals,
            %                     .NCalUsed, .NumClipped, .IsFieldCorrection, .Chi2, .DOF,
            %                     .MagErr, .PredictedFlux, .IterSnapshots
            %                     The IterSnapshots field is empty unless
            %                     CollectCalibTrajectory=true; when populated, each snap
            %                     also carries .StageIndex, .StageName, .OuterIter (with
            %                     KeepMask in the global NCalUsedInitial frame).
            % Author : D. Kovaleva (Dec 2025)
            % Example: % Example 1: Simple single-stage fit
            %          Model = tools.math.fun.CompositeFun.model(FunList);
            %          [Model, FitResult] = Model.fitPar(Lambda, ObsFlux, ...
            %              'FitTransmission', true, 'FitPosition', false);
            %
            %          % Example 2: Single-stage with position and sigma clipping
            %          Model = tools.math.fun.CompositeFun.model(FunList, 'UseTran2D', true);
            %          [Model, FitResult] = Model.fitPar(Lambda, ObsFlux, ...
            %              'X', X, 'Y', Y, 'SigmaClip', true, 'SigmaThresh', 3.0);
            %
            %          % Example 3: Multi-stage optimization sequence
            %          % Define 2-stage optimization: (1) fit aerosol, (2) fit position
            %          OptSeq(1).StageName = 'AerosolOpt';
            %          OptSeq(1).FreeParams(1).Function = 'Aerosol';
            %          OptSeq(1).FreeParams(1).Parameter = 'TauAod500';
            %          OptSeq(1).SigmaClip = true;
            %          OptSeq(1).SigmaThresh = 3.0;
            %          OptSeq(1).SigmaIter = 3;
            %          OptSeq(1).Description = 'Optimize aerosol optical depth';
            %          OptSeq(2).StageName = 'FieldCorr';
            %          OptSeq(2).FreeParams = [];  % Empty for field correction stage
            %          OptSeq(2).SigmaClip = true;
            %          OptSeq(2).SigmaThresh = 2.0;
            %          OptSeq(2).SigmaIter = 2;
            %          OptSeq(2).Description = 'Position-dependent field correction';
            %          % Build model with Tran2D
            %          Model = tools.math.fun.CompositeFun.model(FunList, 'UseTran2D', true);
            %          CostArgs = {'WeightMatrix', CalibSpec, 'TransmissionMode', true, ...
            %                      'CalibWavelength', SpecWvl, 'ExpTime', 20};
            %          [Model, FitResult] = Model.fitPar(Lambda, ObsFlux, ...
            %              'CostArgs', CostArgs, 'X', X, 'Y', Y, ...
            %              'OptimizationSequence', OptSeq, 'Verbose', true);
            %          % FitResult is an array: FitResult(1) for Stage 1, FitResult(2) for Stage 2
            %          fprintf('Stage 1 RMS: %.4f mag\n', FitResult(1).RMS);
            %          fprintf('Stage 2 RMS: %.4f mag\n', FitResult(2).RMS);
            %
            %          % Example 4: Per-inner-iter calibrator trajectory
            %          [Model, FitResult] = Model.fitPar(Lambda, ObsFlux, ...
            %              'CostArgs', CostArgs, 'X', X, 'Y', Y, ...
            %              'OptimizationSequence', OptSeq, ...
            %              'CollectCalibTrajectory', true);
            %          % Multi-stage: FitResult(IStage).IterSnapshots is a
            %          % struct array of snapshots from that stage; each snap
            %          % has StageIndex/StageName/IterIndex/OuterIter and a
            %          % KeepMask in the original NCalUsedInitial frame.
            %          for IS = 1:numel(FitResult)
            %              Snaps = FitResult(IS).IterSnapshots;
            %              fprintf('Stage %d: %d inner-iter snapshots\n', IS, numel(Snaps));
            %          end

            arguments
                Obj
                InputValues
                ObservedValues
                Args.CostArgs cell = {}
                Args.X = []
                Args.Y = []
                Args.FitTransmission logical = true
                Args.FitPosition logical = true
                Args.FreeParamIndices = []
                Args.SigmaClip logical = false
                Args.SigmaThresh = 3.0
                Args.SigmaIter = 5
                Args.SigmaClipMethod = 'median'  % 'median' (astropy-style) or 'weighted' (|r/σ| > N)
                % Scale estimator for the 'median' clipping method:
                %   'mad_std' - 1.4826 * MAD (robust; default for back-compat)
                %   'std'     - sample standard deviation (matches astropy
                %               sigma_clip default; used by LAST_NormLin's
                %               field-correction stage to match Simone).
                Args.SigmaStdFunc = 'mad_std'
                Args.MinCalibrators = 30  % Minimum calibrators to keep (0 = no limit)
                % Estimator for the analytical Norm (pure scale) solve:
                %   'wmean'  - weighted mean of the base residuals (least
                %              squares; the historical behaviour)
                %   'median' - unweighted median, robust to a bad calibrator
                %              and needing no clipping; optional in the
                %              Norm-only fallback (FallbackNormEstimator of
                %              PhotCalibTrans.calibrate).
                Args.NormEstimator char {mustBeMember(Args.NormEstimator, {'wmean','median'})} = 'wmean'
                Args.OptimOptions = []
                Args.OptimizationSequence = []  % Multi-stage optimization sequence
                % Outer clip-and-refit loop (multi-stage only). When enabled, the
                % stage loop is run repeatedly; after each pass a single sigma
                % clip is applied to the fit residuals using the chosen scale,
                % outliers are removed, and the stages are re-run on the survivors.
                Args.OuterSigmaClip logical = false   % opt-in; default off
                Args.OuterSigmaThresh = 3.0
                Args.OuterStdFunc = 'mad_std'         % 'mad_std' (robust) | 'std'
                Args.OuterMaxIter = 5
                Args.OuterMinNewClipped = 1           % stop when fewer new outliers in an iter
                % Per-outer-iter weighting toggle. When non-empty, must be a
                % logical vector with length = OuterMaxIter; each entry decides
                % whether the corresponding outer iteration runs with the per-
                % source PrecomputedMagErr weights (true) or with uniform
                % weights (false). Forwarded verbatim to fitMultiStage.
                % Empty (default) preserves status quo (every iter weighted
                % when PrecomputedMagErr is supplied).
                Args.WeightedOuterIters = []
                Args.ValInp logical = true
                Args.Verbose logical = false
                % Pass per-parameter magnitudes to lsqnonlin via the
                % 'TypicalX' option so finite-difference step sizes and
                % stopping tolerances scale to each parameter's natural
                % magnitude. Useful for the LAST OptSeq because free
                % parameters span ~5 orders of magnitude in units
                % (Norm~1, Tran2D~0.01, Pressure~965). Default false
                % preserves status-quo behaviour.
                Args.UseTypicalX logical = false
                % Forwarded to fitMultiStage's NONLIN_FC handler so it
                % can seed the LM initial guess for the 10 FC coefs at
                % stage 4 entry only. Ignored in single-stage mode and
                % when no NONLIN_FC stage is in the OptSeq.
                Args.Tran2DPerturbStd (1,1) double = 0
                Args.Tran2DRngSeed    (1,1) double = 6
                % Opt-in: record one snapshot per inner sigma-clip iteration
                % across every stage. Snapshots are attached to
                % FitResult.IterSnapshots (single-stage) or
                % FitResult(IStage).IterSnapshots (multi-stage). Each snap
                % carries KeepMask (in fitPar's local frame), Residuals/
                % PredictedFlux/MagErr (length sum(KeepMask)), and per-iter
                % counts. PhotCalibTrans.calibrate translates KeepMask back
                % to the original SourceData row order and assembles a full
                % AstroCatalog snapshot per iteration.
                Args.CollectCalibTrajectory logical = false
            end

            % Initialize FitResult with failure values for early return on validation error
            FitResult = struct();
            FitResult.Cost = Inf;
            FitResult.RMS = NaN;
            FitResult.Residuals = [];
            FitResult.WeightedResiduals = [];
            FitResult.NCalUsed = 0;
            FitResult.NumClipped = 0;
            FitResult.KeepMask = [];
            FitResult.ConvergedSigmaClip = false;
            FitResult.Chi2 = NaN;
            FitResult.DOF = NaN;
            FitResult.MagErr = [];
            FitResult.PredictedFlux = [];

            % ====================================================================
            % STEP 0: MULTI-STAGE OPTIMIZATION (if OptimizationSequence provided)
            % ====================================================================

            % Use provided OptimizationSequence or fall back to stored Obj.OptSeq
            if ~isempty(Args.OptimizationSequence)
                % Only store if it's a multi-stage sequence (external call)
                % Don't overwrite during recursive single-stage calls from fitMultiStage
                if length(Args.OptimizationSequence) > 1
                    Obj.OptSeq = Args.OptimizationSequence;  % Store for future reference
                end
            elseif isempty(Args.OptimizationSequence) && ~isempty(Obj.OptSeq)
                Args.OptimizationSequence = Obj.OptSeq;  % Use stored sequence
            end

            % Call fitMultiStage for either shape of OptSeq:
            %   * Legacy stage-array: numel(OptSeq) > 1
            %   * Recipe: scalar struct with .Stages (numel==1 as MATLAB
            %     struct, so the old length()>1 gate silently skipped it).
            OptSeq_    = Args.OptimizationSequence;
            IsRecipe_  = ~isempty(OptSeq_) && isscalar(OptSeq_) && ...
                         isstruct(OptSeq_) && isfield(OptSeq_, 'Stages');
            IsLegacyN_ = ~isempty(OptSeq_) && length(OptSeq_) > 1;
            if IsRecipe_ || IsLegacyN_
                [Obj, FitResult] = fitMultiStage(Obj, InputValues, ObservedValues, Args);
                return;
            end

            % ====================================================================
            % STEP 1: VALIDATE INPUTS AND SETUP (Single-stage mode)
            % ====================================================================

            % Ensure column vectors
            InputValues = InputValues(:);
            ObservedValues = ObservedValues(:);

            NCalUsedInitial = length(ObservedValues);

            if Args.ValInp
                if Obj.UseTran2D && Args.FitPosition
                    if isempty(Args.X) || isempty(Args.Y)
                        Obj.addStatus('fitPar', 'error', 'X and Y coordinates required when fitting position parameters', 'CompositeFun:MissingCoordinates');
                        FitResult.KeepMask = false(NCalUsedInitial, 1);
                        return;
                    end
                    if length(Args.X) ~= NCalUsedInitial || length(Args.Y) ~= NCalUsedInitial
                        Obj.addStatus('fitPar', 'error', sprintf('X, Y size must match number of observations (%d)', NCalUsedInitial), 'CompositeFun:CoordinateSizeMismatch');
                        FitResult.KeepMask = false(NCalUsedInitial, 1);
                        return;
                    end
                end

                % Check for non-zero Tran2D parameters that might cause issues
                if Obj.UseTran2D && ~isempty(Obj.Tran2DObj)
                    MaxParX = max(abs(Obj.Tran2DObj.ParX));
                    if MaxParX > 100
                        Obj.addStatus('fitPar', 'warning', ...
                            sprintf('Tran2D ParX contains large values (max abs: %.2e). Consider calling Model.resetTran2DParams() before fitting.', MaxParX), ...
                            'CompositeFun:fitPar:LargeTran2DParams');
                        if Args.Verbose
                            fprintf('Warning: Tran2D ParX contains large values (max abs: %.2e).\n', MaxParX);
                            fprintf('  Current ParX: '); disp(Obj.Tran2DObj.ParX);
                        end
                    end
                end
            end

            % Setup optimization options for nonlinear solver.
            % Tolerances match scipy.optimize.leastsq defaults (ftol=xtol=1.49e-8)
            % for Simone-pipeline parity; MATLAB defaults of 1e-6 on Step/Optimality
            % halt in the flat Norm-Center valley and produce image-dependent Center scatter.
            if isempty(Args.OptimOptions)
                if Args.Verbose
                    DisplayOpt = 'iter';
                else
                    DisplayOpt = 'off';
                end
                OptimOpts = optimoptions('lsqnonlin', 'Display', DisplayOpt, ...
                    'MaxIterations', 1000, ...
                    'FunctionTolerance',   1.49e-8, ...
                    'StepTolerance',       1.49e-8, ...
                    'OptimalityTolerance', 1e-10);
            else
                OptimOpts = Args.OptimOptions;
            end

            if Args.Verbose
                fprintf('=== COMPOSITEFUN PARAMETER FITTING ===\n');
                fprintf('Initial observations: %d\n', NCalUsedInitial);
                fprintf('Fit transmission parameters: %d\n', Args.FitTransmission);
                fprintf('Fit position parameters: %d\n', Args.FitPosition && Obj.UseTran2D);
                fprintf('Sigma clipping: %d (thresh=%.1f, max_iter=%d)\n\n', ...
                        Args.SigmaClip, Args.SigmaThresh, Args.SigmaIter);
            end

            % ====================================================================
            % STEP 2: DETERMINE FREE PARAMETERS
            % ====================================================================

            if Args.FitTransmission
                if isempty(Args.FreeParamIndices)
                    % Honour Args.OptimizationSequence.FreeParams when the
                    % caller supplied a single-stage OptSeq. Mirrors what
                    % fitMultiStage does for the general nonlinear stage
                    % (reset all FitPar to false, then set true only for
                    % the {Function, Parameter} pairs the stage lists).
                    % Without this, single-stage OptSeqs would fall
                    % through to the "no FitPar set -> fit ALL" fallback
                    % below, effectively unconstraining PWV/AOD/Tran2D
                    % even when the stage FreeParams listed just Norm+Center.
                    if ~isempty(Args.OptimizationSequence) && ...
                            isscalar(Args.OptimizationSequence) && ...
                            isstruct(Args.OptimizationSequence) && ...
                            isfield(Args.OptimizationSequence, 'FreeParams') && ...
                            isstruct(Args.OptimizationSequence.FreeParams)
                        AllFunParTmp = Obj.getAllFunPar();
                        AllFunParTmp.FitPar(:) = false;
                        FP = Args.OptimizationSequence.FreeParams;
                        for Ifp = 1:numel(FP)
                            ParName = FP(Ifp).Parameter;
                            IdxFP   = find(strcmp(AllFunParTmp.Name, ParName), 1);
                            if isempty(IdxFP)
                                Obj.addStatus('fitPar', 'error', sprintf( ...
                                    'Parameter "%s" (function "%s") not found in model', ...
                                    ParName, FP(Ifp).Function), ...
                                    'CompositeFun:fitPar:ParameterNotFound');
                            else
                                AllFunParTmp.FitPar(IdxFP) = true;
                            end
                        end
                        Obj.setAllFunPar(AllFunParTmp);
                        % Mirror fitMultiStage's general-nonlinear stage:
                        % when the OptSeq lists transmission FreeParams,
                        % Tran2D coefficients are held fixed for this fit.
                        % Without this, fitPar's Args.FitPosition=true
                        % default would still fit ParX/ParY silently.
                        Args.FitPosition = false;
                    end
                    % Use FitPar flags from model
                    AllFunPar = Obj.getAllFunPar();
                    FreeParamIndices = find(AllFunPar.FitPar);
                    if isempty(FreeParamIndices)
                        Obj.addStatus('fitPar', 'warning', ...
                            'No parameters marked with FitPar=true, fitting all parameters', ...
                            'CompositeFun:fitPar:NoFitPar');
                        if Args.Verbose
                            fprintf('Warning: No parameters marked with FitPar=true, fitting all parameters\n');
                        end
                        FreeParamIndices = 1:length(AllFunPar.Val);
                    end
                else
                    FreeParamIndices = Args.FreeParamIndices;
                end

                if Args.Verbose
                    fprintf('Free parameters: %d\n', length(FreeParamIndices));
                end
            else
                FreeParamIndices = [];
            end

            % ====================================================================
            % STEP 3: SIGMA CLIPPING LOOP
            % ====================================================================

            CurrentObs = ObservedValues;
            CurrentX = Args.X;
            CurrentY = Args.Y;

            % Initialize KeepMask to track which original observations survive clipping
            NCalUsedInitial = length(ObservedValues);
            KeepMask = true(NCalUsedInitial, 1);
            CurrentIndices = (1:NCalUsedInitial)';  % Maps current obs to original indices

            % Loop structure: initial fit, then [clip → refit] × SigmaIter
            % Matches Python fit_transmission: 1 initial fit + N clip-refit cycles
            NumIterations = 1 + Args.SigmaClip * Args.SigmaIter;
            ConvergedSigmaClip = false;
            % Set when a clipping step was stopped or skipped because it would have
            % taken the calibrator pool below MinCalibrators. Reported on FitResult so
            % the caller can fall back to a reduced model (issue #1381); CompositeFun
            % itself does not decide what to do about it.
            BelowMinCalib = false;

            % Per-iter snapshot accumulator (opt-in). Records the survivor
            % set + the rolling-update residuals after each clip+refit pass.
            % KeepMask, Residuals, PredictedFlux, MagErr are ALL length
            % NCalUsedInitial. Discarded calibrators carry their LAST-KNOWN
            % residual (the one they had at the iter before being clipped),
            % which is the natural "residual at discard" diagnostic.
            % Caller (fitMultiStage) translates the local frame to the global
            % SourceData frame when assembling per-snap catalogs.
            IterSnapshots = repmat(struct( ...
                'StageIndex', 1, 'StageName', '', 'OuterIter', 1, ...
                'IterIndex', 0, 'KeepMask', [], 'Residuals', [], ...
                'PredictedFlux', [], 'MagErr', [], 'NumClipped', 0, ...
                'NumRemaining', 0, 'RMS', NaN, 'Scatter', NaN, ...
                'RobustStd', NaN), 1, 0);
            PrevNumClipped = 0;  % cumulative # clipped at start of each iter

            % Rolling buffers (length NCalUsedInitial). Each entry holds
            % the latest residual/predicted-flux/MagErr that calibrator i
            % had while it was still in the survivor set. Updated by
            % scatter at CurrentIndices after each costFun call; once a
            % calibrator is clipped, its slot is never overwritten again
            % within this fitPar call.
            if Args.CollectCalibTrajectory
                AllResid    = nan(NCalUsedInitial, 1);
                AllPredFlux = nan(NCalUsedInitial, 1);
                AllMagErr   = nan(NCalUsedInitial, 1);

                % Pre-fit snapshot (IterIndex=0). Residuals evaluated with
                % the model's CURRENT parameter values - i.e. the state on
                % entry to fitPar, before any optimisation runs. Useful as
                % a baseline for RMS/residual reduction diagnostics.
                if ~isempty(CurrentX)
                    [~, ~, InitPredFlux, InitResid, InitMagErr] = Obj.costFun( ...
                        InputValues, CurrentObs, Args.CostArgs{:}, ...
                        'X', CurrentX, 'Y', CurrentY);
                else
                    [~, ~, InitPredFlux, InitResid, InitMagErr] = Obj.costFun( ...
                        InputValues, CurrentObs, Args.CostArgs{:});
                end
                AllResid(CurrentIndices)    = InitResid(:);
                AllPredFlux(CurrentIndices) = InitPredFlux(:);
                if ~isempty(InitMagErr)
                    AllMagErr(CurrentIndices) = InitMagErr(:);
                end
                SnapStageName0 = '';
                if ~isempty(Args.OptimizationSequence) && ...
                        isscalar(Args.OptimizationSequence) && ...
                        isstruct(Args.OptimizationSequence) && ...
                        isfield(Args.OptimizationSequence, 'StageName')
                    SnapStageName0 = Args.OptimizationSequence.StageName;
                end
                Snap0 = struct( ...
                    'StageIndex',    1, ...
                    'StageName',     SnapStageName0, ...
                    'OuterIter',     1, ...
                    'IterIndex',     0, ...
                    'KeepMask',      KeepMask, ...
                    'Residuals',     AllResid, ...
                    'PredictedFlux', AllPredFlux, ...
                    'MagErr',        AllMagErr, ...
                    'NumClipped',    0, ...
                    'NumRemaining',  sum(KeepMask), ...
                    'RMS',           sqrt(mean(InitResid.^2)), ...
                    'Scatter',       std(InitResid), ...
                    'RobustStd',     1.4826 * median(abs(InitResid - median(InitResid))));
                IterSnapshots(end+1) = Snap0;   %#ok<AGROW>
            end

            for Iter = 1:NumIterations
                if ~ConvergedSigmaClip

                    % =============================================================
                    % SIGMA CLIPPING (skip first iteration — no residuals yet)
                    % =============================================================

                    if Args.SigmaClip && Iter > 1
                        % Skip clipping if already below MinCalibrators
                        if atOrBelowCalibFloor(length(CurrentObs), Args.MinCalibrators)
                            ConvergedSigmaClip = true;
                            BelowMinCalib      = true;
                            if Args.Verbose
                                fprintf('--- Sigma clipping skipped: %d calibrators <= %d minimum ---\n', ...
                                    length(CurrentObs), Args.MinCalibrators);
                            end
                        end
                    end

                    if Args.SigmaClip && Iter > 1 && ~ConvergedSigmaClip
                        if Args.Verbose
                            fprintf('--- Sigma clipping iteration %d/%d ---\n', Iter-1, Args.SigmaIter);
                        end

                        % Sigma clipping via helper function
                        [OutlierMask, ClipInfo] = tools.math.stat.sigmaClip(...
                            UnweightedResiduals, Args.SigmaThresh, ...
                            'Method', Args.SigmaClipMethod, ...
                            'StdFunc', Args.SigmaStdFunc, ...
                            'Errors', MagErr);

                        if ~ClipInfo.Success
                            ConvergedSigmaClip = true;
                            Obj.addStatus('fitPar', 'warning', ...
                                sprintf('Sigma clipping failed: %s', ClipInfo.ErrorMsg), ...
                                'CompositeFun:SigmaClipFailed');
                            if Args.Verbose
                                fprintf('Sigma clipping failed: %s; skipping\n', ClipInfo.ErrorMsg);
                            end
                        end
                    end

                    if Args.SigmaClip && Iter > 1 && ~ConvergedSigmaClip && ClipInfo.Success
                        NumOutliers = ClipInfo.NumOutliers;

                        if Args.Verbose
                            fprintf('Sigma clipping (%s): threshold=%.1f, outliers=%d\n', ...
                                Args.SigmaClipMethod, Args.SigmaThresh, NumOutliers);
                        end

                        % MinCalibrators safeguard: stop clipping if too few would remain
                        NRemaining = sum(~OutlierMask);
                        SafeguardTriggered = NumOutliers > 0 && ...
                            belowCalibFloor(NRemaining, Args.MinCalibrators);

                        if SafeguardTriggered
                            ConvergedSigmaClip = true;
                            BelowMinCalib      = true;
                            if Args.Verbose
                                fprintf('Sigma clipping stopped: would leave %d < %d calibrators\n', ...
                                    NRemaining, Args.MinCalibrators);
                            end
                        elseif NumOutliers == 0
                            ConvergedSigmaClip = true;
                            if Args.Verbose
                                fprintf('Sigma clipping converged (no outliers)\n');
                            end
                        else
                            % Remove outliers
                            IterKeepMask = ~OutlierMask;

                            % Update global KeepMask at original indices
                            KeepMask(CurrentIndices(OutlierMask)) = false;
                            CurrentIndices = CurrentIndices(IterKeepMask);

                            CurrentObs = CurrentObs(IterKeepMask);
                            if ~isempty(CurrentX)
                                CurrentX = CurrentX(IterKeepMask);
                                CurrentY = CurrentY(IterKeepMask);
                            end

                            % Subset CostArgs arrays for remaining observations
                            Idx = find(strcmp(Args.CostArgs(1:2:end), 'WeightMatrix'));
                            if ~isempty(Idx)
                                Args.CostArgs{2*Idx} = Args.CostArgs{2*Idx}(:, IterKeepMask);
                            end
                            Idx = find(strcmp(Args.CostArgs(1:2:end), 'PrecomputedMagErr'));
                            if ~isempty(Idx) && ~isempty(Args.CostArgs{2*Idx})
                                Args.CostArgs{2*Idx} = Args.CostArgs{2*Idx}(IterKeepMask);
                            end
                            Idx = find(strcmp(Args.CostArgs(1:2:end), 'PrecomputedSpecFluxMatrix'));
                            if ~isempty(Idx) && ~isempty(Args.CostArgs{2*Idx})
                                Args.CostArgs{2*Idx} = Args.CostArgs{2*Idx}(:, IterKeepMask);
                            end
                            Args.CostArgs = slicePerSourceAtm(Args.CostArgs, IterKeepMask);

                            if Args.Verbose
                                fprintf('Removed %d outliers, %d observations remaining\n', ...
                                        NumOutliers, length(CurrentObs));
                            end
                        end
                    end

                    % =============================================================
                    % FIT PARAMETERS AND COMPUTE RESIDUALS
                    % (skip if sigma clipping just converged — previous residuals valid)
                    % =============================================================

                    if ~ConvergedSigmaClip

                        % FIT TRANSMISSION PARAMETERS (if requested)
                        if Args.FitTransmission && ~isempty(FreeParamIndices)
                            if Args.Verbose
                                fprintf('Fitting transmission parameters (nonlinear)...\n');
                            end

                            AllFunPar = Obj.getAllFunPar();
                            CurrentTransParams = AllFunPar.Val;

                            FitMask = false(size(CurrentTransParams));
                            FitMask(FreeParamIndices) = true;

                            if ~isempty(CurrentX)
                                ModelFun = @(X_dummy, P) Obj.costFun(InputValues, CurrentObs, ...
                                    Args.CostArgs{:}, 'TransParams', P, 'X', CurrentX, 'Y', CurrentY);
                            else
                                ModelFun = @(X_dummy, P) Obj.costFun(InputValues, CurrentObs, ...
                                    Args.CostArgs{:}, 'TransParams', P);
                            end

                            NumCurrent = length(CurrentObs);
                            X_dummy = (1:NumCurrent)';
                            Y_target = zeros(NumCurrent, 1);
                            Sigma_weights = ones(NumCurrent, 1);

                            % Optional per-parameter TypicalX hint. Magnitudes
                            % come from each parameter's default value
                            % (AllFunPar.Val at fit start, i.e. the values
                            % set by addFun's 'Par' option for that
                            % function). For parameters whose default is
                            % zero (e.g. Tran2D coefficients) we use 1 as a
                            % safety floor because lsqnonlin requires
                            % TypicalX > 0. Sized to the FREE-parameter
                            % subset (lsqNonLinWithFixed slices Lb/Ub by
                            % FitMask before calling lsqnonlin).
                            OptsLocal = OptimOpts;
                            if Args.UseTypicalX
                                Mag = abs(CurrentTransParams);
                                Mag(Mag == 0 | ~isfinite(Mag)) = 1;
                                TypX = Mag(FitMask);
                                if ~isempty(TypX)
                                    OptsLocal = optimoptions(OptimOpts, 'TypicalX', TypX);
                                end
                            end

                            [OptTransParams, ~, MinimizerInfo] = tools.math.fit.lsqNonLinWithFixed(...
                                X_dummy, Y_target, Sigma_weights, ModelFun, ...
                                'InitPar', CurrentTransParams, ...
                                'FitPar', FitMask, ...
                                'Lb', AllFunPar.Min, ...
                                'Ub', AllFunPar.Max, ...
                                'Opts', OptsLocal);

                            AllFunPar.Val = OptTransParams;
                            Obj.setAllFunPar(AllFunPar);
                        end

                        % FIT POSITION PARAMETERS (if requested and Tran2D enabled)
                        if Args.FitPosition && Obj.UseTran2D
                            if Args.Verbose
                                fprintf('Fitting position parameters (linear)...\n');
                            end

                            Obj.Tran2DObj.ParX = zeros(1, length(Obj.Tran2DObj.ParX));

                            if ~isempty(CurrentX)
                                [~, ~, ~, BaseResiduals, BaseMagErr] = Obj.costFun(InputValues, CurrentObs, ...
                                    Args.CostArgs{:}, 'X', CurrentX, 'Y', CurrentY);
                            else
                                [~, ~, ~, BaseResiduals, BaseMagErr] = Obj.costFun(InputValues, CurrentObs, Args.CostArgs{:});
                            end

                            if ~isempty(BaseMagErr) && all(BaseMagErr > 0)
                                [~, Obj] = Obj.fitPositionPolynomial(CurrentX, CurrentY, BaseResiduals, ...
                                    'Method', 'lscov', 'ErrMag', BaseMagErr, 'Verbose', false);
                            else
                                Obj.addStatus('fitPar', 'warning', ...
                                    'MagErr unavailable or invalid, using unweighted position polynomial fit.', ...
                                    'CompositeFun:UnweightedPositionFit');
                                if Args.Verbose
                                    fprintf('Warning: MagErr unavailable or invalid, using unweighted position polynomial fit.\n');
                                end
                                [~, Obj] = Obj.fitPositionPolynomial(CurrentX, CurrentY, BaseResiduals, ...
                                    'Verbose', false);
                            end
                        end

                        % CALCULATE RESIDUALS with all fitted parameters
                        if ~isempty(CurrentX)
                            [WeightedResiduals, Cost, PredictedFlux, UnweightedResiduals, MagErr] = Obj.costFun(InputValues, CurrentObs, ...
                                Args.CostArgs{:}, 'X', CurrentX, 'Y', CurrentY);
                        else
                            [WeightedResiduals, Cost, PredictedFlux, UnweightedResiduals, MagErr] = Obj.costFun(InputValues, CurrentObs, Args.CostArgs{:});
                        end

                        StageRMS = sqrt(mean(UnweightedResiduals.^2));

                        if Args.Verbose
                            fprintf('Current RMS: %.4f, NCalUsed: %d\n', StageRMS, length(UnweightedResiduals));
                        end

                        % Per-iter snapshot (opt-in). Refresh rolling
                        % buffers at the current survivor indices BEFORE
                        % snapshotting so each snap holds last-known
                        % residual for every calibrator that ever entered
                        % the fit (current survivors get this iter's
                        % residual; just-discarded carry their pre-clip
                        % residual untouched).
                        if Args.CollectCalibTrajectory
                            AllResid(CurrentIndices)    = UnweightedResiduals(:);
                            AllPredFlux(CurrentIndices) = PredictedFlux(:);
                            if ~isempty(MagErr)
                                AllMagErr(CurrentIndices) = MagErr(:);
                            end
                            TotalClippedNow = NCalUsedInitial - sum(KeepMask);
                            % Stage identity metadata. In multi-stage runs
                            % fitMultiStage stamps StageIndex / StageName /
                            % OuterIter on the outgoing snap; single-stage
                            % fitPar callers get sensible defaults here so
                            % downstream (PhotCalibTrans.calibrate) can
                            % treat both paths uniformly.
                            SnapStageName = '';
                            if ~isempty(Args.OptimizationSequence) && ...
                                    isscalar(Args.OptimizationSequence) && ...
                                    isstruct(Args.OptimizationSequence) && ...
                                    isfield(Args.OptimizationSequence, 'StageName')
                                SnapStageName = Args.OptimizationSequence.StageName;
                            end
                            Snap = struct();
                            Snap.StageIndex    = 1;
                            Snap.StageName     = SnapStageName;
                            Snap.OuterIter     = 1;
                            Snap.IterIndex     = Iter;
                            Snap.KeepMask      = KeepMask;
                            Snap.Residuals     = AllResid;
                            Snap.PredictedFlux = AllPredFlux;
                            Snap.MagErr        = AllMagErr;
                            Snap.NumClipped    = TotalClippedNow - PrevNumClipped;  % this-iter clips
                            Snap.NumRemaining  = sum(KeepMask);
                            Snap.RMS           = StageRMS;
                            Snap.Scatter       = std(UnweightedResiduals);
                            Snap.RobustStd     = 1.4826 * median(abs( ...
                                UnweightedResiduals - median(UnweightedResiduals)));
                            IterSnapshots(end+1) = Snap;   %#ok<AGROW>
                            PrevNumClipped = TotalClippedNow;
                        end
                    end
                end
            end

            % ====================================================================
            % STEP 4: FINALIZE RESULTS
            % ====================================================================

            NumClipped = NCalUsedInitial - length(CurrentObs);

            % Get quality metrics from minimizer if available
            % Note: MinimizerInfo.Resid contains weighted residuals, so we use
            % UnweightedResiduals for RMS calculation (calculated in last sigma clip iteration)
            if exist('MinimizerInfo', 'var')
                StageChi2 = MinimizerInfo.Chi2;
                StageDOF = MinimizerInfo.Dof;
                % RMS from unweighted residuals (StageRMS already set in sigma clipping loop)
            else
                StageChi2 = NaN;
                StageDOF = NaN;
                % StageRMS already calculated from costFun residuals
            end

            % Store fit quality metrics in object
            Obj.RMS = StageRMS;
            Obj.Chi2 = StageChi2;
            Obj.DOF = StageDOF;

            FitResult = struct();
            FitResult.Cost = Cost;
            FitResult.RMS = StageRMS;
            FitResult.Residuals = UnweightedResiduals;  % Unweighted for diagnostics
            FitResult.WeightedResiduals = WeightedResiduals;  % Weighted for reference
            FitResult.NCalUsed = length(CurrentObs);
            FitResult.NumClipped = NumClipped;
            FitResult.KeepMask = KeepMask;  % Logical mask of which original observations survived
            FitResult.ConvergedSigmaClip = ConvergedSigmaClip;
            FitResult.Chi2 = StageChi2;
            FitResult.DOF = StageDOF;
            FitResult.MagErr = MagErr;  % Magnitude errors from error propagation
            FitResult.PredictedFlux = PredictedFlux;  % Model-predicted flux for calibrators
            FitResult.IterSnapshots = IterSnapshots;  % per-inner-iter snapshots (empty unless CollectCalibTrajectory)
            FitResult.BelowMinCalibrators = BelowMinCalib;  % clipping hit the MinCalibrators floor

            if Args.Verbose
                fprintf('\nTransmission optimization complete\n');
                fprintf('  Final observations: %d (clipped: %d)\n', length(CurrentObs), NumClipped);
                fprintf('  RMS: %.4f\n', StageRMS);
            end
        end

        function [Obj, MCMCResult] = fitMCMC(Obj, InputValues, ObservedValues, Args)
            % MCMC sampling for parameter uncertainty estimation
            % Description: Uses mcmcstat package to sample the posterior
            %              distribution of transmission model parameters.
            % Input  : - Obj - CompositeFun object with model setup.
            %          - InputValues - Wavelength grid [N_wvl x 1].
            %          - ObservedValues - Observed flux values [N_obs x 1].
            %          * ...,key,val,...
            %            'CostArgs' - Cell array of costFun arguments. Default is {}.
            %            'X' - X coordinates for position correction. Default is [].
            %            'Y' - Y coordinates for position correction. Default is [].
            %            'IncludeTran2D' - Include Tran2D in sampling. Default is false.
            %            'Nsimu' - Number of MCMC samples. Default is 10000.
            %            'BurnIn' - Burn-in samples to discard. Default is [] (20%).
            %            'Method' - MCMC method: 'dram', 'am', 'dr', 'mh', 'ram'.
            %                   Default is 'dram' (Delayed Rejection Adaptive Metropolis).
            %            'InitFromFit' - Initialize from lsqnonlin fit. Default is true.
            %            'AdaptInt' - Adaptation interval. Default is 100.
            %            'Verbosity' - mcmcstat verbosity (0-2). Default is 1.
            %            'WaitBar' - Show progress waitbar. Default is false.
            %            'Verbose' - Enable verbose output. Default is true.
            % Output : - Obj - Updated CompositeFun with median posterior parameters.
            %          - MCMCResult - Structure with fields:
            %                   .Chain - MCMC chain [Nsimu x Nparams]
            %                   .Results - mcmcstat results structure
            %                   .ParamNames - Parameter names
            %                   .Median - Median values
            %                   .Std - Standard deviations
            %                   .CI95 - 95% credible intervals [Nparams x 2]
            %                   .AcceptRate - Acceptance rate
            %                   .Tau - Integrated autocorrelation times
            % Author : D. Kovaleva (Jan 2026)
            % Reference: mcmcstat toolbox by Marko Laine (2003)
            % Example: [Model, MCMCRes] = Model.fitMCMC(Lambda, ObsFlux, ...
            %              'CostArgs', CostArgs, 'X', X, 'Y', Y, 'Nsimu', 20000);

            arguments
                Obj
                InputValues
                ObservedValues
                Args.CostArgs cell = {}
                Args.X = []
                Args.Y = []
                Args.IncludeTran2D logical = false
                Args.Nsimu = 10000
                Args.BurnIn = []
                Args.Method = 'dram'
                Args.InitFromFit logical = true
                Args.AdaptInt = 100
                Args.Verbosity = 1
                Args.WaitBar logical = false
                Args.Verbose logical = true
            end

            if Args.Verbose
                fprintf('\n=== MCMC PARAMETER SAMPLING ===\n');
                fprintf('Method: %s, Samples: %d\n', Args.Method, Args.Nsimu);
            end

            % ================================================================
            % STEP 1: INITIALIZE FROM LEAST-SQUARES FIT (optional)
            % ================================================================

            if Args.InitFromFit
                if Args.Verbose
                    fprintf('Initializing from least-squares fit...\n');
                end

                % Run a quick fit to get good starting point
                [Obj, ~] = Obj.fitPar(InputValues, ObservedValues, ...
                    'CostArgs', Args.CostArgs, 'X', Args.X, 'Y', Args.Y, ...
                    'FitTransmission', true, 'FitPosition', false, ...
                    'SigmaClip', false, 'Verbose', false);
            end

            % ================================================================
            % STEP 2: BUILD MCMC STRUCTURES
            % ================================================================

            % Build parameter array for mcmcstat
            Params = Obj.buildMCMCParams('IncludeTran2D', Args.IncludeTran2D);

            if Args.Verbose
                fprintf('Free parameters: %d\n', length(Params));
                for I = 1:min(length(Params), 5)
                    fprintf('  %s: %.4g [%.4g, %.4g]\n', ...
                        Params{I}{1}, Params{I}{2}, Params{I}{3}, Params{I}{4});
                end
                if length(Params) > 5
                    fprintf('  ... and %d more\n', length(Params) - 5);
                end
            end

            % Build model structure
            Model = Obj.buildMCMCModel(InputValues, ObservedValues, ...
                'CostArgs', Args.CostArgs, 'X', Args.X, 'Y', Args.Y, ...
                'IncludeTran2D', Args.IncludeTran2D);

            % ================================================================
            % STEP 3: CONFIGURE MCMC OPTIONS
            % ================================================================

            Options.nsimu = Args.Nsimu;
            Options.method = Args.Method;
            Options.adaptint = Args.AdaptInt;
            Options.verbosity = Args.Verbosity;
            Options.waitbar = Args.WaitBar;

            % ================================================================
            % STEP 4: RUN MCMC
            % ================================================================

            if Args.Verbose
                fprintf('Running MCMC sampling...\n');
                TicStart = tic;
            end

            % Call mcmcstat
            % Model contains only valid mcmcstat fields (ssfun, N)
            % Data argument is ignored by our ssfun (uses closure), pass empty struct
            Data = struct();
            [Results, Chain, S2Chain, SSChain] = mcmcrun(Model, Data, Params, Options);

            if Args.Verbose
                ElapsedTime = toc(TicStart);
                fprintf('MCMC completed in %.1f seconds\n', ElapsedTime);
                fprintf('Acceptance rate: %.1f%%\n', (1 - Results.rejected) * 100);
            end

            % ================================================================
            % STEP 5: PROCESS RESULTS
            % ================================================================

            % Determine burn-in
            if isempty(Args.BurnIn)
                BurnIn = floor(Args.Nsimu / 5);  % Default: discard first 20%
            else
                BurnIn = Args.BurnIn;
            end

            % Trim chain
            ChainTrimmed = Chain(BurnIn+1:end, :);
            NumSamples = size(ChainTrimmed, 1);
            NumParams = size(ChainTrimmed, 2);

            % Compute statistics
            MedianVals = median(ChainTrimmed, 1)';
            StdVals = std(ChainTrimmed, 0, 1)';
            CI95 = prctile(ChainTrimmed, [2.5, 97.5], 1)';

            % Integrated autocorrelation time (if available in mcmcstat)
            try
                TauVals = iact(ChainTrimmed);
            catch
                TauVals = nan(NumParams, 1);
            end

            % ================================================================
            % STEP 6: UPDATE MODEL WITH MEDIAN PARAMETERS
            % ================================================================

            Obj.setFreeParamVector(MedianVals, 'IncludeTran2D', Args.IncludeTran2D);

            % ================================================================
            % STEP 7: BUILD OUTPUT STRUCTURE
            % ================================================================

            MCMCResult.Chain = ChainTrimmed;
            MCMCResult.FullChain = Chain;
            MCMCResult.S2Chain = S2Chain;
            MCMCResult.SSChain = SSChain;
            MCMCResult.Results = Results;
            MCMCResult.ParamNames = Results.names;
            MCMCResult.Median = MedianVals;
            MCMCResult.Std = StdVals;
            MCMCResult.CI95 = CI95;
            MCMCResult.AcceptRate = 1 - Results.rejected;
            MCMCResult.Tau = TauVals;
            MCMCResult.BurnIn = BurnIn;
            MCMCResult.Nsimu = Args.Nsimu;
            MCMCResult.NumSamples = NumSamples;

            % ================================================================
            % STEP 8: PRINT SUMMARY
            % ================================================================

            if Args.Verbose
                fprintf('\n--- MCMC Parameter Summary ---\n');
                fprintf('%-20s %12s %12s %12s %12s\n', 'Parameter', 'Median', 'Std', 'CI95_low', 'CI95_high');
                fprintf('%s\n', repmat('-', 1, 70));
                for I = 1:NumParams
                    fprintf('%-20s %12.4g %12.4g %12.4g %12.4g\n', ...
                        Results.names{I}, MedianVals(I), StdVals(I), CI95(I,1), CI95(I,2));
                end
                fprintf('%s\n', repmat('-', 1, 70));
                fprintf('Effective samples: %.0f (tau_mean=%.1f)\n', ...
                    NumSamples / nanmean(TauVals), nanmean(TauVals));
            end
        end

        function [Obj, FitResult] = fitMultiStage(Obj, InputValues, ObservedValues, Args)
            % Multi-stage optimization wrapper for fitPar
            % Loops through OptimizationSequence and calls single-stage fitting for each stage
            %
            % OptimizationSequence format (same as transmissionFit1):
            %   OptSeq(i).StageName - Name of the stage
            %   OptSeq(i).FreeParams - Struct array with .Function and .Parameter fields,
            %                          OR empty [] for the Tran2D-only field-correction
            %                          stage, OR the char sentinel 'JOINT_FC' for a joint
            %                          linear Norm + Tran2D stage (Norm is absorbed into
            %                          kx0 by the LS solve and then split out by setting
            %                          Tran2D(0,0) = 0), OR 'NONLIN_FC' for the Simone-
            %                          style joint nonlinear lsqnonlin fit of the 10 Tran2D
            %                          ParX coefficients with kxy^2 substitution.
            %   OptSeq(i).SigmaClip - Enable sigma clipping for this stage
            %   OptSeq(i).SigmaThresh - Threshold for sigma clipping
            %   OptSeq(i).SigmaIter - Number of sigma clipping iterations
            %   OptSeq(i).SigmaClipMethod - 'median' or 'weighted' (defaults to Args.SigmaClipMethod)
            %   OptSeq(i).MinCalibrators - Min calibrators to keep (defaults to Args.MinCalibrators)
            %   OptSeq(i).Description - Description of the stage
            %
            % Notes:
            %  - When Args.OuterSigmaClip is true, the stage sequence is re-run
            %    on survivors after a robust outer sigma clip on the final
            %    stage's residuals; FitResult(1).OuterClipHistory tracks each
            %    outer pass. Per-stage results carry .OuterIter when the outer
            %    loop fires (else 1).
            %  - When Args.CollectCalibTrajectory is true, each stage's inner-
            %    sigma-clip iterations are recorded as struct-array snapshots
            %    on FitResult(IStage).IterSnapshots. Each snap carries
            %    .StageIndex/.StageName/.IterIndex/.OuterIter plus a KeepMask
            %    in the original NCalUsedInitial frame and the iter's
            %    Residuals/PredictedFlux/MagErr/NumClipped/NumRemaining/RMS.
            %    PhotCalibTrans.calibrate consumes these to build per-iter
            %    SourceData snapshots.
            % Author : D. Kovaleva (Nov 2025)

            % Use stored Obj.OptSeq directly (already set by fitPar). It may
            % be a legacy struct array of stages OR a Recipe-shaped scalar
            % struct with fields .Stages, .NumRepeats, .IterOverrides. The
            % normaliser below unifies them into (Stages, NumRepeats,
            % IterOverrides) so the rest of the loop is shape-agnostic.
            [Stages, RecipeNumRepeats, RecipeIterOverrides, IsLegacyShape] = ...
                fitMultiStage_normaliseRecipe(Obj.OptSeq, Args);
            NumStages = length(Stages);

            % Initialize results array
            FitResult = struct('StageName', {}, 'Method', {}, 'Cost', {}, 'RMS', {}, ...
                           'Residuals', {}, 'NCalUsed', {}, 'NumClipped', {}, 'KeepMask', {}, ...
                           'IsFieldCorrection', {}, 'Chi2', {}, 'DOF', {});

            % Current data (will be updated after sigma clipping in each stage)
            CurrentObs = ObservedValues(:);
            CurrentX = Args.X(:);
            CurrentY = Args.Y(:);
            CurrentCostArgs = Args.CostArgs;

            % Track cumulative KeepMask across all stages (relative to original observations)
            NCalUsedInitial = length(ObservedValues);
            GlobalKeepMask = true(NCalUsedInitial, 1);
            CurrentIndices = (1:NCalUsedInitial)';

            % Setup optimization options once for all stages (avoid repeated optimoptions calls).
            % Tolerances match scipy.optimize.leastsq defaults (ftol=xtol=1.49e-8)
            % for Simone-pipeline parity; MATLAB defaults of 1e-6 on Step/Optimality
            % halt in the flat Norm-Center valley and produce image-dependent Center scatter.
            if isempty(Args.OptimOptions)
                if Args.Verbose
                    DisplayOpt = 'iter';
                else
                    DisplayOpt = 'off';
                end
                OptimOpts = optimoptions('lsqnonlin', 'Display', DisplayOpt, ...
                    'MaxIterations', 1000, ...
                    'FunctionTolerance',   1.49e-8, ...
                    'StepTolerance',       1.49e-8, ...
                    'OptimalityTolerance', 1e-10);
            else
                OptimOpts = Args.OptimOptions;
            end

            if Args.Verbose
                fprintf('\n=== MULTI-STAGE OPTIMIZATION ===\n');
                fprintf('Number of stages: %d\n', NumStages);
                fprintf('Initial observations: %d\n\n', length(CurrentObs));
            end

            % --- Outer clip-and-refit loop ---
            % When Args.OuterSigmaClip is true, run the full stage loop, then
            % apply a single sigma clip to the final residuals (using
            % Args.OuterStdFunc as the scale: 'mad_std' robust by default),
            % drop outliers, and repeat the stages on the survivors. When off
            % (default), the outer loop executes exactly once and behavior is
            % identical to the legacy fitMultiStage. Per-iteration diagnostics
            % are stored on FitResult(1).OuterClipHistory.
            % NOTE: To minimize diff, the per-stage loop body below is NOT
            % re-indented; it sits inside the outer-for at one extra level.

            % Save originals so subsequent outer iterations can re-subset.
            OrigObs = ObservedValues(:);
            OrigX = Args.X(:);
            OrigY = Args.Y(:);
            OrigCostArgs = Args.CostArgs;

            OuterClipHistory = struct('Iter',{},'RMS',{},'NewClipped',{}, ...
                                      'TotalClipped',{},'Converged',{});
            % Cumulative per-outer-iter per-stage results (length = Niter*Nstages).
            % Each entry carries an .OuterIter field. Attached to FitResult(1)
            % after the outer loop so callers (e.g. plotFitQuality) can show
            % stage evolution across outer clip iterations.
            AllOuterStages = [];
            % Iteration count comes from the normalised Recipe (legacy
            % OuterMaxIter / OuterSigmaClip path or Recipe.NumRepeats path).
            NumOuterIter = RecipeNumRepeats;

            for OuterIter = 1:NumOuterIter
                if OuterIter > 1
                    % Re-subset Current* from full-N originals using updated GlobalKeepMask.
                    CurrentIndices = find(GlobalKeepMask);
                    CurrentObs = OrigObs(GlobalKeepMask);
                    if ~isempty(OrigX)
                        CurrentX = OrigX(GlobalKeepMask);
                        CurrentY = OrigY(GlobalKeepMask);
                    end
                    CurrentCostArgs = OrigCostArgs;
                    Idx = find(strcmp(CurrentCostArgs(1:2:end), 'WeightMatrix'));
                    if ~isempty(Idx) && ~isempty(CurrentCostArgs{2*Idx})
                        CurrentCostArgs{2*Idx} = CurrentCostArgs{2*Idx}(:, GlobalKeepMask);
                    end
                    Idx = find(strcmp(CurrentCostArgs(1:2:end), 'PrecomputedMagErr'));
                    if ~isempty(Idx) && ~isempty(CurrentCostArgs{2*Idx})
                        CurrentCostArgs{2*Idx} = CurrentCostArgs{2*Idx}(GlobalKeepMask);
                    end
                    Idx = find(strcmp(CurrentCostArgs(1:2:end), 'PrecomputedSpecFluxMatrix'));
                    if ~isempty(Idx) && ~isempty(CurrentCostArgs{2*Idx})
                        CurrentCostArgs{2*Idx} = CurrentCostArgs{2*Idx}(:, GlobalKeepMask);
                    end
                    CurrentCostArgs = slicePerSourceAtm(CurrentCostArgs, GlobalKeepMask);
                    % Reset per-stage results for this fresh outer iteration.
                    FitResult = struct('StageName', {}, 'Method', {}, 'Cost', {}, 'RMS', {}, ...
                                       'Residuals', {}, 'NCalUsed', {}, 'NumClipped', {}, 'KeepMask', {}, ...
                                       'IsFieldCorrection', {}, 'Chi2', {}, 'DOF', {});
                end

                % Per-outer-iter weighting override (driven by Recipe). When
                % IterOverrides(OuterIter).WeightingMode == 'none', wipe
                % PrecomputedMagErr to [] so every stage runs unweighted.
                % Stage handlers treat empty MagErr as uniform weights
                % (verified in costFun and the JOINT_FC / non-linear stage
                % branches). Any other WeightingMode leaves CurrentCostArgs
                % alone.
                CurOverride = RecipeIterOverrides(OuterIter);
                % Whether the empty MagErr the stage handlers will see is the
                % recipe's doing rather than missing data. Used below to report
                % an intentionally unweighted iteration as info, and to keep a
                % warning for the case where weights were expected (issue #1338).
                WeightsDisabledByRecipe = false;
                if isfield(CurOverride, 'WeightingMode') && ...
                        strcmpi(CurOverride.WeightingMode, 'none')
                    WeightsDisabledByRecipe = true;
                    % MagErr count before the wipe, quoted in that info message
                    NMagErrDisabled = 0;
                    Idx = find(strcmp(CurrentCostArgs(1:2:end), 'PrecomputedMagErr'));
                    if ~isempty(Idx)
                        NMagErrDisabled = numel(CurrentCostArgs{2*Idx});
                        CurrentCostArgs{2*Idx} = [];
                    end
                    if Args.Verbose
                        fprintf('  [Recipe iter %d] WeightingMode=''none'' -> uniform weights\n', OuterIter);
                    end
                end

            % Loop through optimization stages
            for IStage = 1:NumStages
                Stage = Stages(IStage);
                StageName = Stage.StageName;
                % Snapshot CurrentIndices at stage entry: maps positions in
                % the stage's local frame (length = length(CurrentObs) now)
                % to the global frame (length NCalUsedInitial). Used after
                % StageResult is built to translate StageResult.IterSnapshots
                % KeepMasks back into the global SourceData row order.
                StageEntryIndices = CurrentIndices;  %#ok<NASGU>
                FreeParamsStage = Stage.FreeParams;
                SigmaClip = Stage.SigmaClip;
                SigmaThresh = Stage.SigmaThresh;
                SigmaIter = Stage.SigmaIter;
                % SigmaClipMethod: use stage-specific value if set, otherwise use Args
                if isfield(Stage, 'SigmaClipMethod')
                    SigmaClipMethod = Stage.SigmaClipMethod;
                else
                    SigmaClipMethod = Args.SigmaClipMethod;
                end
                % SigmaStdFunc: per-stage robust/sample std selector for the
                % 'median' clipping method. Defaults to 'mad_std' (robust) for
                % back-compat. LAST_NormLin sets 'std' at the field-correction
                % stage to match astropy's sample-std default (Simone parity).
                if isfield(Stage, 'SigmaStdFunc') && ~isempty(Stage.SigmaStdFunc)
                    SigmaStdFunc = Stage.SigmaStdFunc;
                else
                    SigmaStdFunc = 'mad_std';
                end
                % MinCalibrators: use stage-specific value if set, otherwise use Args
                if isfield(Stage, 'MinCalibrators')
                    MinCalibrators = Stage.MinCalibrators;
                else
                    MinCalibrators = Args.MinCalibrators;
                end

                % Detect joint Norm + Tran2D linear stage (char sentinel)
                IsJointFCStage = ischar(FreeParamsStage) && strcmpi(FreeParamsStage, 'JOINT_FC');

                % Detect joint nonlinear FC stage (char sentinel, Simone-style
                % lsqnonlin over the 10 Tran2D ParX coefs with kxy^2 substitution
                % on the 10th slot).
                IsNonlinFCStage = ischar(FreeParamsStage) && strcmpi(FreeParamsStage, 'NONLIN_FC');

                % Detect field correction stage (empty freeparams)
                IsFieldCorrectionStage = ~IsJointFCStage && ~IsNonlinFCStage && isempty(FreeParamsStage);

                % Detect Norm-only linear stage (analytical solution)
                IsNormOnlyLinear = false;
                if ~IsJointFCStage && ~IsNonlinFCStage && ~IsFieldCorrectionStage && ...
                        isfield(Stage, 'Method') && strcmp(Stage.Method, 'linear')
                    % Check if only Norm parameter is being fitted
                    if length(FreeParamsStage) == 1 && strcmp(FreeParamsStage(1).Parameter, 'Norm')
                        IsNormOnlyLinear = true;
                    end
                end

                if IsJointFCStage || IsFieldCorrectionStage || IsNormOnlyLinear
                    Method = 'linear';
                elseif IsNonlinFCStage
                    Method = 'nonlinear_FC';
                else
                    Method = 'nonlinear';
                end

                if Args.Verbose
                    fprintf('=== Stage %d/%d: %s [%s] ===\n', IStage, NumStages, StageName, Method);
                    fprintf('Description: %s\n', Stage.Description);
                end

                if IsNormOnlyLinear
                    % =============================================================
                    % NORM-ONLY LINEAR STAGE: Analytical solution
                    % =============================================================
                    % Norm_opt = 10^(-mean(residuals_with_Norm1 / 2.5))
                    % where residuals_with_Norm1 = 2.5 * log10(PredBase / Obs)

                    if Args.Verbose
                        fprintf('  Using analytical solution for Norm parameter\n');
                    end

                    % Get current Norm parameter index
                    AllFunPar = Obj.getAllFunPar();
                    NormIdx = find(strcmp(AllFunPar.Name, 'Norm'), 1);

                    % Sigma clipping loop for Norm-only stage
                    % Loop structure: initial fit, then [clip → refit] × SigmaIter
                    %   Residuals = Residuals_base - MeanResidual
                 
                    NumIterNorm = 1 + SigmaClip * SigmaIter;
                    CurrentObsNorm = CurrentObs;
                    CurrentXNorm = CurrentX;
                    CurrentYNorm = CurrentY;
                    CurrentCostArgsNorm = CurrentCostArgs;
                    KeepMaskNorm = true(length(CurrentObs), 1);
                    ConvergedNorm = false;

                    % Per-iter snapshot accumulator (opt-in). KeepMask
                    % field is in stage-entry frame (length(CurrentObs));
                    % the post-stage block translates it to global frame.
                    LocalIterSnapshots = repmat(struct( ...
                        'IterIndex', 0, 'KeepMask', [], 'Residuals', [], ...
                        'PredictedFlux', [], 'MagErr', [], 'NumClipped', 0, ...
                        'NumRemaining', 0, 'RMS', NaN, 'Scatter', NaN, ...
                'RobustStd', NaN), 1, 0);
                    LocalPrevClipped = 0;

                    % Rolling buffers (length stage-entry count).
                    % Discarded-within-stage entries keep their last-known
                    % residual; current survivors get refreshed each iter.
                    if Args.CollectCalibTrajectory
                        NEntryNorm    = length(CurrentObs);
                        AllResidStage    = nan(NEntryNorm, 1);
                        AllPredFluxStage = nan(NEntryNorm, 1);
                        AllMagErrStage   = nan(NEntryNorm, 1);
                    end

                    for IterNorm = 1:NumIterNorm
                        if ~ConvergedNorm

                            % SIGMA CLIPPING (skip first iteration — no residuals yet)
                            if SigmaClip && IterNorm > 1
                                % Skip clipping if already below MinCalibrators
                                if atOrBelowCalibFloor(length(CurrentObsNorm), MinCalibrators)
                                    ConvergedNorm = true;
                                    if Args.Verbose
                                        fprintf('  Sigma clipping skipped: %d calibrators <= %d minimum\n', ...
                                            length(CurrentObsNorm), MinCalibrators);
                                    end
                                end
                            end

                            if SigmaClip && IterNorm > 1 && ~ConvergedNorm
                                if Args.Verbose
                                    fprintf('  Norm sigma clipping iteration %d/%d\n', IterNorm-1, SigmaIter);
                                end

                                % Sigma clipping via helper function
                                [OutlierMask, ClipInfo] = tools.math.stat.sigmaClip(...
                                    Residuals, SigmaThresh, ...
                                    'Method', SigmaClipMethod, ...
                                    'StdFunc', SigmaStdFunc, ...
                                    'Errors', MagErr_base);

                                if ~ClipInfo.Success
                                    ConvergedNorm = true;
                                    Obj.addStatus('fitMultiStage', 'warning', ...
                                        sprintf('Norm sigma clipping failed: %s', ClipInfo.ErrorMsg), ...
                                        'CompositeFun:SigmaClipFailed');
                                    if Args.Verbose
                                        fprintf('  Sigma clipping failed: %s; skipping\n', ClipInfo.ErrorMsg);
                                    end
                                end
                            end

                            if SigmaClip && IterNorm > 1 && ~ConvergedNorm && ClipInfo.Success
                                NumOutliers = ClipInfo.NumOutliers;

                                if Args.Verbose
                                    fprintf('  Sigma clipping (%s): threshold=%.1f, outliers=%d\n', ...
                                        SigmaClipMethod, SigmaThresh, NumOutliers);
                                end

                                % MinCalibrators safeguard
                                NRemaining = sum(~OutlierMask);
                                SafeguardTriggered = NumOutliers > 0 && ...
                                    belowCalibFloor(NRemaining, MinCalibrators);

                                if SafeguardTriggered
                                    ConvergedNorm = true;
                                    if Args.Verbose
                                        fprintf('  Sigma clipping stopped: would leave %d < %d calibrators\n', ...
                                            NRemaining, MinCalibrators);
                                    end
                                elseif NumOutliers == 0
                                    ConvergedNorm = true;
                                    if Args.Verbose
                                        fprintf('  Norm sigma clipping converged (no outliers)\n');
                                    end
                                else
                                    CurrentKeep = ~OutlierMask;
                                    KeepMaskNorm(KeepMaskNorm) = CurrentKeep;

                                    CurrentObsNorm = CurrentObsNorm(CurrentKeep);
                                    if ~isempty(CurrentXNorm)
                                        CurrentXNorm = CurrentXNorm(CurrentKeep);
                                        CurrentYNorm = CurrentYNorm(CurrentKeep);
                                    end

                                    Idx = find(strcmp(CurrentCostArgsNorm(1:2:end), 'WeightMatrix'));
                                    if ~isempty(Idx)
                                        CurrentCostArgsNorm{2*Idx} = CurrentCostArgsNorm{2*Idx}(:, CurrentKeep);
                                    end
                                    Idx = find(strcmp(CurrentCostArgsNorm(1:2:end), 'PrecomputedMagErr'));
                                    if ~isempty(Idx) && ~isempty(CurrentCostArgsNorm{2*Idx})
                                        CurrentCostArgsNorm{2*Idx} = CurrentCostArgsNorm{2*Idx}(CurrentKeep);
                                    end
                                    Idx = find(strcmp(CurrentCostArgsNorm(1:2:end), 'PrecomputedSpecFluxMatrix'));
                                    if ~isempty(Idx) && ~isempty(CurrentCostArgsNorm{2*Idx})
                                        CurrentCostArgsNorm{2*Idx} = CurrentCostArgsNorm{2*Idx}(:, CurrentKeep);
                                    end
                                    CurrentCostArgsNorm = slicePerSourceAtm(CurrentCostArgsNorm, CurrentKeep);

                                    if Args.Verbose
                                        fprintf('  Clipped %d outliers (%.1f sigma)\n', NumOutliers, SigmaThresh);
                                    end
                                end
                            end

                            % FIT NORM AND COMPUTE RESIDUALS (skip if just converged)
                            if ~ConvergedNorm
                                % Set Norm=1 temporarily to get base residuals
                                AllFunPar.Val(NormIdx) = 1.0;
                                Obj.setAllFunPar(AllFunPar);

                                if ~isempty(CurrentXNorm)
                                    [~, ~, ~, Residuals_base, MagErr_base] = Obj.costFun(InputValues, CurrentObsNorm, ...
                                        CurrentCostArgsNorm{:}, 'X', CurrentXNorm, 'Y', CurrentYNorm);
                                else
                                    [~, ~, ~, Residuals_base, MagErr_base] = Obj.costFun(InputValues, CurrentObsNorm, ...
                                        CurrentCostArgsNorm{:});
                                end

                                % Analytical solution for the pure scale parameter.
                                % 'wmean' (default) is the weighted mean, the
                                % least-squares answer. 'median' is the robust
                                % one, optional in the Norm-only fallback: when the
                                % calibrator pool is too small to clip, a median
                                % tolerates a bad star where a mean does not,
                                % and for a one-parameter scale it needs no
                                % iteration (issue #1381).
                                if strcmpi(Args.NormEstimator, 'median')
                                    MeanResidual = median(Residuals_base);
                                elseif ~isempty(MagErr_base) && all(MagErr_base > 0)
                                    Weights = 1 ./ (MagErr_base.^2);
                                    MeanResidual = sum(Residuals_base .* Weights) / sum(Weights);
                                else
                                    MeanResidual = mean(Residuals_base);
                                end
                                Norm_opt = 10^(-MeanResidual / 2.5);

                                % Set optimal Norm in model
                                AllFunPar.Val(NormIdx) = Norm_opt;
                                Obj.setAllFunPar(AllFunPar);

                                % Residuals with optimal Norm (analytical, exact):
                                % mag(Norm_opt) - mag(1) = -2.5*log10(Norm_opt) = MeanResidual
                                % so Residuals_final = Residuals_base - MeanResidual
                                Residuals = Residuals_base - MeanResidual;

                                if Args.Verbose
                                    fprintf('  Norm = %.6f (analytical, %s)\n', Norm_opt, Args.NormEstimator);
                                end

                                % Per-iter snapshot (opt-in). Scatter the
                                % current survivors' values into the
                                % stage-entry-frame rolling buffers, then
                                % snapshot the full buffers. Discarded
                                % entries within this stage carry their
                                % last-known values; never-cleared NaN
                                % means the slot never had a costFun call
                                % (only possible if the stage entry set
                                % was already smaller than full).
                                if Args.CollectCalibTrajectory
                                    SurvIdx = find(KeepMaskNorm);
                                    PredFluxIter = CurrentObsNorm .* 10.^(Residuals / 2.5);
                                    AllResidStage(SurvIdx)    = Residuals(:);
                                    AllPredFluxStage(SurvIdx) = PredFluxIter(:);
                                    if ~isempty(MagErr_base)
                                        AllMagErrStage(SurvIdx) = MagErr_base(:);
                                    end
                                    TotalClippedNow = sum(~KeepMaskNorm);
                                    Snap = struct();
                                    Snap.IterIndex     = IterNorm;
                                    Snap.KeepMask      = KeepMaskNorm;
                                    Snap.Residuals     = AllResidStage;
                                    Snap.PredictedFlux = AllPredFluxStage;
                                    Snap.MagErr        = AllMagErrStage;
                                    Snap.NumClipped    = TotalClippedNow - LocalPrevClipped;
                                    Snap.NumRemaining  = sum(KeepMaskNorm);
                                    Snap.RMS           = std(Residuals);
                                    Snap.Scatter       = std(Residuals);
                                    Snap.RobustStd     = 1.4826 * median(abs( ...
                                        Residuals - median(Residuals)));
                                    LocalIterSnapshots(end+1) = Snap;   %#ok<AGROW>
                                    LocalPrevClipped = TotalClippedNow;
                                end
                            end
                        end
                    end

                    % Build StageResult structure
                    StageRMS = std(Residuals);
                    NumClipped = sum(~KeepMaskNorm);

                    % Weighted residuals for diagnostics
                    if ~isempty(MagErr_base) && all(MagErr_base > 0)
                        WeightedRes = Residuals ./ MagErr_base;
                        StageChi2 = sum(WeightedRes.^2);
                    else
                        WeightedRes = [];
                        StageChi2 = sum(Residuals.^2);
                    end

                    StageResult = struct();
                    StageResult.Cost = StageChi2;   % chi² scale, consistent with nonlinear branch
                    StageResult.RMS = StageRMS;
                    StageResult.Residuals = Residuals;
                    StageResult.WeightedResiduals = WeightedRes;
                    StageResult.NCalUsed = length(CurrentObsNorm);
                    StageResult.NumClipped = NumClipped;
                    StageResult.KeepMask = KeepMaskNorm;
                    StageResult.ConvergedSigmaClip = ConvergedNorm;
                    StageResult.Chi2 = StageChi2;
                    StageResult.DOF = length(Residuals) - 1;  % 1 free parameter (Norm)
                    StageResult.MagErr = MagErr_base;
                    % PredictedFlux derived analytically from Residuals (= DiffMag at optimal Norm):
                    %   DiffMag = 2.5 * log10(PredictedFlux / ObservedValues)
                    StageResult.PredictedFlux = CurrentObsNorm .* 10.^(Residuals / 2.5);
                    StageResult.IterSnapshots = LocalIterSnapshots;

                    if Args.Verbose
                        fprintf('  RMS: %.4f mag, Observations: %d\n', StageRMS, length(CurrentObsNorm));
                    end

                elseif IsJointFCStage
                    % =============================================================
                    % JOINT NORM + TRAN2D LINEAR STAGE
                    % =============================================================
                    % Norm is perfectly degenerate with kx0 in the linear LS fit:
                    % both multiply the constant basis function. We hold Norm = 1
                    % and let the LS solver absorb everything into kx0. After the
                    % fit, the split is fixed by Tran2D(0, 0) = 0: shift kx0 by
                    % Delta = Tran2D(0, 0) (involves kx0 - kx2 + kx4 - ky2 + ky4
                    % for cheby1_4_xt) and set Norm = 10^(-Delta / 2.5). Net
                    % prediction at every position is preserved.
                    if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                        Obj.addStatus('fitMultiStage', 'error', ...
                            'JOINT_FC stage requires UseTran2D = true and a Tran2D object', ...
                            'CompositeFun:JointFC:NoTran2D');
                        StageResult = struct();
                        StageResult.Cost = Inf;
                        StageResult.RMS = NaN;
                        StageResult.Residuals = [];
                        StageResult.WeightedResiduals = [];
                        StageResult.NCalUsed = length(CurrentObs);
                        StageResult.NumClipped = 0;
                        StageResult.KeepMask = true(length(CurrentObs), 1);
                        StageResult.ConvergedSigmaClip = false;
                        StageResult.Chi2 = NaN;
                        StageResult.DOF = NaN;
                        StageResult.MagErr = [];
                        StageResult.PredictedFlux = [];
                        StageResult.IterSnapshots = [];
                    else
                        Nparams = length(Obj.Tran2DObj.ParX);
                        if Args.Verbose
                            fprintf('  Joint linear LS over Norm + Tran2D ParX (%d coeffs)\n', Nparams);
                        end

                        % Inner sigma clip gated to the FIRST outer iteration only.
                        % Pattern: initial fit, then up to EffSigmaIter rounds of
                        % (sigma clip on residuals -> drop outliers -> re-fit).
                        % Outside outer iter 1, no inner clipping (outer-clip handles it).
                        if SigmaClip && OuterIter == 1
                            EffSigmaIter = SigmaIter;
                        else
                            EffSigmaIter = 0;
                        end

                        % Local mutable copies (so inner clipping doesn't disturb
                        % CurrentObs/X/Y; the post-stage propagation block applies
                        % StageResult.KeepMask once the stage completes).
                        LocalObs      = CurrentObs;
                        LocalX        = CurrentX;
                        LocalY        = CurrentY;
                        LocalCostArgs = CurrentCostArgs;
                        LocalKeepMask = true(length(CurrentObs), 1);
                        ConvergedSC   = false;
                        DeltaJ        = NaN;
                        WeightedResJ  = []; CostJ = NaN; PredFluxJ = [];
                        ResidualsJ    = []; MagErrJ = [];

                        % Per-iter snapshot accumulator (opt-in). KeepMask
                        % is in stage-entry frame; post-stage block translates.
                        LocalIterSnapshots = repmat(struct( ...
                            'IterIndex', 0, 'KeepMask', [], 'Residuals', [], ...
                            'PredictedFlux', [], 'MagErr', [], 'NumClipped', 0, ...
                            'NumRemaining', 0, 'RMS', NaN, 'Scatter', NaN, ...
                'RobustStd', NaN), 1, 0);
                        LocalPrevClipped = 0;

                        % Rolling buffers, length stage-entry. Discarded
                        % calibrators within the stage keep their last-known
                        % residual; current survivors get refreshed each iter.
                        if Args.CollectCalibTrajectory
                            NEntryJ = length(CurrentObs);
                            AllResidStage    = nan(NEntryJ, 1);
                            AllPredFluxStage = nan(NEntryJ, 1);
                            AllMagErrStage   = nan(NEntryJ, 1);
                        end

                        % Optional: preserve Norm from prior stage's fit
                        % (default resets Norm=1 at each inner iter to keep
                        % the "kx0 absorbs the DC, Norm==1 invariant" of
                        % LAST_Joint_2Iter's stage 1). Recipes that fit
                        % Norm in an earlier stage and want JOINT_FC to
                        % operate around THAT Norm set KeepNormOnEntry=true
                        % on this stage (e.g. LAST_Joint_1Iter_AtmosFirst
                        % where stage 1 fits Norm and stage 2 should
                        % refine Tran2D with that Norm preserved).
                        KeepNormOnEntry = isfield(Stages(IStage), 'KeepNormOnEntry') && ...
                                          Stages(IStage).KeepNormOnEntry;

                        for IterClip = 0:EffSigmaIter
                            if ~ConvergedSC
                                % --- Set Norm=1 (unless preserved) and reset ParX before each (re-)fit ---
                                AllFunParJ = Obj.getAllFunPar();
                                NormIdxJ = find(strcmp(AllFunParJ.Name, 'Norm'), 1);
                                if ~KeepNormOnEntry
                                    AllFunParJ.Val(NormIdxJ) = 1.0;
                                    Obj.setAllFunPar(AllFunParJ);
                                end
                                Obj.Tran2DObj.ParX = zeros(1, Nparams);

                                % BaseResiduals = mag residuals with current Norm (1 or preserved), ParX=0
                                [~, ~, BasePredFluxJ, BaseResidualsJ, BaseMagErrJ] = Obj.costFun(...
                                    InputValues, LocalObs, LocalCostArgs{:}, ...
                                    'X', LocalX, 'Y', LocalY);

                                % Pre-fit snapshot on the first inner iter
                                % only (IterIndex=0). Captures the JOINT_FC
                                % stage-entry state (Norm=1, ParX=0) so a
                                % caller can see the residual reduction the
                                % joint LS achieves. Skipped on subsequent
                                % inner iters because they only see clipped
                                % survivors, not the stage-entry population.
                                if Args.CollectCalibTrajectory && IterClip == 0
                                    SurvIdx0 = find(LocalKeepMask);
                                    AllResidStage(SurvIdx0)    = BaseResidualsJ(:);
                                    AllPredFluxStage(SurvIdx0) = BasePredFluxJ(:);
                                    if ~isempty(BaseMagErrJ)
                                        AllMagErrStage(SurvIdx0) = BaseMagErrJ(:);
                                    end
                                    Snap0 = struct();
                                    Snap0.IterIndex     = 0;
                                    Snap0.KeepMask      = LocalKeepMask;
                                    Snap0.Residuals     = AllResidStage;
                                    Snap0.PredictedFlux = AllPredFluxStage;
                                    Snap0.MagErr        = AllMagErrStage;
                                    Snap0.NumClipped    = 0;
                                    Snap0.NumRemaining  = sum(LocalKeepMask);
                                    Snap0.RMS           = sqrt(mean(BaseResidualsJ.^2));
                                    Snap0.Scatter       = std(BaseResidualsJ);
                                    Snap0.RobustStd     = 1.4826 * median(abs( ...
                                        BaseResidualsJ - median(BaseResidualsJ)));
                                    LocalIterSnapshots(end+1) = Snap0;   %#ok<AGROW>
                                end

                                % Linear LS for all 10 ParX coefficients
                                if ~isempty(BaseMagErrJ) && all(BaseMagErrJ > 0)
                                    [~, Obj] = Obj.fitPositionPolynomial(LocalX, LocalY, BaseResidualsJ, ...
                                        'Method', 'lscov', 'ErrMag', BaseMagErrJ, 'Verbose', false);
                                else
                                    if IterClip == 0
                                        if WeightsDisabledByRecipe
                                            % Say explicitly where MagErr is used (issue #1338)
                                            IsWeightedIter = ~arrayfun(@(O) isfield(O, 'WeightingMode') && ...
                                                strcmpi(O.WeightingMode, 'none'), RecipeIterOverrides);
                                            WeightedList = strjoin(string(find(IsWeightedIter)), ', ');
                                            if ~any(IsWeightedIter)
                                                UseText = 'no outer iteration of this recipe is weighted';
                                            elseif NMagErrDisabled == 0
                                                UseText = sprintf(['no MagErr was supplied for the ', ...
                                                    'weighted outer iteration(s) %s'], WeightedList);
                                            else
                                                UseText = sprintf(['MagErr (%d calibrators) is used in ', ...
                                                    'the weighted outer iteration(s) %s'], ...
                                                    NMagErrDisabled, WeightedList);
                                            end
                                            Obj.addStatus('fitMultiStage', 'info', ...
                                                sprintf(['JOINT_FC: outer iteration %d of %d is unweighted ', ...
                                                         'by recipe (WeightingMode=''none''); %s'], ...
                                                         OuterIter, NumOuterIter, UseText), ...
                                                'CompositeFun:JointFC:UnweightedByRecipe');
                                        else
                                            Obj.addStatus('fitMultiStage', 'warning', ...
                                                'JOINT_FC: MagErr unavailable or invalid, using unweighted LS', ...
                                                'CompositeFun:JointFC:Unweighted');
                                        end
                                    end
                                    [~, Obj] = Obj.fitPositionPolynomial(LocalX, LocalY, BaseResidualsJ, ...
                                        'Verbose', false);
                                end

                                % Norm/Tran2D split. Stage.Tran2DSplit picks:
                                %   'center' (default) - Tran2D(0,0) = 0 at
                                %                        the field centre. kx0
                                %                        shifted by that value,
                                %                        Norm compensated by
                                %                        10^(-Delta/2.5). Legacy.
                                %   'mean'             - mean(Tran2D at calibrators) = 0.
                                %                        Mirrors LAST_NormLin's
                                %                        implicit Normalization_Refined.
                                %   'median'           - robust variant of 'mean'.
                                %   'none'             - NO split. kx0 keeps the DC
                                %                        the LS solver put there;
                                %                        Norm stays at 1 (as set at
                                %                        the top of this iter). Use
                                %                        when the Recipe treats kx0
                                %                        as *the* zero-point handle
                                %                        and never fits Norm separately.
                                % isfield-guarded so any Recipe that doesn't
                                % declare the field defaults to 'center'.
                                if isfield(Stages(IStage), 'Tran2DSplit') && ...
                                        ~isempty(Stages(IStage).Tran2DSplit)
                                    SplitMode = lower(Stages(IStage).Tran2DSplit);
                                else
                                    SplitMode = 'center';
                                end
                                switch SplitMode
                                    case 'center'
                                        Xc = Obj.Tran2DObj.ParNX(1);
                                        Yc = Obj.Tran2DObj.ParNY(1);
                                        [DeltaJ, ~] = Obj.Tran2DObj.forward([Xc, Yc]);
                                    case 'mean'
                                        [T2Dvals, ~] = Obj.Tran2DObj.forward([LocalX, LocalY]);
                                        DeltaJ = mean(T2Dvals);
                                    case 'median'
                                        [T2Dvals, ~] = Obj.Tran2DObj.forward([LocalX, LocalY]);
                                        DeltaJ = median(T2Dvals);
                                    case 'none'
                                        DeltaJ = 0;
                                    otherwise
                                        error('CompositeFun:JOINT_FC:BadSplit', ...
                                            'Stage.Tran2DSplit must be ''center'', ''mean'', ''median'', or ''none'' (got ''%s'')', ...
                                            SplitMode);
                                end
                                if ~strcmp(SplitMode, 'none')
                                    Obj.Tran2DObj.ParX(1) = Obj.Tran2DObj.ParX(1) - DeltaJ;
                                    AllFunParJ = Obj.getAllFunPar();
                                    AllFunParJ.Val(NormIdxJ) = 10^(-DeltaJ / 2.5);
                                    Obj.setAllFunPar(AllFunParJ);
                                end

                                % Final residuals on the current local set
                                [WeightedResJ, CostJ, PredFluxJ, ResidualsJ, MagErrJ] = Obj.costFun(...
                                    InputValues, LocalObs, LocalCostArgs{:}, ...
                                    'X', LocalX, 'Y', LocalY);

                                % Per-iter snapshot (opt-in). Scatter
                                % current survivors' values into the
                                % stage-entry-frame rolling buffers, then
                                % snapshot the full buffers.
                                if Args.CollectCalibTrajectory
                                    SurvIdx = find(LocalKeepMask);
                                    AllResidStage(SurvIdx)    = ResidualsJ(:);
                                    AllPredFluxStage(SurvIdx) = PredFluxJ(:);
                                    if ~isempty(MagErrJ)
                                        AllMagErrStage(SurvIdx) = MagErrJ(:);
                                    end
                                    TotalClippedNow = sum(~LocalKeepMask);
                                    Snap = struct();
                                    Snap.IterIndex     = IterClip + 1;
                                    Snap.KeepMask      = LocalKeepMask;
                                    Snap.Residuals     = AllResidStage;
                                    Snap.PredictedFlux = AllPredFluxStage;
                                    Snap.MagErr        = AllMagErrStage;
                                    Snap.NumClipped    = TotalClippedNow - LocalPrevClipped;
                                    Snap.NumRemaining  = sum(LocalKeepMask);
                                    Snap.RMS           = sqrt(mean(ResidualsJ.^2));
                                    Snap.Scatter       = std(ResidualsJ);
                                    Snap.RobustStd     = 1.4826 * median(abs( ...
                                        ResidualsJ - median(ResidualsJ)));
                                    LocalIterSnapshots(end+1) = Snap;   %#ok<AGROW>
                                    LocalPrevClipped = TotalClippedNow;
                                end

                                % Inner sigma clip + re-fit on survivors
                                if IterClip < EffSigmaIter
                                    [OutlierMaskLocal, ClipInfo] = tools.math.stat.sigmaClip(...
                                        ResidualsJ, SigmaThresh, ...
                                        'Method', SigmaClipMethod, ...
                                        'StdFunc', SigmaStdFunc, ...
                                        'Errors', MagErrJ);
                                    NewOutliers = sum(OutlierMaskLocal);
                                    if ~ClipInfo.Success || NewOutliers == 0
                                        ConvergedSC = true;
                                    else
                                        NRemaining = sum(~OutlierMaskLocal);
                                        if belowCalibFloor(NRemaining, MinCalibrators)
                                            ConvergedSC = true;
                                            if Args.Verbose
                                                fprintf('  Inner sigma clip stopped: would leave %d < %d calibrators\n', ...
                                                    NRemaining, MinCalibrators);
                                            end
                                        else
                                            KeepLocal = ~OutlierMaskLocal;
                                            LocalKeepMask(LocalKeepMask) = KeepLocal;
                                            LocalObs = LocalObs(KeepLocal);
                                            LocalX = LocalX(KeepLocal);
                                            LocalY = LocalY(KeepLocal);
                                            Idx = find(strcmp(LocalCostArgs(1:2:end), 'WeightMatrix'));
                                            if ~isempty(Idx)
                                                LocalCostArgs{2*Idx} = LocalCostArgs{2*Idx}(:, KeepLocal);
                                            end
                                            Idx = find(strcmp(LocalCostArgs(1:2:end), 'PrecomputedMagErr'));
                                            if ~isempty(Idx) && ~isempty(LocalCostArgs{2*Idx})
                                                LocalCostArgs{2*Idx} = LocalCostArgs{2*Idx}(KeepLocal);
                                            end
                                            Idx = find(strcmp(LocalCostArgs(1:2:end), 'PrecomputedSpecFluxMatrix'));
                                            if ~isempty(Idx) && ~isempty(LocalCostArgs{2*Idx})
                                                LocalCostArgs{2*Idx} = LocalCostArgs{2*Idx}(:, KeepLocal);
                                            end
                                            LocalCostArgs = slicePerSourceAtm(LocalCostArgs, KeepLocal);
                                            if Args.Verbose
                                                fprintf('  Inner sigma clip iter %d: %d outliers dropped (%.1f sigma)\n', ...
                                                    IterClip+1, NewOutliers, SigmaThresh);
                                            end
                                        end
                                    end
                                end
                            end
                        end

                        if Args.Verbose
                            fprintf('  Tran2D(0,0) shift: %.4f mag -> Norm = %.6g\n', ...
                                DeltaJ, AllFunParJ.Val(NormIdxJ));
                        end

                        NCalUsedJ = length(LocalObs);
                        StageResult = struct();
                        StageResult.Cost = CostJ;
                        StageResult.RMS = sqrt(mean(ResidualsJ.^2));
                        StageResult.Residuals = ResidualsJ;
                        StageResult.WeightedResiduals = WeightedResJ;
                        StageResult.NCalUsed = NCalUsedJ;
                        StageResult.NumClipped = sum(~LocalKeepMask);
                        StageResult.KeepMask = LocalKeepMask;
                        StageResult.ConvergedSigmaClip = ConvergedSC;
                        StageResult.MagErr = MagErrJ;
                        StageResult.PredictedFlux = PredFluxJ;
                        if ~isempty(MagErrJ) && all(MagErrJ > 0)
                            StageResult.Chi2 = sum((ResidualsJ ./ MagErrJ).^2);
                        else
                            StageResult.Chi2 = NaN;
                        end
                        StageResult.DOF = NCalUsedJ - Nparams;
                        StageResult.IterSnapshots = LocalIterSnapshots;

                        if Args.Verbose
                            fprintf('  RMS: %.4f mag, Observations: %d\n', StageResult.RMS, NCalUsedJ);
                        end
                    end

                elseif IsNonlinFCStage
                    % =============================================================
                    % NONLIN_FC: joint nonlinear lsqnonlin over the 10 Tran2D
                    % ParX coefs, with kxy^2 substitution on the 10th slot
                    % (Simone's parameterisation: model carries -kxy_raw^2 * x*y,
                    % so the effective cross-coef in MATLAB ParX is always <= 0).
                    %
                    % Norm + QE_Center are held fixed at their pre-stage values
                    % (set by stages 1-3). The seed of the LM initial guess is
                    % randn(1, 10) * Args.Tran2DPerturbStd, with rng seeded once
                    % at stage entry via Args.Tran2DRngSeed (mirrors Simone's
                    % np.random.seed(6) discipline). Outer-loop sigma clipping
                    % follows the same pattern as JOINT_FC.
                    % =============================================================
                    if ~Obj.UseTran2D || isempty(Obj.Tran2DObj)
                        Obj.addStatus('fitMultiStage', 'error', ...
                            'NONLIN_FC stage requires UseTran2D = true and a Tran2D object', ...
                            'CompositeFun:NonlinFC:NoTran2D');
                        StageResult = struct();
                        StageResult.Cost = Inf;
                        StageResult.RMS = NaN;
                        StageResult.Residuals = [];
                        StageResult.WeightedResiduals = [];
                        StageResult.NCalUsed = length(CurrentObs);
                        StageResult.NumClipped = 0;
                        StageResult.KeepMask = true(length(CurrentObs), 1);
                        StageResult.ConvergedSigmaClip = false;
                        StageResult.Chi2 = NaN;
                        StageResult.DOF = NaN;
                        StageResult.MagErr = [];
                        StageResult.PredictedFlux = [];
                        StageResult.IterSnapshots = [];
                    else
                        Nparams = length(Obj.Tran2DObj.ParX);

                        % Seed RNG once at stage entry (Simone parity) and build
                        % the LM initial guess for all 10 free coefs.
                        if isfield(Args, 'Tran2DRngSeed')
                            rng(Args.Tran2DRngSeed);
                        end
                        if isfield(Args, 'Tran2DPerturbStd') && Args.Tran2DPerturbStd > 0
                            FreeInit = randn(1, Nparams) * Args.Tran2DPerturbStd;
                        else
                            FreeInit = zeros(1, Nparams);
                        end

                        if Args.Verbose
                            fprintf('  NONLIN_FC: lsqnonlin over %d FC coefs, perturbStd=%.3f\n', ...
                                Nparams, Args.Tran2DPerturbStd);
                        end

                        % Inner sigma clip on first outer iter only (mirrors JOINT_FC)
                        if SigmaClip && OuterIter == 1
                            EffSigmaIter = SigmaIter;
                        else
                            EffSigmaIter = 0;
                        end

                        % Local mutable copies for inner clipping
                        LocalObs      = CurrentObs;
                        LocalX        = CurrentX;
                        LocalY        = CurrentY;
                        LocalCostArgs = CurrentCostArgs;
                        LocalKeepMask = true(length(CurrentObs), 1);
                        ConvergedSC   = false;
                        WeightedResN  = []; CostN = NaN; PredFluxN = [];
                        ResidualsN    = []; MagErrN = [];

                        % Per-iter snapshot accumulator (opt-in)
                        LocalIterSnapshots = repmat(struct( ...
                            'IterIndex', 0, 'KeepMask', [], 'Residuals', [], ...
                            'PredictedFlux', [], 'MagErr', [], 'NumClipped', 0, ...
                            'NumRemaining', 0, 'RMS', NaN, 'Scatter', NaN, ...
                'RobustStd', NaN), 1, 0);
                        LocalPrevClipped = 0;

                        % Rolling buffers, length stage-entry. Discarded
                        % calibrators within the stage keep their last-known
                        % residual; current survivors get refreshed each iter.
                        if Args.CollectCalibTrajectory
                            NEntryN = length(CurrentObs);
                            AllResidStage    = nan(NEntryN, 1);
                            AllPredFluxStage = nan(NEntryN, 1);
                            AllMagErrStage   = nan(NEntryN, 1);
                        end

                        FreeCur = FreeInit;

                        for IterClip = 0:EffSigmaIter
                            if ~ConvergedSC
                                % Cost wrapper: apply kxy^2 substitution, sync
                                % Tran2DObj.ParX, return weighted residuals.
                                CostFnN = @(fv) localNonlinFCCost(fv, Obj, ...
                                    InputValues, LocalObs, LocalCostArgs, LocalX, LocalY);

                                FreeCur = lsqnonlin(CostFnN, FreeCur, [], [], OptimOpts);

                                % Sync Tran2DObj.ParX to effective values
                                Eff = FreeCur(:).';
                                Eff(end) = -FreeCur(end)^2;       % kxy_M = -kxy_raw^2
                                Obj.Tran2DObj.ParX = Eff;

                                % Final residuals on the current local set
                                [WeightedResN, CostN, PredFluxN, ResidualsN, MagErrN] = Obj.costFun(...
                                    InputValues, LocalObs, LocalCostArgs{:}, ...
                                    'X', LocalX, 'Y', LocalY);

                                % Per-iter snapshot (opt-in). Scatter
                                % current survivors' values into stage-
                                % entry-frame rolling buffers, then snap.
                                if Args.CollectCalibTrajectory
                                    SurvIdx = find(LocalKeepMask);
                                    AllResidStage(SurvIdx)    = ResidualsN(:);
                                    AllPredFluxStage(SurvIdx) = PredFluxN(:);
                                    if ~isempty(MagErrN)
                                        AllMagErrStage(SurvIdx) = MagErrN(:);
                                    end
                                    TotalClippedNow = sum(~LocalKeepMask);
                                    Snap = struct();
                                    Snap.IterIndex     = IterClip + 1;
                                    Snap.KeepMask      = LocalKeepMask;
                                    Snap.Residuals     = AllResidStage;
                                    Snap.PredictedFlux = AllPredFluxStage;
                                    Snap.MagErr        = AllMagErrStage;
                                    Snap.NumClipped    = TotalClippedNow - LocalPrevClipped;
                                    Snap.NumRemaining  = sum(LocalKeepMask);
                                    Snap.RMS           = sqrt(mean(ResidualsN.^2));
                                    Snap.Scatter       = std(ResidualsN);
                                    Snap.RobustStd     = 1.4826 * median(abs( ...
                                        ResidualsN - median(ResidualsN)));
                                    LocalIterSnapshots(end+1) = Snap;   %#ok<AGROW>
                                    LocalPrevClipped = TotalClippedNow;
                                end

                                if IterClip < EffSigmaIter
                                    [OutlierMaskLocal, ClipInfo] = tools.math.stat.sigmaClip(...
                                        ResidualsN, SigmaThresh, ...
                                        'Method', SigmaClipMethod, ...
                                        'StdFunc', SigmaStdFunc, ...
                                        'Errors', MagErrN);
                                    NewOutliers = sum(OutlierMaskLocal);
                                    if ~ClipInfo.Success || NewOutliers == 0
                                        ConvergedSC = true;
                                    else
                                        NRemaining = sum(~OutlierMaskLocal);
                                        if belowCalibFloor(NRemaining, MinCalibrators)
                                            ConvergedSC = true;
                                            if Args.Verbose
                                                fprintf('  Inner sigma clip stopped: would leave %d < %d calibrators\n', ...
                                                    NRemaining, MinCalibrators);
                                            end
                                        else
                                            KeepLocal = ~OutlierMaskLocal;
                                            LocalKeepMask(LocalKeepMask) = KeepLocal;
                                            LocalObs = LocalObs(KeepLocal);
                                            LocalX = LocalX(KeepLocal);
                                            LocalY = LocalY(KeepLocal);
                                            % Drop the same rows from any
                                            % per-source columns in CostArgs
                                            % (mirrors JOINT_FC's downsampling
                                            % so weights stay aligned).
                                            LocalCostArgs = localDownsampleCostArgs(LocalCostArgs, KeepLocal);
                                        end
                                    end
                                else
                                    ConvergedSC = true;
                                end
                            end
                        end

                        NCalUsedN = length(LocalObs);
                        StageResult = struct();
                        StageResult.Cost = CostN;
                        StageResult.RMS = sqrt(mean(ResidualsN.^2));
                        StageResult.Residuals = ResidualsN;
                        StageResult.WeightedResiduals = WeightedResN;
                        StageResult.NCalUsed = NCalUsedN;
                        StageResult.NumClipped = sum(~LocalKeepMask);
                        StageResult.KeepMask = LocalKeepMask;
                        StageResult.ConvergedSigmaClip = ConvergedSC;
                        StageResult.MagErr = MagErrN;
                        StageResult.PredictedFlux = PredFluxN;
                        if ~isempty(MagErrN) && all(MagErrN > 0)
                            StageResult.Chi2 = sum((ResidualsN ./ MagErrN).^2);
                        else
                            StageResult.Chi2 = NaN;
                        end
                        StageResult.DOF = NCalUsedN - Nparams;
                        StageResult.IterSnapshots = LocalIterSnapshots;

                        if Args.Verbose
                            fprintf('  RMS: %.4f mag, Observations: %d   (kxy_raw=%+.4f -> kxy_M=%+.4f)\n', ...
                                StageResult.RMS, NCalUsedN, FreeCur(end), -FreeCur(end)^2);
                        end
                    end

                elseif IsFieldCorrectionStage
                    % Field correction stage: fit position only
                    [Obj, StageResult] = Obj.fitPar(InputValues, CurrentObs, ...
                        'CostArgs', CurrentCostArgs, ...
                        'X', CurrentX, 'Y', CurrentY, ...
                        'FitTransmission', false, ...
                        'FitPosition', true, ...
                        'SigmaClip', SigmaClip, ...
                        'SigmaThresh', SigmaThresh, ...
                        'SigmaIter', SigmaIter, ...
                        'SigmaClipMethod', SigmaClipMethod, ...
                        'SigmaStdFunc', SigmaStdFunc, ...
                        'MinCalibrators', MinCalibrators, ...
                        'OptimizationSequence', Stages(IStage), ...
                        'OptimOptions', OptimOpts, ...
                        'UseTypicalX', Args.UseTypicalX, ...
                        'CollectCalibTrajectory', Args.CollectCalibTrajectory, ...
                        'Verbose', Args.Verbose);
                else
                    % Transmission parameter stage: set FitPar flags for specified parameters
                    AllFunPar = Obj.getAllFunPar();
                    AllFunPar.FitPar(:) = false;  % Reset all to false

                    % Set FitPar for parameters specified in this stage
                    StageHasError = false;
                    for I = 1:length(FreeParamsStage)
                        if ~StageHasError
                            FunctionName = FreeParamsStage(I).Function;
                            ParameterName = FreeParamsStage(I).Parameter;
                            Idx = find(strcmp(AllFunPar.Name, ParameterName), 1);
                            if isempty(Idx)
                                Obj.addStatus('fitMultiStage', 'error', sprintf('Parameter "%s" (from function "%s") not found in Model', ParameterName, FunctionName), 'CompositeFun:ParameterNotFound');
                                StageHasError = true;
                            end
                            if ~StageHasError
                                AllFunPar.FitPar(Idx) = true;
                            end
                        end
                    end

                    % If parameter lookup failed, create failure result; otherwise fit
                    if StageHasError
                        StageResult = struct();
                        StageResult.Cost = Inf;
                        StageResult.RMS = NaN;
                        StageResult.Residuals = [];
                        StageResult.WeightedResiduals = [];
                        StageResult.NCalUsed = length(CurrentObs);
                        StageResult.NumClipped = 0;
                        StageResult.KeepMask = true(length(CurrentObs), 1);
                        StageResult.ConvergedSigmaClip = false;
                        StageResult.Chi2 = NaN;
                        StageResult.DOF = NaN;
                        StageResult.MagErr = [];
                        StageResult.PredictedFlux = [];
                        StageResult.IterSnapshots = [];
                    else
                        % Apply FitPar flags
                        Obj.setAllFunPar(AllFunPar);

                        % Fit transmission parameters
                        [Obj, StageResult] = Obj.fitPar(InputValues, CurrentObs, ...
                            'CostArgs', CurrentCostArgs, ...
                            'X', CurrentX, 'Y', CurrentY, ...
                            'FitTransmission', true, ...
                            'FitPosition', false, ...
                            'SigmaClip', SigmaClip, ...
                            'SigmaThresh', SigmaThresh, ...
                            'SigmaIter', SigmaIter, ...
                            'SigmaClipMethod', SigmaClipMethod, ...
                            'SigmaStdFunc', SigmaStdFunc, ...
                            'MinCalibrators', MinCalibrators, ...
                            'OptimizationSequence', Stages(IStage), ...
                            'OptimOptions', OptimOpts, ...
                            'UseTypicalX', Args.UseTypicalX, ...
                            'CollectCalibTrajectory', Args.CollectCalibTrajectory, ...
                            'Verbose', Args.Verbose);
                    end
                end

                % Update current data after sigma clipping using KeepMask from fitPar
                if StageResult.NumClipped > 0
                    % Use KeepMask directly from fitPar result (no recomputation needed)
                    StageKeepMask = StageResult.KeepMask;

                    % Update GlobalKeepMask at original indices
                    ClippedInStage = ~StageKeepMask;
                    GlobalKeepMask(CurrentIndices(ClippedInStage)) = false;
                    CurrentIndices = CurrentIndices(StageKeepMask);

                    if Args.Verbose
                        fprintf('  Propagating clipped data: keeping %d/%d observations\n', ...
                                sum(StageKeepMask), length(StageKeepMask));
                    end

                    % Update datasets for next stage
                    CurrentObs = CurrentObs(StageKeepMask);
                    if ~isempty(CurrentX)
                        CurrentX = CurrentX(StageKeepMask);
                        CurrentY = CurrentY(StageKeepMask);
                    end

                    % Update WeightMatrix, PrecomputedMagErr, and PrecomputedSpecFluxMatrix if present (for TransmissionMode)
                    Idx = find(strcmp(CurrentCostArgs(1:2:end), 'WeightMatrix'));
                    if ~isempty(Idx)
                        CurrentCostArgs{2*Idx} = CurrentCostArgs{2*Idx}(:, StageKeepMask);
                    end
                    Idx = find(strcmp(CurrentCostArgs(1:2:end), 'PrecomputedMagErr'));
                    if ~isempty(Idx) && ~isempty(CurrentCostArgs{2*Idx})
                        CurrentCostArgs{2*Idx} = CurrentCostArgs{2*Idx}(StageKeepMask);
                    end
                    Idx = find(strcmp(CurrentCostArgs(1:2:end), 'PrecomputedSpecFluxMatrix'));
                    if ~isempty(Idx) && ~isempty(CurrentCostArgs{2*Idx})
                        CurrentCostArgs{2*Idx} = CurrentCostArgs{2*Idx}(:, StageKeepMask);
                    end
                    CurrentCostArgs = slicePerSourceAtm(CurrentCostArgs, StageKeepMask);
                end

                % Post-fit Norm -> kx0 redistribution (opt-in per stage).
                % When Stage.PostFitAbsorbNormToKx0 is true and the fit
                % moved Norm away from 1, shift kx0 by 2.5*log10(Norm) so
                % the (Norm, kx0) split is the mathematically-equivalent
                % pair (Norm, kx0 + Delta). Total flux prediction is
                % bit-identical (Norm and Tran2D DC add in mag space);
                % residuals unchanged. Useful for recipes that fit Norm
                % in a nonlinear stage without a subsequent Tran2D refit
                % (e.g. LAST_Joint_1Iter). Guarded by isfield so recipes
                % that don't declare the flag default to no-op.
                if isfield(Stages(IStage), 'PostFitAbsorbNormToKx0') && ...
                        Stages(IStage).PostFitAbsorbNormToKx0 && ...
                        Obj.UseTran2D && ~isempty(Obj.Tran2DObj)
                    AllFunParPost = Obj.getAllFunPar();
                    NormIdxPost   = find(strcmp(AllFunParPost.Name, 'Norm'), 1);
                    if ~isempty(NormIdxPost)
                        NormFitted = AllFunParPost.Val(NormIdxPost);
                        if isfinite(NormFitted) && NormFitted > 0 && NormFitted ~= 1
                            DeltaMag = 2.5 * log10(NormFitted);
                            Obj.Tran2DObj.ParX(1) = Obj.Tran2DObj.ParX(1) + DeltaMag;
                            if Args.Verbose
                                fprintf('  [PostFitAbsorbNormToKx0] Norm=%.4f -> kx0 shifted by +%.4f mag\n', ...
                                    NormFitted, DeltaMag);
                            end
                        end
                    end
                end

                % Store stage results (after updating GlobalKeepMask)
                FitResult(IStage).StageName = StageName;
                FitResult(IStage).Method = Method;
                FitResult(IStage).Cost = StageResult.Cost;
                FitResult(IStage).RMS = StageResult.RMS;
                FitResult(IStage).Residuals = StageResult.Residuals;
                FitResult(IStage).WeightedResiduals = StageResult.WeightedResiduals;  % For weighted fitting reference
                FitResult(IStage).NCalUsed = StageResult.NCalUsed;
                FitResult(IStage).NumClipped = NCalUsedInitial - sum(GlobalKeepMask);  % Cumulative clipped
                FitResult(IStage).KeepMask = GlobalKeepMask;  % Cumulative mask relative to original
                FitResult(IStage).IsFieldCorrection = IsFieldCorrectionStage;
                FitResult(IStage).Chi2 = StageResult.Chi2;
                FitResult(IStage).DOF = StageResult.DOF;
                FitResult(IStage).MagErr = StageResult.MagErr;  % Magnitude errors from error propagation
                FitResult(IStage).PredictedFlux = StageResult.PredictedFlux;  % Model-predicted flux
                % Did this stage's clipping hit the MinCalibrators floor? The
                % per-stage flag comes from fitPar; the outer-clip loop below
                % ORs its own floor abort into every stage, so the caller can
                % test any([FitResult.BelowMinCalibrators]) regardless of which
                % clipping path fired (issue #1381).
                if isfield(StageResult, 'BelowMinCalibrators')
                    FitResult(IStage).BelowMinCalibrators = StageResult.BelowMinCalibrators;
                else
                    FitResult(IStage).BelowMinCalibrators = false;
                end

                % Translate per-iter snapshots from stage-entry local frame
                % to the global (original SourceData) frame, and stamp
                % StageIndex / StageName / OuterIter. StageEntryIndices
                % captured above maps stage-entry positions to original
                % SourceData rows. Residuals/PredictedFlux/MagErr arrive
                % length(stage-entry); we scatter them into NCalUsedInitial
                % slots — calibrators not in this stage's entry pool
                % (i.e. clipped in earlier stages) stay NaN.
                if Args.CollectCalibTrajectory && isfield(StageResult, 'IterSnapshots') && ~isempty(StageResult.IterSnapshots)
                    Snaps = StageResult.IterSnapshots;
                    for k = 1:numel(Snaps)
                        LocalKeep = Snaps(k).KeepMask;
                        GlobalKeep = false(NCalUsedInitial, 1);
                        GlobalKeep(StageEntryIndices(LocalKeep)) = true;
                        % Scatter rolling-buffer arrays into global frame.
                        GlobalResid = nan(NCalUsedInitial, 1);
                        GlobalPF    = nan(NCalUsedInitial, 1);
                        GlobalME    = nan(NCalUsedInitial, 1);
                        GlobalResid(StageEntryIndices) = Snaps(k).Residuals;
                        GlobalPF(StageEntryIndices)    = Snaps(k).PredictedFlux;
                        GlobalME(StageEntryIndices)    = Snaps(k).MagErr;
                        Snaps(k).KeepMask      = GlobalKeep;
                        Snaps(k).Residuals     = GlobalResid;
                        Snaps(k).PredictedFlux = GlobalPF;
                        Snaps(k).MagErr        = GlobalME;
                        Snaps(k).StageIndex = IStage;
                        Snaps(k).StageName  = StageName;
                        Snaps(k).OuterIter  = OuterIter;
                    end
                    FitResult(IStage).IterSnapshots = Snaps;
                else
                    FitResult(IStage).IterSnapshots = [];
                end

                if Args.Verbose
                    fprintf('Stage complete: RMS=%.4f mag, NCalUsed=%d\n', ...
                            StageResult.RMS, StageResult.NCalUsed);
                    fprintf('\n');
                end
            end
            % End of stage loop

                % --- Accumulate this outer iter's stage results ---
                % Tag each entry with OuterIter (broadcast scalar to all
                % stages of the current FitResult), then append.
                if ~isempty(FitResult)
                    [FitResult.OuterIter] = deal(OuterIter);
                    if isempty(AllOuterStages)
                        AllOuterStages = FitResult;
                    else
                        AllOuterStages = [AllOuterStages, FitResult]; %#ok<AGROW>
                    end
                end

                % --- Per-iter sigma clip on final stage residuals (Recipe) ---
                % Driven by IterOverrides(OuterIter).PostIterClipSigma (NaN/[]
                % => no clip this iter). Method / StdFunc come from the same
                % override. Legacy callers (without a Recipe) have a Recipe
                % built for them by fitMultiStage_normaliseRecipe from
                % OuterSigmaClip / OuterSigmaThresh / OuterStdFunc, so behavior
                % for them is preserved exactly.
                ClipSigma  = NaN;
                ClipMethod = 'median';
                ClipStdFunc = 'mad_std';
                if isfield(CurOverride,'PostIterClipSigma')
                    ClipSigma = CurOverride.PostIterClipSigma;
                end
                if isfield(CurOverride,'PostIterClipMethod') && ~isempty(CurOverride.PostIterClipMethod)
                    ClipMethod = CurOverride.PostIterClipMethod;
                end
                if isfield(CurOverride,'PostIterClipStdFunc') && ~isempty(CurOverride.PostIterClipStdFunc)
                    ClipStdFunc = CurOverride.PostIterClipStdFunc;
                end
                if ~isfinite(ClipSigma) || ClipSigma <= 0
                    if IsLegacyShape && OuterIter == NumOuterIter
                        break
                    end
                    continue
                end
                if isempty(FitResult) || isempty(FitResult(end).Residuals)
                    break
                end
                FinalResiduals = FitResult(end).Residuals;
                [OuterOutMask, ~] = tools.math.stat.sigmaClip(FinalResiduals, ...
                    ClipSigma, 'Method', ClipMethod, 'StdFunc', ClipStdFunc);
                NewClipped = sum(OuterOutMask);

                PrevTotalClipped = NCalUsedInitial - sum(GlobalKeepMask);
                Converged = IsLegacyShape && NewClipped < Args.OuterMinNewClipped;
                OuterClipHistory(end+1) = struct( ...
                    'Iter', OuterIter, ...
                    'RMS', sqrt(mean(FinalResiduals.^2)), ...
                    'NewClipped', NewClipped, ...
                    'TotalClipped', PrevTotalClipped + NewClipped, ...
                    'Converged', Converged); %#ok<AGROW>

                if Args.Verbose
                    fprintf('Outer iter %d: RMS=%.4f, NewClipped=%d, Converged=%d\n', ...
                            OuterIter, OuterClipHistory(end).RMS, NewClipped, Converged);
                end

                if IsLegacyShape && Converged
                    break
                end

                % Project local outliers (relative to current survivors) into GlobalKeepMask.
                ProposedGKM = GlobalKeepMask;
                ProposedGKM(CurrentIndices(OuterOutMask)) = false;

                % Floor check: if removing these outliers would drop below
                % MinCalibrators, abort the outer loop without applying.
                if belowCalibFloor(sum(ProposedGKM), Args.MinCalibrators)
                    for IfrFloor = 1:numel(FitResult)
                        FitResult(IfrFloor).BelowMinCalibrators = true;
                    end
                    if Args.Verbose
                        fprintf('  Outer-clip iter %d would drop below MinCalibrators=%d; aborting outer loop\n', ...
                                OuterIter, Args.MinCalibrators);
                    end
                    break
                end
                GlobalKeepMask = ProposedGKM;
            end
            % End of outer loop

            % Attach OuterClipHistory to FitResult(1) (broadcast as [] to other elements)
            if ~isempty(FitResult)
                FitResult(1).OuterClipHistory = OuterClipHistory;
                if ~isempty(AllOuterStages)
                    FitResult(1).AllOuterStages = AllOuterStages;
                end
            end

            % Fit quality of the object: that of the last stage. Only fitPar of a
            % single nonlinear stage sets it, so after a linear last stage it
            % would be that of an earlier stage (#1567).
            if ~isempty(FitResult) && ~isempty(FitResult(end).Residuals)
                Obj.RMS  = sqrt(mean(FitResult(end).Residuals.^2));
                Obj.Chi2 = FitResult(end).Chi2;
                Obj.DOF  = FitResult(end).DOF;
            end

            if Args.Verbose
                fprintf('Transmission optimization complete\n\n');
            end
        end
    end

end

% =====================================================================
% File-scope local helpers used by the NONLIN_FC stage of fitMultiStage.
% =====================================================================

function r = localNonlinFCCost(fv, ObjH, InputValues, ObsLocal, CostArgsLocal, XLocal, YLocal)
    % Cost wrapper for lsqnonlin: free vector fv carries [kx0, kx, kx2, kx3,
    % kx4, ky, ky2, ky3, ky4, kxy_raw]. The 10th slot is squared and sign-flipped
    % into Tran2DObj.ParX(10) = -kxy_raw^2 so the effective MATLAB cross-coef
    % is always <= 0 (mirroring Simone's kxy_S^2 >= 0 after sign flip).
    %
    % ObjH is a handle reference to the CompositeFun; mutating Tran2DObj.ParX
    % here is observed by costFun (which evaluates the model with the new ParX).
    Eff = fv(:).';
    Eff(end) = -fv(end)^2;
    ObjH.Tran2DObj.ParX = Eff;
    [WeightedRes, ~, ~, ~, ~] = ObjH.costFun(InputValues, ObsLocal, ...
        CostArgsLocal{:}, 'X', XLocal, 'Y', YLocal);
    r = WeightedRes(:);
end

function CostArgsOut = localDownsampleCostArgs(CostArgsIn, KeepRows)
    % Drop clipped calibrators from the per-source CostArgs entries used by
    % TransmissionMode. WeightMatrix is [N_SpecWvl x N_obs] and
    % PrecomputedSpecFluxMatrix is [N_input x N_obs] — the calibrator
    % index is the SECOND dim, so both are sliced on columns. The two
    % vector entries (PrecomputedMagErr, PerSourceZenithAngles) are
    % sliced as 1-D index masks. Mirrors the orientations used by the
    % post-stage downsample block in fitMultiStage.
    CostArgsOut = CostArgsIn;
    Idx = find(strcmp(CostArgsOut(1:2:end), 'WeightMatrix'));
    if ~isempty(Idx) && ~isempty(CostArgsOut{2*Idx})
        CostArgsOut{2*Idx} = CostArgsOut{2*Idx}(:, KeepRows);
    end
    Idx = find(strcmp(CostArgsOut(1:2:end), 'PrecomputedMagErr'));
    if ~isempty(Idx) && ~isempty(CostArgsOut{2*Idx})
        CostArgsOut{2*Idx} = CostArgsOut{2*Idx}(KeepRows);
    end
    Idx = find(strcmp(CostArgsOut(1:2:end), 'PrecomputedSpecFluxMatrix'));
    if ~isempty(Idx) && ~isempty(CostArgsOut{2*Idx})
        CostArgsOut{2*Idx} = CostArgsOut{2*Idx}(:, KeepRows);
    end
    CostArgsOut = slicePerSourceAtm(CostArgsOut, KeepRows);
end

% =====================================================================
% Slice all per-source atmospheric arg vectors (PerSourceZenithAngles,
% PerSourcePWV_cm, PerSourceTauAod500, PerSourceCenter_Ang) by the same
% index / mask. Called at every site where costFun's local calibrator
% subset shrinks (inner sigma clip, outer clip, stage entry) so the
% four vectors stay aligned with the survivor set.
% =====================================================================
function CA = slicePerSourceAtm(CA, KeepIdx)
    Names = {'PerSourceZenithAngles', 'PerSourcePWV_cm', ...
             'PerSourceTauAod500',    'PerSourceCenter_Ang'};
    for k = 1:numel(Names)
        Idx = find(strcmp(CA(1:2:end), Names{k}), 1);
        if ~isempty(Idx) && ~isempty(CA{2*Idx})
            CA{2*Idx} = CA{2*Idx}(KeepIdx);
        end
    end
end

% =====================================================================
% Recipe normaliser: turn legacy struct-array OptSeq + legacy outer args
% (OuterMaxIter, OuterSigmaClip, WeightedOuterIters, ...) into a uniform
% (Stages, NumRepeats, IterOverrides) triple, OR accept a Recipe-shaped
% scalar struct directly. Recipe + non-default legacy args is a hard error.
% =====================================================================
function [Stages, NumRepeats, IterOverrides, IsLegacyShape] = ...
        fitMultiStage_normaliseRecipe(OptSeqInput, Args)
    IsRecipe = isscalar(OptSeqInput) && isstruct(OptSeqInput) && ...
               isfield(OptSeqInput, 'Stages');

    if IsRecipe
        % Hard-deprecate: reject co-supplied legacy outer args.
        ConflictMsg = '';
        if ~isempty(Args.WeightedOuterIters)
            ConflictMsg = [ConflictMsg, 'WeightedOuterIters '];
        end
        if Args.OuterSigmaClip
            ConflictMsg = [ConflictMsg, 'OuterSigmaClip=true '];
        end
        if isfield(Args, 'OuterMaxIter') && Args.OuterMaxIter ~= 5
            ConflictMsg = [ConflictMsg, 'OuterMaxIter '];
        end
        if ~isempty(ConflictMsg)
            error('CompositeFun:fitMultiStage:LegacyArgsWithRecipe', ...
                ['Recipe-shaped OptSeq was supplied alongside legacy outer ', ...
                 'args (%s). Drop the legacy args; the Recipe carries ', ...
                 'iteration count, weighting, and clipping policy via ', ...
                 'NumRepeats + IterOverrides.'], strtrim(ConflictMsg));
        end

        Stages = OptSeqInput.Stages;
        if isfield(OptSeqInput, 'NumRepeats')
            NumRepeats = max(1, OptSeqInput.NumRepeats);
        else
            NumRepeats = 1;
        end
        if isfield(OptSeqInput, 'IterOverrides') && ~isempty(OptSeqInput.IterOverrides)
            IterOverrides = OptSeqInput.IterOverrides;
            if numel(IterOverrides) ~= NumRepeats
                error('CompositeFun:fitMultiStage:IterOverridesLength', ...
                    'Recipe.IterOverrides has %d entries but NumRepeats=%d.', ...
                    numel(IterOverrides), NumRepeats);
            end
        else
            IterOverrides = repmat(fitMultiStage_emptyOverride(), 1, NumRepeats);
        end
        IsLegacyShape = false;
    else
        % Legacy struct-array OptSeq: synthesize a Recipe from outer args.
        Stages = OptSeqInput;
        if Args.OuterSigmaClip
            NumRepeats = max(1, Args.OuterMaxIter);
        else
            NumRepeats = 1;
        end
        IterOverrides = repmat(fitMultiStage_emptyOverride(), 1, NumRepeats);
        % WeightedOuterIters: per-iter Weighting toggle
        if ~isempty(Args.WeightedOuterIters)
            WOI = logical(Args.WeightedOuterIters);
            if numel(WOI) ~= NumRepeats
                error('CompositeFun:fitMultiStage:WeightedOuterItersLength', ...
                    ['WeightedOuterIters has length %d but expected %d ', ...
                     '(matches OuterMaxIter when OuterSigmaClip is on, 1 otherwise).'], ...
                    numel(WOI), NumRepeats);
            end
            for K = 1:NumRepeats
                if ~WOI(K)
                    IterOverrides(K).WeightingMode = 'none';
                end
            end
        end
        % OuterSigmaClip => apply clip every iter using OuterSigmaThresh / OuterStdFunc.
        if Args.OuterSigmaClip
            for K = 1:NumRepeats
                IterOverrides(K).PostIterClipSigma  = Args.OuterSigmaThresh;
                IterOverrides(K).PostIterClipMethod = 'median';
                IterOverrides(K).PostIterClipStdFunc = Args.OuterStdFunc;
            end
        end
        IsLegacyShape = true;
    end
end

function E = fitMultiStage_emptyOverride()
    % Default per-iter override slot: inherit weighting, no post-iter clip.
    E = struct('WeightingMode', 'inherit', ...
               'PostIterClipSigma', NaN, ...
               'PostIterClipMethod', 'median', ...
               'PostIterClipStdFunc', 'mad_std', ...
               'StageOverrides', []);
end

function TF = atOrBelowCalibFloor(N, MinCalibrators)
    % True when the surviving calibrator set has already reached the floor, so
    % no further clipping should be attempted. MinCalibrators<=0 disables the
    % floor entirely. Single definition shared by every clipping stage: the
    % condition used to be spelled out at seven separate sites, which is how
    % the floor came to be applied inconsistently (issue #1381).
    TF = MinCalibrators > 0 && N <= MinCalibrators;
end

function TF = belowCalibFloor(NRemaining, MinCalibrators)
    % True when applying the proposed clip would leave fewer calibrators than
    % the floor. Counterpart of atOrBelowCalibFloor, for the "would this step
    % breach it?" question rather than "are we already there?".
    TF = MinCalibrators > 0 && NRemaining < MinCalibrators;
end
