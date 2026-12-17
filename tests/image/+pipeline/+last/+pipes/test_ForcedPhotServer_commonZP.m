function tests = test_ForcedPhotServer_commonZP
    % Unit test for the flux with a common zero point in ForcedPhotServer/selectObservations.
    %   The DB is replaced by a structure which returns prepared tables.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testFluxOfConstantStar(testCase)
    % a star of constant magnitude, observed with different zero points
    Mag     = 17;
    ZP      = [24.2; 24.8; 25; 25.5; 25.9];
    Request = table(1, 7, 'VariableNames',{'user_id','request_id'});
    Phot    = table(2461000+(1:5).'./100, 10.^(0.4.*(ZP-Mag)), ZP, 50.*ones(5,1), 'VariableNames',{'jd','flux_psf','zp','s'});

    Server              = pipeline.last.pipes.ForcedPhotServer(struct('query',[]));
    Server.TableRequest = 'requests';
    Server.TableOutput  = 'output';
    Server.DB           = struct('query',@(Query) selectTable(Query, Request, Phot));

    [Tobs, Tbin] = Server.selectObservations('UserID',1, 'RequestID',7);
    testCase.verifyEqual(Tobs.flux_psf_corr, 10.^(0.4.*(25-Mag)).*ones(5,1), 'RelTol',1e-9, 'The flux must not depend on the zero point.');
    testCase.verifyEqual(Tbin.Mag, Mag, 'AbsTol',1e-6, 'Wrong magnitude of the binned flux.');

    Tobs = Server.selectObservations('UserID',1, 'RequestID',7, 'AddCalibFluxZP',23);
    testCase.verifyEqual(Tobs.flux_psf_corr, 10.^(0.4.*(23-Mag)).*ones(5,1), 'RelTol',1e-9, 'Wrong flux for another common zero point.');
end

%% Helpers

function Result = selectTable(Query, Request, Phot)
    % return the table which is named in the query
    if contains(Query, 'FROM requests')
        Result = Request;
    else
        Result = Phot;
    end
end
