function tests = test_pixBoundries
    % Pins current error-by-design behavior for pixBoundries.
    %
    % pixBoundries is known broken (always errors); use healpixVertices.
    % This test documents existing behavior; it is NOT desired behavior.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testPixBoundriesAlwaysErrors(testCase)
    % pixBoundries immediately errors with 'Likely not correct'.
    NSide = 16;
    Pix = 197;
    testCase.verifyError( ...
        @() celestial.healpix.pixBoundries(NSide, Pix, 'nested'), ...
        ?MException);
end

