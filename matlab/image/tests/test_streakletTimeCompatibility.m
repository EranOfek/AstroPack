function test_streakletTimeCompatibility()
% Small deterministic regression test for AstroStreak time compatibility.
% Run after adding AstroPack and its dependencies to the MATLAB path.
%
% The four streaklets are: a reference track, a valid later continuation,
% the same later segment at an incompatible time, and the valid continuation
% with its endpoint order reversed.

    RAD = 180/pi;
    JD0 = 2460000.5;
    offsets = [0 15 100 15]; % start time in seconds from JD0
    endpoints = [0 1; 1.5 2.5; 1.5 2.5; 2.5 1.5];

    A(4) = AstroStreak();
    for i = 1:4
        A(i).RAExtremes = endpoints(i,:);
        A(i).DecExtremes = [0 0];
        A(i).JD = JD0 + [offsets(i), offsets(i)+10]/86400;
        % Required by computeAngSpeed for rolling-shutter endpoint times.
        % Equal rows make the correction common to both endpoints.
        A(i).Y = [1 1];
        A(i).ExtentIndices = [1 2];
        A(i).Yoffset = 0;
        A(i).IsEdge = [false false];
    end

    C = false(numel(A));
    for i = 1:numel(A)
        for j = 1:numel(A)
            C(i,j) = A(i).streakletTimeCompatibility(A(j));
        end
    end

    expected = logical([ ...
        1 1 0 1; ...
        1 1 0 1; ...
        0 0 1 0; ...
        1 1 0 1]);
    assert(isequal(C,expected), ...
        'streakletTimeCompatibility incidence matrix differs from expected.');

    % Identical observations are compatible, but their traversal direction
    % is ambiguous and must not be written back as a zero-speed update.
    [compatible,d1,d2] = A(1).streakletTimeCompatibility(A(1));
    assert(compatible && d1 == 0 && d2 == 0, ...
        'Identical streaklets should be compatible with ambiguous directions.');

    fprintf('streakletTimeCompatibility tests passed.\n');
end
