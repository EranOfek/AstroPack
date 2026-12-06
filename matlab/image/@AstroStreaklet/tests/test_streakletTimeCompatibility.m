function test_streakletTimeCompatibility()
% Small deterministic regression test for AstroStreak time compatibility.
% Run after adding AstroPack and its dependencies to the MATLAB path.
%
% A(1) is the reference track: 0--1 deg during seconds 0--10, moving at
% 0.1 deg/s. A(2) is its later continuation. A(3) has the same sky segment
% at a time inconsistent with that motion. A(4) is A(2) with endpoints stored
% in reverse order. Equal row values deliberately remove rolling-shutter
% offsets here; the helper still requires Y and ExtentIndices to be populated.

    JD0 = 2460000.5;
    startSeconds = [0 15 100 15];
    ra = [0 1; 1.5 2.5; 1.5 2.5; 2.5 1.5];

    A(4) = AstroStreaklet();
    for i = 1:4
        A(i).RAExtremes = ra(i,:);
        A(i).DecExtremes = [0 0];
        A(i).JD = JD0 + [startSeconds(i),startSeconds(i)+10]/86400;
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

    [compatible,d1,d2] = A(1).streakletTimeCompatibility(A(1));
    assert(compatible && d1 == 0 && d2 == 0, ...
        'Identical streaklets should be compatible with ambiguous directions.');

    fprintf('streakletTimeCompatibility tests passed.\n');
end
