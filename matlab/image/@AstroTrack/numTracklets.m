function n = numTracklets(S)
% just return the number of tracklets in each track (for arrays of
% AstroTracks)
    N=numel(S);
    n=zeros(1,N);
    for i=1:N
        n(i)=numel(S(i).Streaklets);
    end
end

