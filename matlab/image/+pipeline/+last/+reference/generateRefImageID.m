function [Obj, ID] = generateRefImageID(Obj, JD)
    % Generate the unique ID of reference images and write it to the header keyword ID_REF
    %     The ID is a 64-bit integer (issue #1555):
    %       ID_REF = REFID * 2^32 + T
    %     where REFID (header keyword) is the number of the area in the reference
    %     grid, and T is the build time in seconds since 2020-01-01 00:00:00 UTC.
    %     Each area and each build of the same area have a different ID, also when
    %     they are made from the same epochs. The IDs sort by the area and then by
    %     the build time. T is valid until 2156.
    %     An image without REFID (an ad hoc sky point) gets REFID = 0 in the ID.
    %     The ID is written as a string, as the other image IDs.
    %     To decode: REFID = bitshift(ID,-32), T = bitand(ID, uint64(2^32-1)).
    % Input  : - An AstroImage (or AstroHeader) array of reference images.
    %          - Build time, JD in UTC: a scalar, or one value per image.
    %            If empty, use the current time. Default is [].
    % Output : - The input object with the updated header.
    %          - An array of the IDs (uint64), one per image.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [RefImage, ID] = pipeline.last.reference.generateRefImageID(RefImage);

    arguments
        Obj
        JD      = [];
    end

    JD0 = 2458849.5;   % 2020-01-01 00:00:00 UTC

    if isempty(JD)
        JD = posixtime(datetime('now', 'TimeZone','UTC'))./86400 + 2440587.5;
    end
    if isscalar(JD)
        JD = repmat(JD, size(Obj));
    end

    % the first field is in the lowest bits
    FormatSt = struct('Key',    {'JD', 'REFID'}, ...
                      'BitNum', {32, 32}, ...
                      'Fun',    {@(X) round((X - JD0).*86400), ...
                                 @(X) tools.array.replace(X, NaN, 0)});

    [Obj, ID] = imProc.db.generateImageID(Obj, 'KeyID','ID_REF', 'FormatSt',FormatSt, 'JD',JD);
end
