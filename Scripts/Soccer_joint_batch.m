clear; clc; close all;

%% --------- SETTINGS ----------
path   = 'E:\Xiong\Biomech\D_CO_Data\pky\soccer_joint_analogy\Dataset_Open\2017461windows';
cd(path);

posXlsx   = "position.xlsx";      % columns: player_id, player_position
outDir    = "out";
pad       = 5;

snapFrameMode = "middle";         % "middle" or "first" or "last"
useDetectedOnly = true;           % use only detected players to compute COM

if ~isfolder(outDir), mkdir(outDir); end

% Groups you requested
grpBack  = ["LB","LCB","CB","RCB","RB", ...      % back4/back3
            "LWB","RWB"];                        % wingbacks count as defense in many setups

grpMid   = ["DM","LDM","RDM","CM","LCM","RCM", ...   % central mids / pivots
            "LM","RM", ...                            % wide mids
            "AM","LAM","RAM"];                        % attacking mids

grpFront = ["CF","ST", ...                        % striker
            "LW","RW", ...                         % wingers
            "LF","RF"];                            % inside forwards

%% ---------- Read position map once ----------
assert(isfile(posXlsx), "Mapping file not found: %s", posXlsx);
Tpos = readtable(posXlsx);

needCols = ["player_id","player_position"];
if ~all(ismember(needCols, string(Tpos.Properties.VariableNames)))
    error("position.xlsx must contain columns: player_id, player_position");
end

Tpos.player_id       = string(Tpos.player_id);
Tpos.player_position = string(Tpos.player_position);

% Keep unique mapping per player_id (first occurrence)
[~, ia] = unique(Tpos.player_id, 'stable');
Tpos = Tpos(ia,:);

posMap = containers.Map(Tpos.player_id, Tpos.player_position);

%% ---------- Batch loop over JSON files ----------
files = dir("attack_*.json");
assert(~isempty(files), "No attack_*.json found in: %s", path);

ALL = table();  % master table

fprintf("Found %d attacks.\n", numel(files));

for f = 1:numel(files)
    jsonFile = string(files(f).name);
    fprintf("\n[%d/%d] Processing %s\n", f, numel(files), jsonFile);

    try
        [Tout, pngOut, csvOut] = process_one_attack(jsonFile, posMap, grpBack, grpMid, grpFront, outDir, pad, snapFrameMode, useDetectedOnly);
        ALL = [ALL; Tout]; %#ok<AGROW>
        fprintf("  saved: %s\n  saved: %s\n", csvOut, pngOut);
    catch ME
        warning("FAILED %s: %s", jsonFile, ME.message);
    end
end

%% ---------- Save master ----------
masterCSV = fullfile(outDir, "all_attacks_teamCOM_angle.csv");
writetable(ALL, masterCSV);
fprintf("\nDONE.\nMaster table saved: %s\n", masterCSV);

%% ============================================================
function [Tout, pngOut, csvOut] = process_one_attack(jsonFile, posMap, grpBack, grpMid, grpFront, outDir, pad, snapFrameMode, useDetectedOnly)

txt = fileread(jsonFile);
S = jsondecode(txt);

meta   = S.meta;
frames = S.frames;
nF = numel(frames);
assert(nF > 0, "No frames found in JSON.");

unwrap = @(v) local_unwrap(v);

% ---- meta fields ----
attack_id    = "";
attack_side  = "";
success_shot = NaN;
success_goal = NaN;

if isstruct(meta)
    if isfield(meta,"attack_id"),    attack_id    = string(unwrap(meta.attack_id)); end
    if isfield(meta,"team"),         attack_side  = string(unwrap(meta.team));      end
    if isfield(meta,"success_shot"), success_shot = logical(unwrap(meta.success_shot)); end
    if isfield(meta,"success_goal"), success_goal = logical(unwrap(meta.success_goal)); end
end

% defense side
if attack_side == "home team"
    defend_side = "away team";
elseif attack_side == "away team"
    defend_side = "home team";
else
    error("Unexpected meta.team value: %s", attack_side);
end

% ---- Build tidy tables (players + ball) ----
players = struct('frame',{},'period',{},'player_id',{},'team_side',{},'is_detected',{},'x',{},'y',{},'position',{});
ball    = struct('frame',{},'period',{},'x',{},'y',{});

pCount = 0; bCount = 0;

for i = 1:nF
    fr = frames(i);
    fID = double(unwrap(fr.frame));
    per = double(unwrap(fr.period));

    % ball
    bCount = bCount + 1;
    ball(bCount).frame  = fID;
    ball(bCount).period = per;
    ball(bCount).x      = double(unwrap(fr.ball.x_att));
    ball(bCount).y      = double(unwrap(fr.ball.y_att));

    % players
    pls = fr.players;
    for j = 1:numel(pls)
        pl = pls(j);
        pid = string(unwrap(pl.player_id));

        pos = "";
        if isKey(posMap, pid), pos = posMap(pid); end

        pCount = pCount + 1;
        players(pCount).frame       = fID;
        players(pCount).period      = per;
        players(pCount).player_id   = pid;
        players(pCount).team_side   = string(unwrap(pl.team_side));
        players(pCount).is_detected = logical(unwrap(pl.is_detected));
        players(pCount).x           = double(unwrap(pl.x_att));
        players(pCount).y           = double(unwrap(pl.y_att));
        players(pCount).position    = pos;
    end
end

P = struct2table(players);
B = sortrows(struct2table(ball), "frame");

frameIDs = unique(B.frame);
frameIDs = sort(frameIDs);
nT = numel(frameIDs);

% choose snapFrame
switch snapFrameMode
    case "middle"
        snapFrame = frameIDs(round(nT/2));
    case "first"
        snapFrame = frameIDs(1);
    case "last"
        snapFrame = frameIDs(end);
    otherwise
        snapFrame = frameIDs(round(nT/2));
end

% ---- plot limits ----
xmin = min([min(P.x,[],'omitnan'), min(B.x,[],'omitnan')]) - pad;
xmax = max([max(P.x,[],'omitnan'), max(B.x,[],'omitnan')]) + pad;
ymin = min([min(P.y,[],'omitnan'), min(B.y,[],'omitnan')]) - pad;
ymax = max([max(P.y,[],'omitnan'), max(B.y,[],'omitnan')]) + pad;

% ---- prealloc ----
attack_back  = nan(nT,2);
attack_mid   = nan(nT,2);
attack_front = nan(nT,2);
attack_angle = nan(nT,1);

def_back  = nan(nT,2);
def_mid   = nan(nT,2);
def_front = nan(nT,2);
def_angle = nan(nT,1);

ball_xy = nan(nT,2);
periods = nan(nT,1);

for t = 1:nT
    fID = frameIDs(t);

    curP = P(P.frame == fID, :);
    curB = B(B.frame == fID, :);

    periods(t)   = curB.period(1);
    ball_xy(t,:) = [curB.x(1), curB.y(1)];

    % ATTACK team
    A = curP(curP.team_side == attack_side, :);
    if useDetectedOnly, A = A(A.is_detected,:); end
    attack_back(t,:)  = local_groupCOM(A, grpBack);
    attack_mid(t,:)   = local_groupCOM(A, grpMid);
    attack_front(t,:) = local_groupCOM(A, grpFront);
    attack_angle(t)   = local_angleDeg(attack_back(t,:), attack_mid(t,:), attack_front(t,:));

    % DEFENSE team
    D = curP(curP.team_side == defend_side, :);
    if useDetectedOnly, D = D(D.is_detected,:); end
    def_back(t,:)  = local_groupCOM(D, grpBack);
    def_mid(t,:)   = local_groupCOM(D, grpMid);
    def_front(t,:) = local_groupCOM(D, grpFront);
    def_angle(t)   = local_angleDeg(def_back(t,:), def_mid(t,:), def_front(t,:));
end

% ---- output table ----
Tout = table;
Tout.attack_file   = repmat(jsonFile, nT, 1);
Tout.attack_id     = repmat(attack_id, nT, 1);
Tout.attack_side   = repmat(attack_side, nT, 1);
Tout.defense_side  = repmat(defend_side, nT, 1);
Tout.success_shot  = repmat(logical(success_shot), nT, 1);
Tout.success_goal  = repmat(logical(success_goal), nT, 1);

Tout.frame  = frameIDs;
Tout.period = periods;

Tout.ball_x = ball_xy(:,1);
Tout.ball_y = ball_xy(:,2);

Tout.attack_back_x  = attack_back(:,1);
Tout.attack_back_y  = attack_back(:,2);
Tout.attack_mid_x   = attack_mid(:,1);
Tout.attack_mid_y   = attack_mid(:,2);
Tout.attack_front_x = attack_front(:,1);
Tout.attack_front_y = attack_front(:,2);
Tout.attack_angle_deg = attack_angle;

Tout.def_back_x  = def_back(:,1);
Tout.def_back_y  = def_back(:,2);
Tout.def_mid_x   = def_mid(:,1);
Tout.def_mid_y   = def_mid(:,2);
Tout.def_front_x = def_front(:,1);
Tout.def_front_y = def_front(:,2);
Tout.def_angle_deg = def_angle;

% ---- save per-attack csv ----
safeID = attack_id;
if safeID == "" || safeID == "NaN"
    [~, base, ~] = fileparts(jsonFile);
    safeID = string(base);
end

csvOut = fullfile(outDir, sprintf("%s_teamCOM_angle.csv", safeID));
writetable(Tout, csvOut);

% ---- visualize one frame ----
tSnap = find(frameIDs == snapFrame, 1, 'first');
curAll = P(P.frame == snapFrame, :);

fig = figure('Color','w','Position',[80 80 1200 700]);
hold on; grid on; axis equal;
xlim([xmin xmax]); ylim([ymin ymax]);
xlabel('x_att'); ylabel('y_att');

title(sprintf("%s | frame %d | attack=%s (shot=%d goal=%d)", ...
    safeID, snapFrame, attack_side, success_shot, success_goal));

% players
Aall = curAll(curAll.team_side == attack_side,:);
Dall = curAll(curAll.team_side == defend_side,:);

scatter(Aall.x, Aall.y, 60, 'filled', 'DisplayName',"attack players");
scatter(Dall.x, Dall.y, 60, 'filled', 'DisplayName',"defense players");

% ball
bRow = B(B.frame == snapFrame, :);
scatter(bRow.x(1), bRow.y(1), 180, '*', 'LineWidth', 1.6, 'DisplayName',"ball");

% COMs at snap
Ab = attack_back(tSnap,:); Am = attack_mid(tSnap,:); Af = attack_front(tSnap,:);
Db = def_back(tSnap,:);    Dm = def_mid(tSnap,:);    Df = def_front(tSnap,:);

local_plotCOMchain(Ab, Am, Af, "ATTACK");
if all(isfinite(Am))
    text(Am(1)+0.5, Am(2)+0.5, sprintf("Attack angle=%.1f°", attack_angle(tSnap)), 'FontWeight','bold');
end

local_plotCOMchain(Db, Dm, Df, "DEF");
if all(isfinite(Dm))
    text(Dm(1)+0.5, Dm(2)-0.8, sprintf("Def angle=%.1f°", def_angle(tSnap)), 'FontWeight','bold');
end

legend('Location','bestoutside');

pngOut = fullfile(outDir, sprintf("%s_frame_%d_COMcheck.png", safeID, snapFrame));
print(fig, pngOut, '-dpng', '-r200');
close(fig);

end

%% ---------------- helpers ----------------
function v = local_unwrap(v)
    if iscell(v) && numel(v) == 1
        v = v{1};
    end
    if (isnumeric(v) || islogical(v) || isstring(v)) && numel(v) == 1
        v = v(1);
    end
end

function com = local_groupCOM(T, posList)
    if isempty(T)
        com = [NaN NaN]; return;
    end
    idx = ismember(string(T.position), posList);
    X = T.x(idx); Y = T.y(idx);
    if isempty(X) || all(isnan(X)) || all(isnan(Y))
        com = [NaN NaN]; return;
    end
    com = [mean(X,'omitnan'), mean(Y,'omitnan')];
end

function ang = local_angleDeg(backCOM, midCOM, frontCOM)
    if any(isnan([backCOM midCOM frontCOM]))
        ang = NaN; return;
    end
    v1 = midCOM - backCOM;
    v2 = frontCOM - midCOM;
    n1 = norm(v1); n2 = norm(v2);
    if n1 < 1e-9 || n2 < 1e-9
        ang = NaN; return;
    end
    c = dot(v1,v2) / (n1*n2);
    c = max(-1, min(1, c));
    ang = acosd(c);
end

function local_plotCOMchain(Cb, Cm, Cf, tagTxt)
    if any(isnan([Cb Cm Cf]))
        return;
    end
    scatter(Cb(1), Cb(2), 140, 'd', 'filled', 'DisplayName', tagTxt+" backCOM");
    scatter(Cm(1), Cm(2), 140, 's', 'filled', 'DisplayName', tagTxt+" midCOM");
    scatter(Cf(1), Cf(2), 140, '^', 'filled', 'DisplayName', tagTxt+" frontCOM");

    plot([Cb(1) Cm(1)], [Cb(2) Cm(2)], 'LineWidth', 2);
    plot([Cm(1) Cf(1)], [Cm(2) Cf(2)], 'LineWidth', 2);

    quiver(Cb(1), Cb(2), Cm(1)-Cb(1), Cm(2)-Cb(2), 0, 'LineWidth', 1.4, 'MaxHeadSize', 0.6);
    quiver(Cm(1), Cm(2), Cf(1)-Cm(1), Cf(2)-Cm(2), 0, 'LineWidth', 1.4, 'MaxHeadSize', 0.6);
end
