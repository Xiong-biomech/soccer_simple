%% team_body_model.m
% Implements:
% - Active attacking-team selection (k closest to ball)
% - Skeleton graph via kNN
% - Edge-weighted COM (your "mass increases with length")
% - Ball residual relative to team COM
% - Coordination metrics (CRP on selected edges)

clear; clc;

%% ===== Load tidy tables (from your earlier export) =====
% Edit these paths
playersCSV = fullfile("out","players_tidy.csv");
ballCSV    = fullfile("out","ball_tidy.csv");

P = readtable(playersCSV);
B = readtable(ballCSV);

attSide = "away team";    % change if needed
frames  = unique(B.frame);
frames  = sort(frames);

%% ===== Hyperparameters =====
kActive = 8;          % active "joints": closest attackers to ball per frame
kNN     = 2;          % edges per node in kNN graph
alpha   = 1;          % edge weight exponent: w = eps + dist^alpha
epsW    = 1e-6;

% CRP settings
doCRP = true;
sgolayWin = 11; % odd window for smoothing derivatives (tune)
sgolayOrd = 3;

%% ===== Storage over time =====
COM_edges = nan(numel(frames),2);
ball_xy   = nan(numel(frames),2);
residual  = nan(numel(frames),2);

% For coordination: pick a reference edge (ball-nearest pair) each frame,
% then track its angle/phase across time (simple starting point).
edgeAngle = nan(numel(frames),1);    % angle of selected edge
edgeLen   = nan(numel(frames),1);    % length of selected edge
edgeIDs   = strings(numel(frames),1);% which two players define that edge

%% ===== Main loop =====
for t = 1:numel(frames)
    f = frames(t);

    % ball
    b = B(B.frame==f,:);
    if isempty(b), continue; end
    bx = b.x(1); by = b.y(1);
    ball_xy(t,:) = [bx by];

    % attackers in this frame
    A = P(P.frame==f & P.team_side==attSide,:);
    if height(A) < kActive
        continue;
    end

    % select kActive closest attackers to ball
    d2 = (A.x - bx).^2 + (A.y - by).^2;
    [~,idx] = sort(d2,'ascend');
    A = A(idx(1:kActive),:);

    X = [A.x A.y];                 % kActive x 2
    ids = string(A.player_id);     % node IDs

    % build skeleton edges via kNN
    E = build_kNN_edges(X, ids, kNN);   % table: i,j,dist,midX,midY,w

    % edge-weighted COM of the "body"
    wsum = sum(E.w);
    cx = sum(E.w .* E.midX) / wsum;
    cy = sum(E.w .* E.midY) / wsum;

    COM_edges(t,:) = [cx cy];
    residual(t,:)  = [bx - cx, by - cy];

    % choose ONE "representative edge" for first CRP test:
    % pick edge with midpoint closest to ball (edge most involved with play)
    ed2 = (E.midX - bx).^2 + (E.midY - by).^2;
    [~,midx] = min(ed2);

    % compute edge angle and length for coordination
    p1 = X(E.i(midx),:);
    p2 = X(E.j(midx),:);
    v  = p2 - p1;
    edgeAngle(t) = atan2(v(2), v(1));      % [-pi, pi]
    edgeLen(t)   = norm(v);
    edgeIDs(t)   = ids(E.i(midx)) + "_" + ids(E.j(midx));
end

%% ===== Coordination metric: CRP (simple 1D example) =====
% We treat:
%   x1(t) = edgeAngle(t)
%   x2(t) = atan2(residual_y, residual_x)  (ball direction relative to COM)
% CRP reflects phase relation between "team segment orientation" and "ball direction"

coord = struct();

if doCRP
    % build signals
    x1 = edgeAngle;
    x2 = atan2(residual(:,2), residual(:,1));

    % unwrap angles to avoid jumps
    x1 = unwrap_nan(x1);
    x2 = unwrap_nan(x2);

    % smooth + derivative via Savitzky-Golay (requires Signal Processing Toolbox)
    % If you don't have it, I'll give a fallback.
    [x1s, dx1] = smooth_and_derivative(x1, sgolayOrd, sgolayWin);
    [x2s, dx2] = smooth_and_derivative(x2, sgolayOrd, sgolayWin);

    % phase angles
    phi1 = atan2(dx1, x1s);
    phi2 = atan2(dx2, x2s);

    % continuous relative phase
    crp = wrapToPi(phi1 - phi2);

    coord.crp = crp;
    coord.mean_abs_crp = mean(abs(crp),'omitnan');
    coord.sd_crp = std(crp,'omitnan');
end

%% ===== Plot quick sanity =====
figure('Color','w'); 
subplot(2,1,1); hold on; grid on;
plot(frames, residual(:,1)); plot(frames, residual(:,2));
legend('ball-COM x','ball-COM y'); title('Ball residual relative to edge-weighted COM');

subplot(2,1,2); hold on; grid on;
plot(frames, edgeLen);
title('Selected edge length over time');

if doCRP
    figure('Color','w'); hold on; grid on;
    plot(frames, coord.crp);
    title(sprintf('CRP (edge orientation vs ball direction), mean|CRP|=%.3f', coord.mean_abs_crp));
    ylabel('rad'); xlabel('frame');
end

%% ===== Export attack-level features (for ML later) =====
feat = struct();
feat.mean_abs_residual = mean(vecnorm(residual,2,2),'omitnan');
feat.sd_abs_residual   = std(vecnorm(residual,2,2),'omitnan');
feat.mean_edgeLen      = mean(edgeLen,'omitnan');
feat.sd_edgeLen        = std(edgeLen,'omitnan');
feat.mean_abs_crp      = coord.mean_abs_crp;
feat.sd_crp            = coord.sd_crp;

disp("Attack-level features:");
disp(feat);

% Save everything
save(fullfile("out","attack_team_body_features.mat"), ...
     "frames","COM_edges","ball_xy","residual","edgeAngle","edgeLen","edgeIDs","coord","feat");

%% ========================= FUNCTIONS =========================
function E = build_kNN_edges(X, ids, kNN)
% X: N x 2
% ids: N x 1 string
% returns E table with unique undirected edges

N = size(X,1);
D = squareform(pdist(X)); % N x N
D(1:N+1:end) = inf;

edges = [];
for i = 1:N
    [~,nn] = mink(D(i,:), kNN);
    for j = nn
        a = min(i,j); b = max(i,j);
        edges = [edges; a b]; %#ok<AGROW>
    end
end

edges = unique(edges, 'rows'); % undirected unique

i = edges(:,1);
j = edges(:,2);

p1 = X(i,:);
p2 = X(j,:);
mid = (p1+p2)/2;
dist = sqrt(sum((p2-p1).^2,2));

alpha = 1; epsW = 1e-6;
w = epsW + dist.^alpha;

E = table(i,j,dist,mid(:,1),mid(:,2),w, ...
    'VariableNames', {'i','j','dist','midX','midY','w'});
end

function x = unwrap_nan(x)
% unwrap angles while keeping NaNs
ok = ~isnan(x);
x2 = x(ok);
x2 = unwrap(x2);
x(ok) = x2;
end

function [xs, dx] = smooth_and_derivative(x, ord, win)
% Savitzky-Golay smoothing and 1st derivative estimate
% Requires Signal Processing Toolbox (sgolayfilt)

xs = x;
dx = nan(size(x));

ok = ~isnan(x);
xok = x(ok);

if numel(xok) < win
    xs(ok) = xok;
    dx(ok) = [0; diff(xok)];
    return;
end

xs_ok = sgolayfilt(xok, ord, win);
% derivative: simple diff of smoothed signal (frame step=1)
dx_ok = [0; diff(xs_ok)];

xs(ok) = xs_ok;
dx(ok) = dx_ok;
end
