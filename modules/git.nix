{
  conUsername,
  pkgs,
  lib,
  ...
}: {
  home-manager.users.${conUsername} = {
    programs = {
      git-credential-oauth.enable = true;

      lazygit = {
        enable = true;
        settings = {
          gui.border = "single";
          update.method = "never";
          git = {
            overrideGpg = true;
            commit.signOff = true;
            branchLogs = [
              {customLogCommand = "git log --graph --color=always --abbrev-commit --decorate --date=relative --pretty=medium --oneline {{branchName}} --";}
              {} # Lazygit's built-in log
            ];
            diffRenderers = [
              {command = "delta --dark --paging=never";}
            ];
          };
          customCommands = [
            {
              key = "f";
              command = "git difftool -y {{.SelectedLocalCommit.Sha}} -- {{.SelectedCommitFile.Name}}";
              context = "commitFiles";
              description = "Compare (difftool) with local copy";
            }
            {
              key = "<c-i>";
              context = "commits";
              loadingText = "Pushing...";
              command = "git push {{.CheckedOutBranch.UpstreamRemote}} {{.SelectedLocalCommit.Hash}}:refs/heads/{{.CheckedOutBranch.UpstreamBranch}}";
              description = "Push up to certain commit";
            }
            {
              key = "F";
              command = "git pull --rebase --autostash {{ SelectedLocalBranch.Name }}";
              context = "localBranches";
              output = "log";
            }
            {
              key = "<c-a>";
              description = "Apply selected patch file";
              commandMenu = [
                {
                  key = "a";
                  command = "git apply {{.SelectedFile.Name | quote}}";
                  description = "git apply";
                  context = "files";
                  output = "log";
                }
                {
                  key = "m";
                  command = "git am {{.SelectedFile.Name | quote}}";
                  description = "git am";
                  context = "files";
                  output = "log";
                }
              ];
            }
          ];
        };
      };

      delta = {
        enable = true;
        enableGitIntegration = true;
        options = {
          syntax-theme = "none";
          hunk-header-style = "omit";
          file-style = "omit";
          diff-output.line-numbers = true;
          keep-plus-minus-markers = true;

          plus-style = ''"#98971a" normal'';
          plus-emph-style = ''"#b8bb26" bold normal'';

          minus-style = ''"#cc241d" normal'';
          minus-emph-style = ''"#fb4934" bold normal'';
        };
      };

      git = {
        enable = true;
        settings = {
          pull.rebase = true;
          commit.gpgsign = true;
          rerere.enabled = true;
          merge.tool = "meld";
          mergetool.meld.path = lib.getExe pkgs.meld;
          init.defaultBranch = "main";
          diff.colorMoved = "default";
          core.editor = "nvim";
          user = {
            signingKey = "86B6FCCC3563C00B";
            name = "saygo-png";
            email = "saygo.mail@proton.me";
          };
          push = {
            autoSetupRemote = true;
            useForceIfIncludes = true;
          };
          alias = {
            aa = "add -A"; # [A]dd [A]ll
            amend = "commit -a --amend";
            undo = "reset HEAD~1 --mixed";
            deleteGitignored = "!git ls-files -z -i -c --exclude-from=.gitignore | xargs -0 -r git rm --cached";
            prettylog = "log --pretty=\"(%C(Green)%cr%C(reset)) %C(Cyan)%an: %C(reset)%s\" --date=short";
          };
        };
      };
    };
  };
}
