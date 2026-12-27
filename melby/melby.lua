-- Copyright 2024 Linus Arver
--
-- Licensed under the Apache License, Version 2.0 (the "License");
-- you may not use this file except in compliance with the License.
-- You may obtain a copy of the License at
--
--      http://www.apache.org/licenses/LICENSE-2.0
--
-- Unless required by applicable law or agreed to in writing, software
-- distributed under the License is distributed on an "AS IS" BASIS,
-- WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
-- See the License for the specific language governing permissions and
-- limitations under the License.

local Repo = require "Repo"

Config = {notify=Repo.notify}

function Config.view (env, shell_pid, repo)
  local widgets_ps1_line1 = {}
  local widgets_ps1_line2 = {}
  -- FIXME: We need a fake version of get_path_aliases as well, because we don't
  -- want to actually read from disk, but let the user instead specify the
  -- *contents* of such a file.
  local path_aliases = melbyd.get_path_aliases(env["MELBY_PATH_ALIASES_FILE"])

  local pwd = env["PWD"]
  local pwd_pretty_options = {}
  -- We try to fit under this length if possible.
  pwd_pretty_options["shorten_threshold"] = 30
  pwd_pretty_options["aliases"] = path_aliases
  pwd_pretty_options["env"] = env
  -- FIXME: Make melbyd.get_path_pretty return a LIST of strings that should be
  -- joined with the path separator ("/"). Each element can have fields such as
  -- color and type (whether it's a regular folder or symlink) as well as the
  -- owner and permissions on it. For the first element (possibly an alias), we
  -- can have a field to denote whether it's an alias. All of these bits of
  -- information can be colorized a different way to give semantic coloring to
  -- the final colorized path.
  local pwd_pretty_str = melbyd.get_path_pretty(pwd, pwd_pretty_options)

  -- Get the current time. In non-test-code, we can just call melbyd.get_time("%d
  -- C %H:%M:%S %Z")
  local unix_seconds = env["MELBY_UNIX_SECONDS"] or melbyd.get_unix_seconds()
  local tz = env["MELBY_TIME_ZONE"] or "LOCAL"
  local time_day_name = melbyd.get_time("%a", unix_seconds, tz)
  local day_in_kanji = {}
  day_in_kanji["Mon"] = utf8.char(0x6708) -- "月"
  day_in_kanji["Tue"] = utf8.char(0x706b) -- "火"
  day_in_kanji["Wed"] = utf8.char(0x6c34) -- "水"
  day_in_kanji["Thu"] = utf8.char(0x6728) -- "木"
  day_in_kanji["Fri"] = utf8.char(0x91d1) -- "金"
  day_in_kanji["Sat"] = utf8.char(0x571f) -- "土"
  day_in_kanji["Sun"] = utf8.char(0x65e5) -- "日"

  local time_day_name_kanji = day_in_kanji[time_day_name]
  local time_str = melbyd.get_time(" %m-%d " .. time_day_name_kanji ..
                                   " %H:%M:%S %Z ", unix_seconds, tz)
  local time = {str=time_str, fg="black", bg="gold", styles={"bold"}}
  table.insert(widgets_ps1_line1, time)

  local time_utc_day_name = melbyd.get_time("%a", env["MELBY_UNIX_SECONDS"],
                                            "Etc/UTC")
  local time_utc_day_name_kanji = day_in_kanji[time_utc_day_name]
  local time_utc_str = melbyd.get_time(" %m-%d " .. time_utc_day_name_kanji ..
                                       " %H:%M:%S %Z ", unix_seconds, "Etc/UTC")
  local time_utc = {str=time_utc_str, fg="black", bg="pink", styles={"bold"}}
  table.insert(widgets_ps1_line1, time_utc)

  local zki_str = env["MELBY_ZSH_KEYMAP_INDICATOR"] or "I"
  local zki = {str=" <" .. zki_str .. "> ", fg="white", styles={"bold"}}
  if zki_str == "N" then
    zki.fg = "black"
    zki.bg = "lightskyblue"
  end
  table.insert(widgets_ps1_line1, zki)

  local last_command_exit_status_str = env["MELBY_LAST_CMD_EXIT_STATUS"] or ""
  local last_command_exit_status = {str=" " .. last_command_exit_status_str .. " ",
                                    fg="black", bg="red", styles={"bold"}}
  if #last_command_exit_status_str > 0 and last_command_exit_status_str ~= "0" then
    table.insert(widgets_ps1_line1, last_command_exit_status)
  end

  -- Format a duration as "3.0s", "1m23s" or "1h02m". We truncate instead of
  -- rounding, so that "59.99s" doesn't become "60.0s".
  local function format_duration(ms)
    if ms < 60000 then
      return string.format("%d.%ds", math.floor(ms / 1000),
                           math.floor(ms % 1000 / 100))
    elseif ms < 3600000 then
      return string.format("%dm%02ds", math.floor(ms / 60000),
                           math.floor(ms / 1000) % 60)
    else
      return string.format("%dh%02dm", math.floor(ms / 3600000),
                           math.floor(ms / 60000) % 60)
    end
  end

  -- Hide durations of quick commands, which would only be noise.
  local cmd_duration_threshold_ms = 2000
  local cmd_duration_ms = tonumber(env["MELBY_LAST_CMD_DURATION_MS"] or "")
  if cmd_duration_ms and cmd_duration_ms >= cmd_duration_threshold_ms then
    local cmd_duration = {str=" " .. format_duration(cmd_duration_ms) .. " ",
                          fg="black", bg="yellow", styles={"bold"}}
    table.insert(widgets_ps1_line1, cmd_duration)
  end

  user = env["USER"] or "user"
  host = env["HOST"] or "host"
  user_host = {str=(user .. "@" .. host)}
  table.insert(widgets_ps1_line1, user_host)

  pwd_pretty = {str=pwd_pretty_str, fg="cyan", styles={"bold"}}
  table.insert(widgets_ps1_line1, pwd_pretty)

  for _, w in ipairs(Repo.view(repo)) do
    table.insert(widgets_ps1_line2, w)
  end

  -- Render widgets. Some go into line 1, others into line 2. Wrap each escape
  -- sequence in "%{...%}" so that Zsh doesn't count it toward the prompt's
  -- width.
  local ps1_line1 = melbyd.zsh_prompt_escape(
    melbyd.render(widgets_ps1_line1, {str=" "}))
  local ps1_line2 = melbyd.zsh_prompt_escape(
    melbyd.render(widgets_ps1_line2, {str=" "}))

  local message_strs = Repo.messages(repo, pwd_pretty_options)

  -- Create a dictionary of shell variables to create.
  export = {}
  table.insert(export, {name="MELBY_PS1_LINE1", val=ps1_line1, type="string"})
  table.insert(export, {name="MELBY_PS1_LINE2", val=ps1_line2, type="string"})
  table.insert(export, {name="MELBY_SHELL_MESSAGES", val=message_strs,
                        type="array"})

  -- Create a shell script that instantiates the exported variables.
  script = melbyd.to_shell_script(export)
  return script
end

function Config.placeholder_view (env, shell_pid)
  local loading = {str="...", fg="yellow", styles={"bold"}}
  return melbyd.to_shell_script({
    {name="MELBY_PS1_LINE1",
     val=melbyd.zsh_prompt_escape(melbyd.render({loading}, {str=" "})),
     type="string"},
    {name="MELBY_PS1_LINE2", val="", type="string"},
    {name="MELBY_SHELL_MESSAGES", val={}, type="array"},
  })
end
