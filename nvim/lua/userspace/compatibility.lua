---@param parts table<string>
---@param char string
local function join(parts, char)
	local com = ""
	for _, part in ipairs(parts) do
		com = com .. char .. part
	end
	return com:gsub(".", "", 1)
end

---@enum CompatModules
local CompatModules = {
	V1 = "v1",
}

_G.compat = {
	_version = vim.version(),
	_prefix = "userspace",
	---@alias CompatTable table<string, CompatTableInner>

	---@alias CompatTableInner table<string, CompatModules>

	---@type CompatTable
	_compat_table = {
		["14"] = {
			["12"] = CompatModules.V1,
		},
		["15"] = {
			["13"] = CompatModules.V1,
		},
	},

	modpart = function(self)
		return self._compat_table[tostring(self._version.api_level)][tostring(self._version.minor)]
	end,

	modpath = function(self, lastpart)
		return join({ self._prefix, self:modpart(), lastpart }, ".")
	end,

	---@return boolean
	check = function(self)
		local version = vim.version()
		if not version then
			vim.notify("could not detect neovim version, skipping loading plugins", 1)
			return false
		end
		local supported_keys = vim.tbl_keys(self._compat_table)
		local supported_minors = {}
		local supported_api_level_match = false
		local supported_minor_match = false
		for _, api_level in ipairs(supported_keys) do
			if api_level == tostring(self._version.api_level) then
				supported_api_level_match = true
			end
			for minor, _ in pairs(self._compat_table[api_level]) do
				table.insert(supported_minors, minor) -- not a set so duplicates can exist
				if minor == tostring(self._version.minor) then
					supported_minor_match = true
					break
				end
			end
			if supported_api_level_match and supported_minor_match then
				break
			end
		end
		if not supported_api_level_match then
			local supported_string = ""
			for _, x in ipairs(supported_keys) do
				supported_string = supported_string .. x .. ", "
			end
			vim.notify("api_level ".. self._version.api_level .. " is not supported, supported ones are " .. supported_string, 1)
			return false
		end
		if not supported_minor_match then 
			local supported_string = ""
			for _, x in ipairs(supported_minors) do
				supported_string = supported_string .. x .. ", "
			end
			vim.notify("minor ".. self._version.minor .. " is not supported, supported ones are " .. supported_string, 1)
			return false
		end
		return true
	end,

	require = function(self, mod)
		return require(self:modpath(mod))
	end,
}
