-- Read standalone fennel.lua on stdin and emit the WoW addon chunk on stdout.
-- WoW passes the addon name and namespace, but has no Lua module loader.
local bundle = [[
local addon, ns = ...
local package = {preload = {}, loaded = {}, searchers = {}, path = "", config = "/\n;\n?\n!\n-\n"}
local function require(name)
  local loaded = package.loaded[name]
  if loaded ~= nil then return loaded end
  local loader = package.preload[name]
  if not loader then error("module not found: " .. name, 2) end
  local value = loader(name)
  if value == nil then value = true end
  package.loaded[name] = value
  return value
end
ns.fennel = (function(...)
%s
end)()
]]

local compiler = assert(io.read("*a")):gsub("\n$", "")
assert(io.write(bundle:format(compiler)))
