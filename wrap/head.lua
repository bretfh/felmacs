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
