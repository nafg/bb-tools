// bb takes a host entry only from its own function, imported by name, and Scala.js imports whole modules.
import { experimental_defineHostEntry } from "@get-bb/plugin-sdk/host";
import { entry } from "./host-main.js";

export default experimental_defineHostEntry(entry);
