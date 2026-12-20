/**
 * Object views: which descriptors the viewer can display and which
 * representations it offers. The rules follow the object view section of the
 * jdv specification. The functions here only read the descriptor; rendering
 * happens in app.js, which inserts every string as DOM text.
 */

const TYPE_COMPONENT = "[a-z0-9][a-z0-9_-]*";
const TYPE_PATTERN = new RegExp(
  `^${TYPE_COMPONENT}(?:\\.${TYPE_COMPONENT})+$`,
);
const MEDIA_TOKEN = "[a-z0-9][a-z0-9!#$&^_.+-]*";
const MEDIA_TYPE_PATTERN = new RegExp(`^${MEDIA_TOKEN}/${MEDIA_TOKEN}$`);
const LANGUAGE_PATTERN = /^[!-~]{1,64}$/;

/**
 * @typedef {Record<string, any>} Representation
 * @typedef {{ status: "unsupported" }
 *   | { status: "invalid", problem: string }
 *   | { status: "displayable", choices: Representation[] }} ObjectViewState
 */

/** The media types this viewer displays. */
export const DISPLAYED_MEDIA_TYPES = new Set(["text/plain"]);

function isPlainObject(value) {
  return value !== null && typeof value === "object" && !Array.isArray(value);
}

/**
 * Whether the descriptor uses the object view format this viewer knows. An
 * unknown access or encoding is not treated as a snapshot.
 */
export function isObjectFormat(descriptor) {
  return isPlainObject(descriptor) && descriptor.kind === "object" &&
    descriptor.access === "snapshot" && descriptor.encoding === "jdv-json";
}

/**
 * Checks the representations of an object view. Returns null when they are
 * valid, or a short reason. The data of a media type the viewer does not
 * display is required but not inspected.
 * @param {unknown} representations
 * @returns {string | null}
 */
export function representationsProblem(representations) {
  if (!Array.isArray(representations) || representations.length === 0) {
    return "it has no representations";
  }
  const keys = new Set();
  let plain = false;
  for (const representation of representations) {
    if (!isPlainObject(representation)) {
      return "a representation is not an object";
    }
    const { type, media_type: mediaType } = representation;
    if (
      typeof type !== "string" || type.length > 128 || !TYPE_PATTERN.test(type)
    ) {
      return "a representation type is not valid";
    }
    if (
      typeof mediaType !== "string" || mediaType.length > 255 ||
      !MEDIA_TYPE_PATTERN.test(mediaType)
    ) {
      return "a representation media type is not valid";
    }
    if (!Object.hasOwn(representation, "data")) {
      return "a representation has no data";
    }
    if (mediaType === "text/plain") {
      if (typeof representation.data !== "string") {
        return "a plain text representation does not hold a string";
      }
      plain = true;
    }
    if (Object.hasOwn(representation, "metadata")) {
      const metadata = representation.metadata;
      if (!isPlainObject(metadata)) {
        return "representation metadata is not an object";
      }
      if (
        Object.hasOwn(metadata, "language") &&
        (typeof metadata.language !== "string" ||
          !LANGUAGE_PATTERN.test(metadata.language))
      ) {
        return "a representation language is not valid";
      }
      if (
        Object.hasOwn(metadata, "truncated") &&
        typeof metadata.truncated !== "boolean"
      ) {
        return "a representation truncated flag is not a Boolean";
      }
    }
    const key = `${type} ${mediaType}`;
    if (keys.has(key)) {
      return "two representations have the same type and media type";
    }
    keys.add(key);
  }
  if (!plain) return "no representation is plain text";
  return null;
}

/**
 * The representations the viewer offers, one per type in the order the type
 * first has a representation the viewer can display. Each is the first
 * representation of its type with a displayed media type, so the first
 * choice is the first displayable representation in the array.
 * @param {Representation[]} representations
 * @returns {Representation[]}
 */
export function displayableChoices(representations) {
  const choices = [];
  const seen = new Set();
  for (const representation of representations) {
    if (
      !DISPLAYED_MEDIA_TYPES.has(representation.media_type) ||
      seen.has(representation.type)
    ) continue;
    seen.add(representation.type);
    choices.push(representation);
  }
  return choices;
}

/**
 * Classifies an object view descriptor for display:
 * - `{ status: "unsupported" }` when it is not an object view this viewer
 *   knows how to read;
 * - `{ status: "invalid", problem }` when its representations break the
 *   rules, so the viewer shows an error instead of content;
 * - `{ status: "displayable", choices }` otherwise.
 * @param {any} descriptor
 * @returns {ObjectViewState}
 */
export function objectViewState(descriptor) {
  if (!isObjectFormat(descriptor)) return { status: "unsupported" };
  const problem = representationsProblem(descriptor.representations);
  if (problem) return { status: "invalid", problem };
  return {
    status: "displayable",
    choices: displayableChoices(descriptor.representations),
  };
}

/**
 * The choice to show for a descriptor: the representation of `keptType` when
 * the user selected that type and it is still offered, otherwise the first.
 * @param {Representation[]} choices
 * @param {string | null} [keptType]
 * @returns {Representation}
 */
export function selectChoice(choices, keptType = null) {
  if (keptType !== null) {
    const kept = choices.find((choice) => choice.type === keptType);
    if (kept) return kept;
  }
  return choices[0];
}

/** A label for a representation type. */
export function typeLabel(type) {
  if (type === "jdv.source") return "Source";
  if (type === "jdv.text") return "Text";
  return type;
}

/** The language hint of a representation, or null. */
export function languageOf(representation) {
  const language = representation.metadata?.language;
  return typeof language === "string" ? language : null;
}

/** Whether the producer cut the representation short. */
export function isTruncated(representation) {
  return representation.metadata?.truncated === true;
}
