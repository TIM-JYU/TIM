import type {IChangelogEntry} from "tim/document/editing/IChangelogEntry";
import type {UnbrokenSelection} from "tim/document/editing/unbrokenSelection";
import type {ParContext} from "tim/document/structure/parContext";

export type PendingCollection = Map<string, string>;

export interface IParResponse {
    texts: string;
    js: string[];
    css: string[];
    changed_pars: Record<string, string>;
    version: [number, number];
    duplicates?: Duplicate[];
    original_par?: {md: string; attrs: unknown};
    new_par_ids?: string[];
    warnings?: string;
    // Whether the save was merged with changes saved after the editor opened.
    merged?: boolean;
    // The saved blocks in order.
    par_ids?: string[];
    // For a save merged with changes saved meanwhile, the blocks as the
    // editor loaded them and as others saved them.
    base_text?: string;
    theirs_text?: string;
    // Blocks of the area that others moved out of it; they were saved where
    // they were moved.
    moved_saved?: string[];
}

/**
 * Response to a block editor save that was not done, because others saved
 * changes to the same blocks meanwhile.
 */
export interface IParNotSavedResponse {
    saved: false;
    // The merge marked conflicts; editor_text has them for the user to resolve.
    conflicts?: boolean;
    // The merge had no conflicts; editor_text has it for the user to review.
    merged?: boolean;
    // Descriptions of blocks that others added to the edited area and that
    // the save would delete; the user must confirm.
    confirm_delete?: string[];
    editor_text?: string | null;
    // The blocks as the editor loaded them and as others saved them, for
    // showing whose each line of editor_text is.
    base_text?: string;
    theirs_text?: string;
    // Descriptions of blocks that others moved out of the edited area; they
    // stay where they were moved, although the area no longer has them.
    moved_out?: string[];
    // Current document version, the base of the next save.
    version: [number, number];
}

export function isParNotSaved(
    r: IParResponse | IParNotSavedResponse
): r is IParNotSavedResponse {
    return "saved" in r && !r.saved;
}

export interface IManageResponse {
    duplicates: Duplicate[];
    versions: Array<IChangelogEntry>;
    fulltext: string;
    // Whether the save was merged with changes saved after the editor loaded
    // the document, and whether the merge marked conflicts.
    merged?: boolean;
    conflicts?: boolean;
    // False when a merge was not saved, so that the user resolves its
    // conflicts or reviews it: then fulltext is the saved document and
    // editor_text the merged text.
    saved?: boolean;
    editor_text?: string;
    // The document as the editor loaded it, for showing whose each line of
    // editor_text is.
    base_text?: string;
}

export interface IParInfo {
    par?: ParContext;
    par_next?: string;
    area_start?: string;
    area_end?: string;
}

export type ITags = {
    markread?: boolean;
    marktranslated?: boolean;
};

export interface IExtraData extends IParInfo {
    docId: number;
    isComment?: boolean;
    id?: string; // note id
    forced_classes?: string[];
    access?: string;
    tags: ITags;
    // Document version that the editor text is based on, and the version
    // when the editor was opened; see merge_block_editor_save on the server.
    version?: [number, number];
    opened_version?: [number, number];
    confirm_delete?: boolean;
}

export type Duplicate = [string, string] | [string, string, "hasAnswers"];

export enum EditType {
    Edit,
    AddAbove,
    AddBelow,
    AddBottom,
    CommentAction,
}

export type EditPosition =
    | {type: EditType.CommentAction; par: ParContext}
    | {type: EditType.Edit; pars: UnbrokenSelection}
    | {type: EditType.AddAbove; par: ParContext}
    | {type: EditType.AddBelow; par: ParContext}
    | {type: EditType.AddBottom};

export function extraDataForServer(data: IExtraData) {
    return {...data, par: data.par?.originalPar.id};
}
