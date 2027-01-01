import type {ReadonlyMoment} from "tim/util/readonlymoment";

export type IChangelogEntry = {
    group: string;
    op: "Added" | "Deleted" | "Modified" | "Inserted" | "Restored";
    // TODO: the other parameters
    op_params: {
        ver?: [number, number];
        old_hash?: string;
        new_hash?: string;
    } | null;
    par_id: string;
    same_save: boolean; // whether the same save made also the next newer change
    time: ReadonlyMoment;
    undone: boolean; // whether the document was returned to a version before this
    ver: [number, number];
};
