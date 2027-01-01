import type {ReadonlyMoment} from "tim/util/readonlymoment";

export type IChangelogEntry = {
    group: string;
    op: "Added" | "Deleted" | "Modified" | "Inserted" | "Restored";
    op_params: {ver?: [number, number]} | null; // TODO: the other parameters
    par_id: string;
    time: ReadonlyMoment;
    ver: [number, number];
};
