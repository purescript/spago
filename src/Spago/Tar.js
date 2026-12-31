import { extractSync } from "tar";

export const extractImpl = (onError, onSuccess, cwd, filename) => () => {
  try {
    extractSync({ cwd, file: filename });
    return onSuccess({});
  } catch (err) {
    return onError(err);
  }
};
